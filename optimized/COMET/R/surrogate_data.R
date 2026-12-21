# Both sources expose only the policy IDs and weights until evaluation.
.cas_source_weights <- c("wl_weight", "post_tx_weight", "abo_weight", "height_weight",
                         "efficiency_weight", "cpra_weight", "peds_weight", "pld_weight")

.cas_source_table <- function(x) {
  cols <- c("id", .cas_source_weights)
  if (!is.data.frame(x) || !nrow(x) || !all(cols %in% names(x))) {
    stop("Supply a nonempty data frame with id and all eight CAS weights.", call. = FALSE)
  }
  x <- as.data.frame(x)[cols]
  x$id <- as.character(x$id)
  if (anyNA(x$id) || any(!nzchar(trimws(x$id))) || anyDuplicated(x$id)) {
    stop("CAS policy IDs must be present and unique.", call. = FALSE)
  }
  w <- x[.cas_source_weights]
  if (!all(vapply(w, is.numeric, logical(1))) || any(!is.finite(as.matrix(w))) ||
      any(as.matrix(w) < 0) || any(abs(rowSums(w) - 1) > 1e-8)) {
    stop("CAS weights must be finite, nonnegative fractions summing to one.", call. = FALSE)
  }
  x
}

.cas_source_evaluator <- function(rows, draw) {
  force(rows)
  force(draw)
  function(policy, seeds) {
    id <- if (is.data.frame(policy)) policy$id else policy
    i <- match(as.character(id), rows$id)
    if (length(i) != 1L || is.na(i)) stop("Expected one known policy ID.", call. = FALSE)
    if (is.data.frame(policy)) {
      w <- .cas_source_table(policy)[.cas_source_weights]
      if (any(abs(as.matrix(w) - as.matrix(rows[i, .cas_source_weights])) > 1e-8)) {
        stop("Policy weights do not match the specified ID.", call. = FALSE)
      }
    }
    if (!is.numeric(seeds) || !length(seeds) || any(!is.finite(seeds)) ||
        any(seeds < 0 | seeds > .Machine$integer.max | seeds != floor(seeds))) {
      stop("Supply a nonempty vector of nonnegative integer seeds.", call. = FALSE)
    }
    # Each observation must depend on its seed, not on the order or size of a batch.
    old <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    on.exit({
      if (!is.null(old)) {
        assign(".Random.seed", old, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    observed <- vapply(as.integer(seeds), function(seed) {
      tryCatch({
        y <- draw(i, seed)
        if (length(y) != 2L || any(!is.finite(y)) || y[1] < 0 || y[2] <= 0) {
          stop("Invalid mortality or distance. Check follow-up and transplant counts.")
        }
        y
      }, error = function(e) {
        stop(sprintf("Policy %s, seed %d: %s", id, seed, conditionMessage(e)), call. = FALSE)
      })
    }, numeric(2), USE.NAMES = FALSE)
    data.frame(mortality = observed[1, ], distance = observed[2, ])
  }
}

#' CAS policy evaluation sources for surrogate optimization
#'
#' Build an evaluator using historical Amended-CAS distributions or the live
#' CAS23 simulator. The live simulator uses its own efficiency scoring rule.
#' Neither constructor runs simulations.
#'
#' @param app_dir Folder containing the Shiny Amended-CAS parameter and fit CSVs.
#' @param params,skew Optional parameter and skew-normal fit tables, respectively.
#'   Supply both to use in-memory data.
#' @param policies,baseline Data frames of candidate policies and one baseline.
#'   Each row needs a unique \code{id} and eight weight fractions summing to one:
#'   \code{wl_weight}, \code{post_tx_weight}, \code{abo_weight},
#'   \code{height_weight}, \code{efficiency_weight}, \code{cpra_weight},
#'   \code{peds_weight}, and \code{pld_weight}.
#' @param days Number of simulated days, at least two.
#' @param can_start Initial number of waitlist candidates.
#' @return A list with \code{label}, \code{policies}, \code{baseline},
#'   \code{evaluate(policy, seeds)}, and \code{reference}. The evaluator accepts
#'   one policy row or ID and returns one row per seed. Columns are waitlist
#'   \code{mortality} per 100 patient-years and median \code{distance} in
#'   nautical miles. Use distinct seeds for independent observations.
#'   For replay, \code{reference()} returns fitted means for post-search
#'   comparisons only. Live sources have no reference table.
#' @details Replay draws mortality and distance independently from fitted
#'   marginal distributions. Live evaluations run \code{COMETSimulator} once per
#'   seed, using \code{eval_simulation} and its existing time-at-risk convention.
#' @rdname cas_sources
#' @export
cas_replay_source <- function(app_dir = "shiny_app", params = NULL, skew = NULL) {
  if (is.null(params) != is.null(skew)) {
    stop("Supply both params and skew or neither.", call. = FALSE)
  }
  if (is.null(params)) {
    params <- utils::read.csv(file.path(app_dir, "amendcas_params2.csv"))
    skew <- utils::read.csv(file.path(app_dir, "amendcas_params2_skew.csv"))
  }
  cols <- c("params_1", "mods_id", "name", "value", "xi", "omega", "alpha",
            .cas_source_weights)
  if (!all(c("params_1", "default") %in% names(params)) || !all(cols %in% names(skew))) {
    stop("Missing Amended-CAS parameters or skew-normal fit columns.", call. = FALSE)
  }
  params$id <- params$params_1
  rows <- .cas_source_table(params)
  default <- as.logical(params$default)
  if (anyNA(default) || sum(default) != 1L || nrow(rows) < 2L) {
    stop("Expected one default and at least one candidate policy.", call. = FALSE)
  }
  metrics <- c("wld_ppy", "med_dist")
  skew <- skew[which(skew$name == "ov" & skew$value == "ov" & skew$mods_id %in% metrics), ]
  if ("method" %in% names(skew) && !all(skew$method %in% "Amended-CAS")) {
    stop("Expected Amended-CAS fits.", call. = FALSE)
  }
  fits <- lapply(metrics, function(metric) {
    z <- skew[skew$mods_id == metric, ]
    if (anyDuplicated(z$params_1) || !setequal(rows$id, as.character(z$params_1))) {
      stop("Expected one overall ", metric, " fit per policy.", call. = FALSE)
    }
    z <- z[match(rows$id, as.character(z$params_1)), ]
    if (!isTRUE(all.equal(as.matrix(z[.cas_source_weights]), as.matrix(rows[.cas_source_weights]),
                          check.attributes = FALSE))) {
      stop("Inconsistent weights in the ", metric, " fits.", call. = FALSE)
    }
    z[c("xi", "omega", "alpha")]
  })
  xi <- vapply(fits, function(z) z$xi, numeric(nrow(rows)))
  omega <- vapply(fits, function(z) z$omega, numeric(nrow(rows)))
  shape <- vapply(fits, function(z) z$alpha, numeric(nrow(rows)))
  if (any(!is.finite(c(xi, omega, shape))) || any(omega <= 0)) {
    stop("Invalid skew-normal fit.", call. = FALSE)
  }
  # The stored wld_ppy fits already use deaths per 100 patient-years.
  scaled <- omega / sqrt(1 + shape^2)
  draw <- function(i, seed) {
    set.seed(seed)
    z <- stats::rnorm(4L)
    xi[i, ] + scaled[i, ] * (shape[i, ] * abs(z[1:2]) + z[3:4])
  }
  reference <- function() {
    means <- xi + scaled * shape * sqrt(2 / pi)
    data.frame(id = rows$id, mortality = means[, 1], distance = means[, 2])
  }
  list(label = "Amended CAS (historical replay)", policies = rows[!default, ],
       baseline = rows[default, ], evaluate = .cas_source_evaluator(rows, draw),
       reference = reference)
}

#' @rdname cas_sources
#' @export
cas_live_source <- function(policies, baseline, days = 730, can_start = 1250) {
  policies <- .cas_source_table(policies)
  baseline <- .cas_source_table(baseline)
  if (nrow(baseline) != 1L || baseline$id %in% policies$id) {
    stop("Supply a single baseline with a distinct ID.", call. = FALSE)
  }
  valid <- function(x, lower) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= lower &&
      x <= .Machine$integer.max && x == floor(x)
  }
  if (!valid(days, 2) || !valid(can_start, 1)) {
    stop("Require integer days >= 2 and can_start >= 1.", call. = FALSE)
  }
  rows <- rbind(policies, baseline)
  draw <- function(i, seed) {
    weights <- as.list(rows[i, .cas_source_weights])
    policy <- CASPolicy(name = paste("CAS23", rows$id[i]), params = c(weights, list(
      match_alg = match_cas, wl_model = "CAS23", post_tx_model = "CAS23",
      wl_cap = 365, post_tx_cap = 1826, checks = FALSE,
      bio_weight = weights$abo_weight + weights$height_weight + weights$cpra_weight
    )))
    config <- COMETConfig(days = days, can_start = can_start, seed = seed)
    # The optimizer supplies its own progress log. Suppress per-day console output.
    invisible(utils::capture.output(result <- run(COMETSimulator(config, policy))))
    raw <- getData(result)
    class(raw) <- "COMET"
    outcome <- eval_simulation(raw, wl_censor_date = days, post_tx_censor_date = days)
    c(100 * outcome$wld_ppy, outcome$med_dist)
  }
  list(label = "CAS23 (live COMET)", policies = policies, baseline = baseline,
       evaluate = .cas_source_evaluator(rows, draw), reference = NULL)
}
