# A finite-grid search. The evaluator is the only source of observations.
# The optional reference table is opened after the final choice is locked.
.cas_settings <- function(source, seed, initial, batches, batch_size, reps,
                          max_reps, validation_reps, distance_pct) {
  whole <- function(x, lo = 1) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= lo &&
      x <= .Machine$integer.max && x == floor(x)
  }
  if (!is.function(source$evaluate) || !is.data.frame(source$policies) ||
      !is.data.frame(source$baseline) || nrow(source$baseline) != 1L)
    stop("Supply a CAS source with a policy grid, one baseline and an evaluator.")
  candidates <- .cas_source_table(source$policies)
  baseline <- .cas_source_table(source$baseline)
  if (baseline$id %in% candidates$id)
    stop("The baseline and all candidate policies need distinct, nonempty IDs.")
  if (anyDuplicated(candidates[.cas_source_weights[1:5]]) ||
      any(vapply(candidates[.cas_source_weights[6:8]], function(z) length(unique(z)) > 1L, logical(1))))
    stop("Use distinct settings for the first five weights, with cPRA, pediatric and prior donor fixed.")
  if (!whole(seed, 0) || !whole(initial, 2) || !whole(batches, 0) || !whole(batch_size) ||
      !whole(reps, 2) || !whole(max_reps, reps) || !whole(validation_reps, 2))
    stop("Use whole numbers, at least two initial policies and replicates, and a maximum at least as large as the starting count.")
  if (initial + as.double(batches) * batch_size > nrow(source$policies))
    stop("Initial settings plus all batches exceed the number of available policies.")
  if (!is.numeric(distance_pct) || length(distance_pct) != 1L ||
      !is.finite(distance_pct) || distance_pct < 0 || distance_pct > 100)
    stop("Enter a distance allowance between 0 and 100 percent.")
  rbind(candidates, baseline)
}

# A direct comparison of two independent sample means. Repeated interim
# comparisons guide allocation only. Final comparisons use fresh observations.
.cas_compare <- function(stats, baseline, limit) {
  cap <- limit * baseline$distance
  v <- stats$distance_se^2
  w <- (limit * baseline$distance_se)^2
  df <- (v+w)^2 / (v^2/(stats$n-1) + w^2/(baseline$n-1))
  df[!is.finite(df)] <- Inf
  width <- stats::qt(.95, df) * sqrt(v+w)
  stats$cap <- cap
  stats$upper_gap <- stats$distance - cap + width
  stats$status <- ifelse(stats$upper_gap <= 0, "Within cap",
                         ifelse(stats$distance - cap - width > 0, "Over cap", "Uncertain"))
  stats$status[stats$id == baseline$id] <- "Baseline"
  stats$upper_gap[stats$id == baseline$id] <- NA_real_
  stats
}

.cas_contenders <- function(current) {
  # A potential challenger needs a plausible mortality advantage. Once it
  # clearly exceeds the distance limit, it no longer needs additional draws.
  lo <- current$mortality - 1.645 * current$mortality_se
  hi <- current$mortality + 1.645 * current$mortality_se
  clear <- current$status %in% c("Within cap", "Baseline")
  plausible <- current$status != "Over cap" & lo <= min(hi[clear])
  tied <- plausible & clear & sum(plausible & clear) > 1L
  ifelse(!plausible, "Stop", ifelse(current$status == "Uncertain", "Distance unresolved",
    ifelse(tied, "Mortality estimates overlap", "Keep for comparison")))
}

#' Search CAS policies with surrogate models and adaptive replication
#'
#' Minimize waitlist deaths per 100 patient-years on a finite grid of CAS
#' weights, subject to a limit on the mean of run-level median travel distances.
#'
#' @param source An evaluator from \code{\link{cas_replay_source}} or
#'   \code{\link{cas_live_source}}. Candidate policies must have distinct
#'   combinations of the first five weights. The cPRA, pediatric and prior
#'   donor weights stay fixed across candidates.
#' @param seed Nonnegative whole number for the initial design and the
#'   independent replication seeds.
#' @param initial Number of space-filling initial policies, at least two.
#' @param batches Number of surrogate batches. Zero skips new proposals.
#' @param batch_size Number of previously untested policies in each batch.
#'   The full design must fit the supplied grid.
#' @param reps Starting replications per policy, including the default (at least two).
#' @param max_reps Maximum cumulative search replications per policy.
#'   Set equal to \code{reps} to disable adaptive replication.
#' @param validation_reps Fresh replications per finalist and the default, at least
#'   two. These are additional to the search budget.
#' @param distance_pct Allowed increase in mean travel over the default, expressed
#'   as a percentage from 0 to 100. The default of 5 gives a factor of 1.05.
#' @param progress Optional function of \code{title}, \code{total}, \code{ids}
#'   and \code{added}, called before each stage with its title, number of
#'   completed replications, policy IDs and number of planned new replications.
#' @param x A search result.
#' @param ... Reserved for other print arguments.
#' @param detail Print weights and individual policy outcomes for all draws.
#'
#' @details
#' After a random start, each initial policy maximizes its minimum distance
#' from the previous settings in weight space. Two Gaussian processes fit
#' mortality and log distance. New proposals use expected improvement weighted
#' by predicted feasibility. Each pick updates uncertainty for later picks
#' in the batch. The models refit after observing the whole batch.
#'
#' At most five sampled policies enter the shortlist. One place can go to a
#' policy with better predicted mortality and uncertain feasibility. The search
#' adds samples in doubling rounds for unresolved comparisons, subject to
#' \code{max_reps}. It updates the shared default once per round.
#'
#' Independent validation compares up to two challengers with a fresh default.
#' The approximate one-sided 95 percent Welch upper bound for the candidate
#' mean distance minus the allowed multiple of the default mean must be
#' nonpositive. This is a per-candidate comparison without a simultaneous
#' coverage guarantee. The lowest passing mortality estimate must improve
#' on the default, which is retained otherwise. The historical benchmark,
#' when available, is computed only after this decision.
#'
#' @return A \code{cas_search} list with \code{settings}, stage totals
#'   (\code{stages}), policy events (\code{log}), one row per replication
#'   (\code{draws}), final shortlist estimates (\code{search}), fresh
#'   \code{validation} results, the \code{selected} row and optional grid
#'   \code{reference}. \code{evaluated} excludes the default. \code{search_total}
#'   excludes fresh validation. \code{total} counts all replications.
#'   Printing returns the object invisibly.
#' @examples
#' \dontrun{
#' # From the optimized COMET project directory
#' fit <- optimize_cas(cas_replay_source("shiny_app"))
#' print(fit, detail = TRUE)
#' fit$validation
#' subset(fit$log, id == "355")
#' }
#' @export
optimize_cas <- function(source, seed = 20261220, initial = 75L, batches = 12L,
                         batch_size = 8L, reps = 25L, max_reps = 1000L,
                         validation_reps = 1000L, distance_pct = 5, progress = NULL) {
  policies <- .cas_settings(source, seed, initial, batches, batch_size, reps,
                            max_reps, validation_reps, distance_pct)
  settings <- list(seed = seed, initial = initial, batches = batches, batch_size = batch_size,
                   reps = reps, max_reps = max_reps, validation_reps = validation_reps,
                   distance_pct = distance_pct, mode = source$label)
  limit <- 1 + distance_pct / 100
  base <- nrow(policies)
  x <- as.matrix(policies[-base, .cas_source_weights[1:5]])
  previous <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (is.null(previous)) {
      if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
    } else assign(".Random.seed", previous, .GlobalEnv)
  }, add = TRUE)
  set.seed(seed)
  seen <- .cas_initial(x, initial)
  # Plan unique seeds before callbacks. Reusing one baseline per stage saves
  # draws while making the comparison consistent across policies.
  capacity <- (initial + 1 + as.double(batches)*batch_size)*reps +
    6*(max_reps-reps) + 3*as.double(validation_reps)
  if (capacity > .Machine$integer.max) stop("The replication budget exceeds the distinct seed range.")
  seeds <- sample.int(.Machine$integer.max, capacity, replace = FALSE)
  total <- 0
  draws <- logs <- stages <- list()
  samples <- vector("list", base)
  summary_rows <- function(indices) {
    do.call(rbind, lapply(indices, function(i) {
      z <- samples[[i]]
      n <- nrow(z)
      data.frame(id = policies$id[i], n = n, mortality = mean(z$mortality),
                 distance = mean(z$distance), mortality_se = stats::sd(z$mortality)/sqrt(n),
                 distance_se = stats::sd(z$distance)/sqrt(n))
    }))
  }
  stage <- function(phase, title, indices, add, why, prediction = NULL) {
    step <- length(stages) + 1L
    add <- rep_len(add, length(indices))
    if (!is.null(progress)) progress(title, total, policies$id[indices], sum(add))
    for (k in which(add > 0)) {
      i <- indices[k]
      keys <- seeds[total + seq_len(add[k])]
      z <- source$evaluate(policies[i, , drop = FALSE], keys)
      if (!is.data.frame(z) || nrow(z) != add[k] ||
          !is.numeric(z$mortality) || !is.numeric(z$distance) ||
          any(!is.finite(c(z$mortality,z$distance))) ||
          any(z$distance <= 0) || any(z$mortality < 0))
        stop("Invalid mortality or travel distance for policy ", policies$id[i], " in ", title)
      z <- z[c("mortality", "distance")]
      samples[[i]] <<- rbind(samples[[i]], z)
      draws[[length(draws)+1L]] <<- data.frame(step = step, phase = phase, id = policies$id[i],
                                               seed = keys, z)
      total <<- total + add[k]
    }
    obs <- .cas_compare(summary_rows(indices), summary_rows(base), limit)
    if (is.null(prediction)) {
      prediction <- data.frame(pred_mortality = NA_real_, pred_distance = NA_real_,
                               p_feasible = NA_real_, acquisition = NA_real_)
    }
    logs[[step]] <<- data.frame(step = step, phase = phase, title = title, obs,
                              added = add, total = total-sum(add)+cumsum(add),
                              reason = why, prediction, policies[indices,.cas_source_weights], row.names = NULL)
    stages[[step]] <<- data.frame(step = step, phase = phase, title = title,
                                 count = length(indices), added = sum(add), total = total)
  }
  stage("Baseline", "Default policy", base, reps, "Estimate reference mortality and distance")
  stage("Initial", "Initial draws", seen, reps, "Space-filling design")
  for (b in 0:batches) {
    base_stats <- summary_rows(base)
    obs <- summary_rows(seen)
    gp <- .cas_gp(x, seen, obs$mortality, obs$distance, obs$mortality_se, obs$distance_se,
                  base_stats$distance, base_stats$distance_se, limit,
                  if (b < batches) batch_size else 0L)
    pred <- gp$prediction
    if (b == batches) break
    new <- gp$picks
    stage("Surrogate", paste("Surrogate batch", b+1L), new, reps,
          "Expected improvement weighted by feasibility", pred[new, , drop = FALSE])
    seen <- c(seen,new)
  }

  # Set one validation slot aside for an uncertain but promising alternative.
  ranked <- seen[order(pred$pred_mortality[seen])]
  passing <- ranked[pred$p_feasible[ranked] >= .95]
  possible <- ranked[pred$p_feasible[ranked] >= .05 & pred$p_feasible[ranked] < .95]
  best <- if (length(passing)) pred$pred_mortality[passing[1L]] else Inf
  reserve <- utils::head(possible[pred$pred_mortality[possible] < best], 1L)
  finalists <- c(utils::head(passing, 5L - length(reserve)), reserve)
  if (!length(finalists)) finalists <- ranked[which.max(pred$p_feasible[ranked])]
  reasons <- ifelse(finalists %in% reserve, "Uncertain candidate for further testing",
                    ifelse(finalists %in% passing, "At least 95% predicted feasibility",
                           "Highest predicted feasibility, exploratory only"))
  stage("Shortlist", "Shortlist for replication", finalists, 0L, reasons, pred[finalists,,drop = FALSE])
  active <- c(base, finalists)
  round <- 0L
  repeat {
    current <- .cas_compare(summary_rows(active), summary_rows(base), limit)
    why <- .cas_contenders(current)
    more <- why %in% c("Distance unresolved", "Mortality estimates overlap") & current$n < max_reps
    # Recheck a disagreement between the GP screen and a clear small-sample
    # result once. Subsequent rounds depend only on the accumulated samples.
    recheck <- round == 0L & active %in% reserve & !more & current$n < max_reps
    more[recheck] <- TRUE
    why[recheck] <- "Check uncertain surrogate prediction"
    more[1] <- FALSE
    if (!any(more)) break
    # Refine the default once per round even if several candidates need it.
    more[1] <- current$n[1] < max_reps
    why[1] <- "Refine the shared distance cap"
    round <- round + 1L
    stage("Adaptive", paste("Adaptive round", round), active[more],
          pmin(current$n[more], max_reps-current$n[more]), why[more])
  }
  # Choose at most two challengers for independent confirmation, retaining
  # the strongest clear option if the leading estimated candidate is uncertain.
  order_m <- order(current$mortality)
  candidates <- order_m[order_m != 1L & current$status[order_m] != "Over cap"]
  safe <- candidates[current$status[candidates] == "Within cap"]
  validate <- active[utils::head(unique(c(utils::head(safe,1L), candidates)),2L)]
  if (!length(validate)) validate <- finalists[1L]
  search_total <- total
  # Do not pool search observations with the fresh confirmation sample.
  samples <- vector("list", base)
  stage("Validation", "Independent validation", c(base,validate), validation_reps,
        c("Fresh reference sample", rep("Fresh confirmation sample",length(validate))))
  final <- logs[[length(logs)]]
  eligible <- which(final$status == "Within cap" & final$mortality < final$mortality[1L])
  choice <- if (length(eligible)) eligible[which.min(final$mortality[eligible])] else 1L
  log <- do.call(rbind, logs)
  rownames(log) <- NULL
  reference <- NULL
  if (is.function(source$reference)) {
    ref <- source$reference()
    ref <- ref[match(policies$id, ref$id),,drop=FALSE]
    if (anyNA(ref$id) || !all(is.finite(c(ref$distance,ref$mortality)))) stop("Incomplete reference data.")
    ref$cap <- limit * ref$distance[base]
    feasible <- which(ref$distance[-base] <= ref$cap[-base])
    if (length(feasible)) {
      j <- feasible[which.min(ref$mortality[feasible])]
      reference <- data.frame(ref[j, ], policies[j,.cas_source_weights],
                              evaluated = j %in% seen, row.names = NULL)
    }
  }
  structure(list(settings = settings, stages = do.call(rbind, stages), log = log,
                 draws = do.call(rbind, draws), search = current, validation = final,
                 selected = final[choice, , drop = FALSE], reference = reference,
                 evaluated = length(seen), search_total = search_total, total = total),
            class = "cas_search")
}
