.search_fixture <- function() {
  w <- seq(.15, .35, by = .02)
  grid <- data.frame(
    id = paste0("p", seq_along(w)), wl_weight = w, post_tx_weight = .5 - w,
    abo_weight = .05, height_weight = .05, efficiency_weight = .1,
    cpra_weight = .05, peds_weight = .2, pld_weight = .05
  )
  grid$id[1] <- "base"
  evaluate <- function(policy, seeds) {
    data.frame(mortality = 20 - 10 * policy$wl_weight + (seeds %% 7) / 10000,
               distance = 100 - policy$wl_weight + (seeds %% 5) / 10000)
  }
  list(label = "Synthetic", policies = grid[-1, ], baseline = grid[1, ],
       evaluate = evaluate)
}

.short_search <- function(source, seed = 21, progress = NULL) {
  optimize_cas(source, seed = seed, initial = 4, batches = 2, batch_size = 2,
               reps = 4, max_reps = 4, validation_reps = 7, progress = progress)
}

test_that("distinct proposals, seeds and stage counts reconcile with actual draws", {
  notices <- list()
  callback <- function(title, total, ids, added) {
    notices[[length(notices) + 1L]] <<- list(before = total, ids = ids, added = added)
  }
  result <- .short_search(.search_fixture(), progress = callback)
  stages <- result$stages
  log <- result$log
  draws <- result$draws
  proposals <- log[log$phase %in% c("Initial", "Surrogate"), ]
  expect_equal(result$evaluated, 8)
  expect_equal(length(unique(proposals$id)), 8)
  expect_false("base" %in% proposals$id)
  expect_true(all(is.na(log$pred_mortality[log$phase == "Initial"])))
  model <- log[log$phase == "Surrogate", ]
  expect_true(all(is.finite(as.matrix(model[c("pred_mortality", "pred_distance",
                                               "acquisition", "p_feasible")]))))
  expect_true(all(model$p_feasible >= 0 & model$p_feasible <= 1))
  expect_equal(stages$phase, c("Baseline", "Initial", "Surrogate", "Surrogate",
                               "Shortlist", "Validation"))
  expect_equal(stages$added, c(4, 16, 8, 8, 0, 21))
  expect_equal(stages$total, cumsum(stages$added))
  expect_equal(log$total, cumsum(log$added))
  expect_equal(result$search_total, 36)
  expect_equal(result$total, 57)
  expect_equal(nrow(draws), result$total)
  expect_equal(anyDuplicated(draws$seed), 0)
  expect_equal(tabulate(draws$step, nbins = nrow(stages)), stages$added)
  expect_equal(vapply(notices, function(x) x$before, numeric(1)), stages$total - stages$added)
  expect_equal(vapply(notices, function(x) x$added, numeric(1)), stages$added)
  expect_equal(vapply(notices, function(x) length(x$ids), integer(1)), stages$count)
  expect_true(all(result$validation$n == 7))
  expect_identical(result$selected$status, "Within cap")
  for (id in result$validation$id) {
    held <- draws[draws$phase == "Validation" & draws$id == id, ]
    row <- result$validation[result$validation$id == id, ]
    expect_equal(row$mortality, mean(held$mortality))
    expect_equal(row$distance, mean(held$distance))
  }
})

test_that("logged feasibility accounts for earlier picks within each batch", {
  x <- as.matrix(.search_fixture()$policies[, .cas_source_weights[1:5]])
  # Predicted travel is just inside the cap. Conditioning on a nearby policy
  # reduces uncertainty and therefore raises the next pick's feasibility.
  propose <- function(size) .cas_gp(
    x, c(1, 4, 7, 10), rep(12, 4), rep(104.7, 4), rep(.1, 4), rep(.3, 4),
    100, .02, 1.05, size
  )
  before <- propose(0)$prediction
  batch <- propose(3)
  p <- batch$picks
  expect_equal(batch$prediction$p_feasible[p[1]], before$p_feasible[p[1]])
  expect_true(all(batch$prediction$p_feasible[p[-1]] > before$p_feasible[p[-1]]))
  expect_equal(batch$prediction$pred_distance[p], before$pred_distance[p])
})

test_that("fixed seeds reproduce the search independently of the optional reference", {
  src <- .search_fixture()
  set.seed(42)
  prior <- .Random.seed
  plain <- .short_search(src)
  expect_identical(.Random.seed, prior)
  expect_identical(plain, .short_search(src))
  expect_false(identical(plain$draws$seed, .short_search(src, seed = 22)$draws$seed))
  # Even an artificial winner never queried by the search must not affect it.
  unseen <- setdiff(src$policies$id, plain$draws$id)[1]
  src$reference <- function() {
    ids <- c("base", rev(src$policies$id))
    data.frame(id = ids, mortality = ifelse(ids == unseen, 0, 20), distance = 100)
  }
  assessed <- .short_search(src)
  expect_identical(assessed$reference$id, unseen)
  expect_false(assessed$reference$evaluated)
  expect_identical(assessed$draws, plain$draws)
  expect_identical(assessed$selected, plain$selected)
})

test_that("borderline policies are topped up to the exact limit and remain unconfirmed", {
  src <- .search_fixture()
  src$evaluate <- function(policy, seeds) {
    # Symmetric distances keep the mean exactly on the cap in every even-sized batch.
    baseline <- policy$id == "base"
    data.frame(mortality = if (baseline) 20 else 10,
               distance = if (baseline) rep(100, length(seeds)) else
                 rep(c(103, 107), length.out = length(seeds)))
  }
  fit <- optimize_cas(src, initial = 4, batches = 0, reps = 4, max_reps = 18,
                      validation_reps = 6, distance_pct = 5)
  adaptive <- fit$log[fit$log$phase == "Adaptive", ]
  expect_equal(adaptive$added[adaptive$id == "base"], c(4, 8, 2))
  expect_equal(adaptive$n[adaptive$id != "base"], c(8, 16, 18))
  expect_equal(fit$search_total, 5 * 4 + 2 * (18 - 4))
  expect_equal(fit$total, fit$search_total + 2 * 6)
  expect_equal(fit$validation$cap, c(105, 105))
  expect_identical(fit$validation$status, c("Baseline", "Uncertain"))
  expect_identical(fit$selected$id, "base")
})

test_that("adaptive replication stops early when distance uncertainty resolves", {
  src <- .search_fixture()
  src$evaluate <- function(policy, seeds) {
    if (policy$id == "base") return(data.frame(mortality = 20, distance = rep(100, length(seeds))))
    data.frame(mortality = 10, distance = rep(c(102, 106), length.out = length(seeds)))
  }
  fit <- optimize_cas(src, initial = 4, batches = 0, reps = 4, max_reps = 64,
                      validation_reps = 24, distance_pct = 5)
  challenger <- fit$log[fit$log$phase == "Adaptive" & fit$log$id != "base", ]
  expect_equal(challenger$n, c(8, 16))
  expect_identical(challenger$status, c("Uncertain", "Within cap"))
  expect_true(all(fit$search$n < 64))
  expect_identical(fit$selected$id, challenger$id[1])
})

test_that("independent validation vetoes an over-cap or inferior candidate", {
  src <- .search_fixture()
  for (failure in c("distance", "mortality")) {
    src$evaluate <- function(policy, seeds) {
      candidate <- policy$id != "base"
      validation <- length(seeds) == 7
      m <- if (!candidate) 20 else if (validation && failure == "mortality") 21 else 10
      d <- if (candidate && validation && failure == "distance") 110 else 100
      data.frame(mortality = rep(m, length(seeds)), distance = d)
    }
    fit <- .short_search(src)
    expect_identical(fit$selected$id, "base")
    expect_true(all(fit$search$status[-1] == "Within cap"))
    expected <- if (failure == "distance") "Over cap" else "Within cap"
    expect_true(all(fit$validation$status[-1] == expected))
  }
})

test_that("invalid grids, budgets and evaluator results are rejected", {
  src <- .search_fixture()
  expect_error(.short_search(src, seed = -1), "whole numbers")
  expect_error(optimize_cas(src, initial = 4, batches = 2, batch_size = 4), "exceed")
  expect_error(optimize_cas(src, initial = 2, batches = 0, distance_pct = Inf), "allowance")
  expect_error(optimize_cas(src, reps = 5, max_reps = 4), "whole numbers")
  duplicate <- src
  duplicate$baseline$id <- src$policies$id[1]
  expect_error(.short_search(duplicate), "distinct")
  invalid <- src
  invalid$policies$wl_weight[1] <- -.5
  expect_error(.short_search(invalid), "nonnegative")
  src$evaluate <- function(policy, seeds) data.frame(mortality = NA_real_, distance = seeds)
  expect_error(.short_search(src), "Invalid mortality")
})
