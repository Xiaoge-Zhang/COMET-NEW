.source_fixtures <- function() {
  params <- data.frame(
    params_1 = c("candidate", "default"), default = c(FALSE, TRUE),
    wl_weight = c(.35, .25), post_tx_weight = c(.15, .25), abo_weight = .05,
    height_weight = .05, efficiency_weight = .1, cpra_weight = .05,
    peds_weight = .2, pld_weight = .05
  )
  skew <- data.frame(
    params[c(2, 1, 1, 2), ], name = "ov", value = "ov", method = "Amended-CAS",
    mods_id = c("wld_ppy", "med_dist", "wld_ppy", "med_dist"),
    xi = c(16, 275, 13, 265), omega = c(1, 5, 1, 7), alpha = c(0, 1, -1, 0)
  )
  list(params = params, skew = skew)
}

test_that("replay joins fits by ID, samples in reported units and preserves RNG", {
  z <- .source_fixtures()
  src <- cas_replay_source(params = z$params, skew = z$skew)
  expect_identical(src$baseline$id, "default")
  expect_identical(src$policies$id, "candidate")
  expect_equal(src$reference()$mortality, c(13 - 1/sqrt(pi), 16))
  expect_equal(src$reference()$distance, c(275 + 5/sqrt(pi), 265))
  set.seed(75)
  saved <- .Random.seed
  y <- src$evaluate(src$policies, 1:2000)
  expect_identical(.Random.seed, saved)
  expect_identical(names(y), c("mortality", "distance"))
  expect_identical(src$evaluate("candidate", 1:3), y[1:3, ])
  expect_equal(mean(y$mortality), 13 - 1/sqrt(pi), tolerance = .01)
  expect_equal(mean(y$distance), 275 + 5/sqrt(pi), tolerance = .005)
  expect_error(src$evaluate("unknown", 1), "known policy ID")
  expect_error(src$evaluate("candidate", NA_integer_), "integer seeds")
  expect_error(src$evaluate(transform(src$policies, wl_weight = .35 + .01,
                                     post_tx_weight = .15 - .01), 1), "do not match")
})

test_that("inconsistent grid or fits fail before simulation", {
  z <- .source_fixtures()
  expect_error(cas_replay_source(params = z$params), "both")
  expect_error(cas_replay_source(params = z$params, skew = z$skew[-1, ]), "one overall")
  z$skew$height_weight[3] <- .15
  expect_error(cas_replay_source(params = z$params, skew = z$skew), "Inconsistent weights")
  z$params$abo_weight[1] <- -1
  expect_error(cas_replay_source(params = z$params, skew = z$skew), "fractions")
})

test_that("live CAS23 source maps parameters and converts deaths per year to per 100", {
  skip_if_not_installed("testthat", minimum_version = "3.2.0")
  z <- .source_fixtures()
  replay <- cas_replay_source(params = z$params, skew = z$skew)
  expect_error(cas_live_source(replay$policies, replay$policies), "distinct ID")
  expect_error(cas_live_source(replay$policies, replay$baseline, days = 1), "days")
  src <- cas_live_source(replay$policies, replay$baseline)
  expect_null(src$reference)
  testthat::local_mocked_bindings(
    run = function(simulator) {
      w <- policyParams(simulator@policy)
      stopifnot(identical(w$match_alg, match_cas), w$wl_model == "CAS23",
                w$wl_weight == .35, simulator@config@days == 730,
                simulator@config@can_start == 1250)
      COMETResult(simulator@policy, simulator@config, list(seed = simulator@config@seed))
    },
    eval_simulation = function(COMET, wl_censor_date, post_tx_censor_date) {
      stopifnot(inherits(COMET, "COMET"), wl_censor_date == 730, post_tx_censor_date == 730)
      data.frame(wld_ppy = .125, med_dist = 270 + COMET$seed)
    },
    .package = "COMETopt"
  )
  expect_equal(src$evaluate(replay$policies, 1:2),
               data.frame(mortality = c(12.5, 12.5), distance = c(271, 272)))
})
