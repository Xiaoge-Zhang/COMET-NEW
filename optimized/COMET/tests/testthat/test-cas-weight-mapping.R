test_that("both CAS variants apply unequal height and cPRA weights to the correct subscores", {
  candidates <- syn_cands[1:2, ]
  # At these endpoints the transformed subscores are either zero or one.
  candidates$phgt <- c(1, 0)
  candidates$pcpra <- c(0, 1)

  for (score in list(calculate_sub_cas, calculate_sub_cas_pre_abo)) {
    result <- score(
      candidates, wl_cap = 365, post_tx_cap = 1826,
      wl_weight = 0, post_tx_weight = 0, peds_weight = 0, pld_weight = 0,
      abo_weight = 0, height_weight = 0.10, cpra_weight = 0.05
    )
    expect_equal(result$lu_score, c(0.10, 0.05))
    expect_equal(result$ov_rank, c(1, 2))
  }
})
