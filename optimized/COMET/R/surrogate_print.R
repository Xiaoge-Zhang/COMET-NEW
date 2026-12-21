#' @rdname optimize_cas
#' @export
print.cas_search <- function(x, ..., detail = FALSE) {
  s <- x$settings
  say <- function(...) cat(sprintf(...), "\n", sep = "")
  weights <- function(policy) {
    paste(sprintf("%s %g%%", c("WLAUC", "PTAUC", "ABO", "height", "efficiency",
                              "cPRA", "pediatric", "prior donor"),
                  100 * as.numeric(policy[1, .cas_source_weights])), collapse = ", ")
  }
  say("COMET  |  %s  |  seed %d", s$mode, s$seed)
  say("Minimize waitlist deaths per 100 patient-years. Distance is the mean of run medians in NM.")
  say("Distance allowance +%g%%. Start with %d replicates per policy, adapt up to %d.",
      s$distance_pct, s$reps, s$max_reps)
  if (!is.null(x$reference))
    say("Replay uses synthetic draws from historical fits. No live COMET runs.")
  say("\nSEARCH TRACE")
  say("Each policy shows its new (+) and cumulative (n) draws. Validation starts fresh.")
  for (step in x$stages$step) {
    z <- x$log[x$log$step == step, ]
    say("%02d  %-27s  +%-6d %d total", step, z$title[1], sum(z$added), max(z$total))
    if (!detail && z$phase[1] %in% c("Initial", "Surrogate")) {
      cat(strwrap(paste(z$id, collapse = ", "), width = 90, indent = 4, exdent = 4), sep = "\n")
      next
    }
    for (i in seq_len(nrow(z))) {
      r <- z[i, ]
      say("    #%-5s +%-4d n=%-4d  mortality %6.3f  distance %6.2f  cap %6.2f  %s",
          r$id, r$added, r$n, r$mortality, r$distance, r$cap, r$status)
      say("           Reason at entry  |  %s", r$reason)
      if (r$phase == "Validation" && is.finite(r$upper_gap))
        say("           Upper bound on distance minus cap  |  %+.3f NM", r$upper_gap)
      if (detail) {
        say("           %s", weights(r))
        if (is.finite(r$p_feasible)) {
          say("           GP estimate  mortality %.3f  distance %.2f  feasibility %.1f%%",
              r$pred_mortality, r$pred_distance, 100 * r$p_feasible)
        }
      }
    }
  }
  say("\nFINAL DECISION")
  say("Validation uses %d fresh replicates per policy. The one-sided 95%% upper bound",
      s$validation_reps)
  say("on distance minus the cap must be <= 0 NM and mortality must beat the default.")
  choice <- x$selected
  say("%s #%s  |  %.3f deaths per 100 patient-years  |  %.2f NM  |  cap %.2f NM",
      if (choice$status == "Baseline") "Retained baseline" else "Selected policy",
      choice$id, choice$mortality, choice$distance, choice$cap)
  say("    %s", weights(choice))
  if (!is.null(x$reference)) {
    ref <- x$reference
    say("Historical grid optimum #%s  |  %.3f deaths per 100 patient-years  |  %.2f NM  |  cap %.2f NM",
        ref$id, ref$mortality, ref$distance, ref$cap)
    say("    %s", weights(ref))
    say("    Checked after selection. %s", if (choice$id == ref$id) "Selected the grid optimum."
        else if (ref$evaluated) "Evaluated but did not select the grid optimum."
        else "The search did not evaluate this policy.")
  }
  adaptive <- sum(x$stages$added[x$stages$phase == "Adaptive"])
  say("Evaluated %d candidate policies plus the default.", x$evaluated)
  say("%d total replications = %d initial and surrogate (including default) + %d adaptive + %d validation.",
      x$total, x$search_total - adaptive, adaptive, x$total - x$search_total)
  invisible(x)
}
