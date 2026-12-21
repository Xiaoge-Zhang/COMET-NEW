# Internal helpers for finite-grid CAS optimization. The feature matrix contains
# only weights. Outcome and standard error vectors follow the order of 'seen'.
.cas_initial <- function(x, n) {
  x <- as.matrix(x)
  stopifnot(length(n) == 1L, is.finite(n), n == floor(n), n >= 0,
            n <= nrow(x), all(is.finite(x)))
  if (!n) return(integer())
  # Shuffle before maximin selection so equal gaps do not favour CSV order.
  order <- sample.int(nrow(x))
  x <- x[order, , drop = FALSE]
  nearest <- rep(Inf, nrow(x))
  chosen <- integer(n)
  for (i in seq_len(n)) {
    j <- which.max(nearest)
    chosen[i] <- j
    gap <- rowSums(sweep(x, 2L, x[j, ], "-")^2)
    nearest <- pmin(nearest, round(gap, 12))
    nearest[j] <- -Inf
  }
  order[chosen]
}

# Matern 5/2 correlation, with one length scale per varying weight.
.cas_matern <- function(a, b) {
  d2 <- outer(rowSums(a^2), rowSums(b^2), "+") - 2 * tcrossprod(a, b)
  r <- sqrt(5 * pmax(d2, 0))
  (1 + r + r^2 / 3) * exp(-r)
}

.cas_lengths <- function(x, y, noise) {
  # Optimize log length scales by marginal likelihood. The analytic gradient
  # shares the Cholesky factorization with the likelihood at each step.
  n <- nrow(x)
  terms <- vapply(seq_len(ncol(x)), function(j) {
    as.vector(5 * outer(x[, j], x[, j], "-")^2)
  }, numeric(n * n))
  cache <- new.env(parent = emptyenv())
  evaluate <- function(theta) {
    if (identical(theta, cache$theta)) return(cache)
    w <- exp(-2 * theta)
    r <- sqrt(matrix(terms %*% w, n, n))
    e <- exp(-r)
    k <- (1 + r + r^2 / 3) * e
    diag(k) <- diag(k) + noise
    u <- chol(k)
    a <- backsolve(u, backsolve(u, y, transpose = TRUE))
    cache$value <- sum(log(diag(u))) + sum(y * a) / 2
    factor <- (chol2inv(u) - tcrossprod(a)) * (1 + r) * e / 6
    cache$gradient <- w * as.vector(crossprod(terms, as.vector(factor)))
    cache$theta <- theta
    cache
  }
  fit <- stats::optim(rep(log(2), ncol(x)), function(v) evaluate(v)$value,
                      function(v) evaluate(v)$gradient, method = "L-BFGS-B",
                      lower = log(0.05), upper = log(50), control = list(maxit = 25))
  exp(fit$par)
}

.cas_posterior <- function(x, seen, y, se) {
  center <- mean(y)
  spread <- sqrt(mean((y - center)^2))
  varying <- spread > 1e-10
  if (!varying) spread <- max(stats::median(se), abs(center) / 100, 1e-5)
  y <- (y - center) / spread
  noise <- (se / spread)^2 + 1e-7
  widths <- sqrt(colMeans(sweep(x, 2L, colMeans(x), "-")^2))
  widths[widths < 1e-10] <- 1
  x <- sweep(x, 2L, widths, "/")
  if (varying) {
    lengths <- .cas_lengths(x[seen, , drop = FALSE], y, noise)
    x <- sweep(x, 2L, lengths, "/")
  }
  cross <- .cas_matern(x[seen, , drop = FALSE], x)
  k <- cross[, seen, drop = FALSE]
  diag(k) <- 1 + noise
  u <- chol(k)
  v <- backsolve(u, cross, transpose = TRUE)
  mu <- center + spread * as.vector(crossprod(backsolve(u, y, transpose = TRUE), v))
  list(mean = mu, variance = pmax(1 - colSums(v^2), 0), spread = spread,
       x = x, v = v, future_noise = stats::median(noise))
}

.cas_condition <- function(gp, j) {
  # Within a batch, pretend the selected policy returned its predicted mean.
  # Only uncertainty changes. Compute a single column of the conditional
  # covariance, avoiding a large square matrix over unobserved policies.
  k <- as.vector(.cas_matern(gp$x[j, , drop = FALSE], gp$x))
  col <- k - as.vector(crossprod(gp$v[, j], gp$v))
  update <- col / sqrt(gp$variance[j] + gp$future_noise)
  gp$v <- rbind(gp$v, update)
  gp$variance <- pmax(gp$variance - update^2, 0)
  gp
}

.cas_log_ei <- function(best, mu, sigma) {
  # Expected improvement for minimization. Avoid cancellation in the far
  # left tail where the PDF and z * CDF have nearly opposite values.
  z <- (best - mu) / sigma
  tail <- z < -10
  answer <- numeric(length(z))
  t <- z[!tail]
  answer[!tail] <- log(stats::dnorm(t) + t * stats::pnorm(t))
  t <- z[tail]
  r <- 1 / t^2
  answer[tail] <- stats::dnorm(t, log = TRUE) + log(r) +
    log1p(-3 * r + 15 * r^2 - 105 * r^3)
  answer + log(sigma)
}

.cas_gp <- function(x, seen, mortality, distance, mortality_se, distance_se,
                    baseline_distance, baseline_se, limit, batch_size) {
  x <- as.matrix(x)
  stopifnot(ncol(x) == 5L, all(is.finite(x)), length(seen) > 0L,
            all(seen %in% seq_len(nrow(x))), !anyDuplicated(seen),
            all(lengths(list(mortality, distance, mortality_se, distance_se)) == length(seen)),
            all(is.finite(c(mortality, distance, mortality_se, distance_se,
                            baseline_distance, baseline_se, limit, batch_size))),
            all(distance > 0), all(c(mortality_se, distance_se, baseline_se) >= 0),
            baseline_distance > 0, limit > 0, batch_size >= 0, batch_size == floor(batch_size))
  # Separate zero efficiency from the smoother positive range.
  efficiency <- x[, 5L]
  positive <- efficiency[efficiency > 0]
  dx <- cbind(x[, 1:4, drop = FALSE], log(pmax(efficiency, min(c(1, positive)))),
              as.numeric(efficiency == 0))
  m <- .cas_posterior(x, seen, mortality, mortality_se)
  d <- .cas_posterior(dx, seen, log(distance), distance_se / distance)
  log_cap <- log(limit * baseline_distance)
  # A single independently sampled reference contributes uncertainty once,
  # not one copy per policy. Its variance stays fixed within a batch.
  ref_var <- (baseline_se / baseline_distance)^2
  possible <- seen[d$mean[seen] <= log_cap]
  best <- if (length(possible)) min(m$mean[possible]) else max(m$mean[seen])
  size <- min(batch_size, nrow(x) - length(seen))
  picks <- integer(size)
  for (i in seq_len(max(1L, size))) {
    sm <- pmax(m$spread * sqrt(m$variance), 1e-12)
    sd <- pmax(sqrt(ref_var + d$spread^2 * d$variance), 1e-12)
    log_p <- stats::pnorm((log_cap - d$mean) / sd, log.p = TRUE)
    score <- .cas_log_ei(best, m$mean, sm) + log_p
    if (i == 1L) {
      prediction <- data.frame(pred_mortality = m$mean, pred_distance = exp(d$mean),
                               p_feasible = exp(log_p), acquisition = exp(score))
      prediction$acquisition[seen] <- NA_real_
    }
    if (!size) break
    score[c(seen, picks)] <- -Inf
    j <- which.max(score)
    picks[i] <- j
    # Log both quantities at the time of this pick, after conditioning on
    # earlier picks in the same batch. The predicted means are unchanged.
    prediction$p_feasible[j] <- exp(log_p[j])
    prediction$acquisition[j] <- exp(score[j])
    if (i < size) {
      m <- .cas_condition(m, j)
      d <- .cas_condition(d, j)
    }
  }
  list(picks = picks, prediction = prediction)
}
