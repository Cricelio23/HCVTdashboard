# ww_core.R - Integrated random walk (IRW) for log10 wastewater concentrations, with non-detects left-censored at the LOD.
# Internal functions (prefix .ww_). Taken from the ww-growth-alert repository (R/methods_statespace.R, R/growth_probability.R, R/alert_rule.R,
# R/realtime.R) so that this folder does not depend on it.
#
#   y_t = x_t + e_t,               e_t ~ N(0, sdR^2)       observation (log10 copies/g)
#   x_t = x_{t-1} + b_{t-1}                                 level
#   b_t = b_{t-1} + v_t,           v_t ~ N(0, sdB^2)       slope (log10 per day)
# Non-detects: the observation is only known to be below log10(LOD); Gaussian moment-matching update (approximate).
# Days without a sample are NA and only propagate the state.

.WW_SDQ <- 1e-6                 # level noise of the IRW (numerically zero)
.WW_P0X <- 100                  # diffuse prior variance of the initial level
.WW_P0B <- 0.05^2               # prior variance of the initial slope
.WW_SDR_MAX <- 1                # upper bound of the observation SD with censoring
.WW_SDB_MIN <- 0.0018           # Local change (dashboard): lowest slope noise of the MAP fit (about the 10th percentile of the series)
.WW_PRIOR <- list(mu = c(log(0.0027), log(0.39)), sd = c(0.6, 0.4))   # prior of the paper (MAP fit): sdB 0.0027, sdR 0.39

# Kalman filter; lim = left-censoring limits (log10 LOD on non-detect days, NA otherwise)
.ww_filter <- function(y, sdB, sdR, lim = NULL, store = FALSE) {
  n <- length(y); q1 <- .WW_SDQ^2; q2 <- sdB^2; r2 <- sdR^2; ll <- 0
  i1 <- which(!is.na(y))[1]
  m1 <- y[i1]; m2 <- 0; p11 <- .WW_P0X; p12 <- 0; p22 <- .WW_P0B
  if (store) { Mf <- Mp <- matrix(NA_real_, n, 2); Pf <- Pp <- matrix(NA_real_, n, 3) }
  for (t in i1:n) {
    m1 <- m1 + m2; a11 <- p11 + 2 * p12 + p22 + q1; a12 <- p12 + p22; a22 <- p22 + q2
    if (store) { Mp[t, ] <- c(m1, m2); Pp[t, ] <- c(a11, a12, a22) }
    if (!is.null(lim) && !is.na(y[t]) && !is.na(lim[t])) {
      S <- a11 + r2; al <- (lim[t] - m1) / sqrt(S); lg <- stats::pnorm(al, log.p = TRUE)
      lam <- exp(stats::dnorm(al, log = TRUE) - lg); f <- min(max(lam * (lam + al), 0), 1)
      ll <- ll + lg; innov <- -sqrt(S) * lam; K1 <- a11 / S; K2 <- a12 / S
      m1 <- m1 + K1 * innov; m2 <- m2 + K2 * innov
      p11 <- a11 - f * K1 * a11; p12 <- a12 - f * K1 * a12; p22 <- a22 - f * K2 * a12
    } else if (!is.na(y[t])) {
      S <- a11 + r2; r <- y[t] - m1
      ll <- ll - 0.5 * (log(2 * pi) + log(S) + r * r / S)
      K1 <- a11 / S; K2 <- a12 / S; m1 <- m1 + K1 * r; m2 <- m2 + K2 * r
      p11 <- a11 - K1 * a11; p12 <- a12 - K1 * a12; p22 <- a22 - K2 * a12
    } else { p11 <- a11; p12 <- a12; p22 <- a22 }
    if (store) { Mf[t, ] <- c(m1, m2); Pf[t, ] <- c(p11, p12, p22) }
  }
  if (store) list(loglik = ll, Mf = Mf, Pf = Pf, Mp = Mp, Pp = Pp, i1 = i1) else ll
}

# Rauch-Tung-Striebel smoother: smoothed level and slope with their SDs (uses the whole series; retrospective)
.ww_smooth <- function(fl) {
  n <- nrow(fl$Mf); Ms <- fl$Mf; Vx <- fl$Pf[, 1]; Vb <- fl$Pf[, 3]
  ms <- fl$Mf[n, ]; Ps <- matrix(c(fl$Pf[n, 1], fl$Pf[n, 2], fl$Pf[n, 2], fl$Pf[n, 3]), 2, 2); Ft <- matrix(c(1, 1, 0, 1), 2, 2)
  if (n > fl$i1) for (t in (n - 1):fl$i1) {
    Pf <- matrix(c(fl$Pf[t, 1], fl$Pf[t, 2], fl$Pf[t, 2], fl$Pf[t, 3]), 2, 2)
    Pp <- matrix(c(fl$Pp[t + 1, 1], fl$Pp[t + 1, 2], fl$Pp[t + 1, 2], fl$Pp[t + 1, 3]), 2, 2)
    J <- Pf %*% Ft %*% solve(Pp)
    ms <- fl$Mf[t, ] + J %*% (ms - fl$Mp[t + 1, ]); Ps <- Pf + J %*% (Ps - Pp) %*% t(J)
    Ms[t, ] <- ms; Vx[t] <- Ps[1, 1]; Vb[t] <- Ps[2, 2]
  }
  list(level = Ms[, 1], level_sd = sqrt(pmax(Vx, 0)), slope = Ms[, 2], slope_sd = sqrt(pmax(Vb, 0)))
}

# Fit of (sdB, sdR). method = "map": maximum a posteriori with the prior of the paper (stable with short series; with long series it is close to the
# maximum-likelihood fit); method = "mle": maximum likelihood, as for the whole-series fits of the paper.
.ww_fit <- function(y, lim = NULL, method = c("map", "mle"), prior = .WW_PRIOR) {
  method <- match.arg(method); capR <- if (is.null(lim)) Inf else .WW_SDR_MAX
  nll <- function(th) {
    v <- .ww_filter(y, exp(th[1]), min(exp(th[2]), capR), lim = lim)
    if (!is.finite(v)) return(1e10)
    -v + if (method == "map") 0.5 * sum(((th - prior$mu) / prior$sd)^2) else 0
  }
  # Local change (dashboard): the MAP fit uses one start, at the prior mean, and a looser tolerance. About 4 times faster; with the
  # dashboard data the parameters changed by at most 1.3 % and, fitted on the whole history, no current status changed.
  map <- method == "map"
  starts <- if (map) list(prior$mu) else list(log(c(0.005, 0.3)), log(c(0.01, 0.1)), log(c(0.002, 0.5)))
  control <- if (map) list(maxit = 300, reltol = 1e-6) else list(maxit = 600, reltol = 1e-8)
  best <- NULL
  for (s in starts) {
    o <- stats::optim(s, nll, method = "Nelder-Mead", control = control)
    if (is.null(best) || o$value < best$value) best <- o
  }
  sdB <- exp(best$par[1]); sdR <- min(exp(best$par[2]), capR)
  # Local change (dashboard): a very noisy series can be fitted with an almost rigid trend that misses short waves. Below .WW_SDB_MIN the
  # slope noise is set to it and the observation SD is estimated again.
  if (map && sdB < .WW_SDB_MIN) {
    sdB <- .WW_SDB_MIN
    sdR <- exp(stats::optimize(function(t) nll(c(log(sdB), t)), log(c(0.05, min(capR, 5))))$minimum)
  }
  list(sdB = sdB, sdR = sdR, convergence = best$convergence, method = method)
}

# Filtered probability of growth: P = P(x_t - x_{t-k} >= delta | data up to t), pg0 = P(x_t - x_{t-k} > 0 | data up to t).
# Exact Gaussian computation on the state augmented with a frozen copy of x_{t-k} (moment matching on the non-detects).
.ww_growth <- function(y, fit, lim = NULL, k = 14L, delta = 0.21) {
  n <- length(y); fl <- .ww_filter(y, fit$sdB, fit$sdR, lim = lim, store = TRUE)
  q1 <- .WW_SDQ^2; q2 <- fit$sdB^2; r2 <- fit$sdR^2
  P <- pg0 <- d_mean <- d_sd <- rep(NA_real_, n)
  t0 <- seq_len(max(0, n - k)); t0 <- t0[!is.na(fl$Mf[t0, 1])]
  if (length(t0)) {
    a <- x <- fl$Mf[t0, 1]; b <- fl$Mf[t0, 2]
    caa <- cax <- cxx <- fl$Pf[t0, 1]; cab <- cxb <- fl$Pf[t0, 2]; cbb <- fl$Pf[t0, 3]
    for (j in seq_len(k)) {
      x <- x + b
      cax <- cax + cab; cxx <- cxx + 2 * cxb + cbb + q1; cxb <- cxb + cbb; cbb <- cbb + q2
      yj <- y[t0 + j]; m <- !is.na(yj); S <- cxx + r2
      Ka <- cax / S; Kx <- cxx / S; Kb <- cxb / S; inn <- ifelse(m, yj - x, 0); mm <- as.numeric(m)
      cj <- if (is.null(lim)) rep(NA_real_, length(t0)) else lim[t0 + j]; ce <- m & !is.na(cj)
      if (any(ce)) {
        al <- ifelse(ce, (cj - x) / sqrt(S), 0); lg <- stats::pnorm(al, log.p = TRUE); lam <- exp(stats::dnorm(al, log = TRUE) - lg)
        inn <- ifelse(ce, -sqrt(S) * lam, inn); mm <- ifelse(ce, pmin(pmax(lam * (lam + al), 0), 1), mm)
      }
      a <- a + Ka * inn; x <- x + Kx * inn; b <- b + Kb * inn
      caa <- caa - mm * Ka * cax; cab <- cab - mm * Ka * cxb
      cbb_n <- cbb - mm * Kb * cxb; cax_n <- cax - mm * Ka * cxx; cxb_n <- cxb - mm * Kx * cxb; cxx_n <- cxx - mm * Kx * cxx
      cax <- cax_n; cxb <- cxb_n; cxx <- cxx_n; cbb <- cbb_n
    }
    dm <- x - a; ds <- sqrt(pmax(caa + cxx - 2 * cax, 1e-12)); tt <- t0 + k
    P[tt] <- stats::pnorm((dm - delta) / ds); pg0[tt] <- stats::pnorm(dm / ds); d_mean[tt] <- dm; d_sd[tt] <- ds
  }
  list(P = P, pg0 = pg0, d_mean = d_mean, d_sd = d_sd, filter = fl)   # d_mean, d_sd: filtered mean and SD of x_t - x_{t-k} (log10)
}

# Quantification requirement: on day t, at least m of the last n samples (up to t) were quantified (non-detects do not count)
.ww_quantified_ok <- function(y, lim, m = 3L, n = 5L) {
  smp <- !is.na(y); q <- smp & is.na(lim); i <- which(smp); ok <- rep(FALSE, length(y))
  if (!length(i)) return(ok)
  cs <- cumsum(q[i]); ns <- cs - c(rep(0, n), utils::head(cs, -n))
  k <- findInterval(seq_along(y), i); ok[k > 0] <- ns[k[k > 0]] >= m
  ok
}

# Alert rule: start when n_days days with P >= p_star have been counted, P >= p_star and start_ok on that day; end when pg0 <= 0.5
# on n_end consecutive days.
# Local change (dashboard): a day with P < p_star but pg0 > 0.5 (the series is still more likely rising than not) pauses the count,
# neither adding to it nor resetting it, for at most n_pause days in a row; this keeps a non-detect near the LOD from restarting a
# rise. The count resets when pg0 <= 0.5 or the pause is longer than n_pause. n_pause = 0 is the original rule (consecutive days).
# Also returns the current count of days with P >= p_star (held during a pause).
.ww_rule <- function(P, pg0, start_ok, p_star = 0.5, n_days = 14L, n_end = 14L, n_pause = 3L) {
  n <- length(P); active <- start <- run_out <- integer(n); on <- FALSE; run <- runend <- held <- 0L
  for (i in seq_len(n)) {
    ok <- !is.na(P[i]) && P[i] >= p_star
    if (ok) { run <- run + 1L; held <- 0L }
    else if (run > 0L && !is.na(pg0[i]) && pg0[i] > 0.5 && held < n_pause) held <- held + 1L
    else { run <- 0L; held <- 0L }
    ne <- !is.na(pg0[i]) && pg0[i] <= 0.5; runend <- if (ne) runend + 1L else 0L
    if (!on && ok && run >= n_days && isTRUE(start_ok[i])) { on <- TRUE; start[i] <- 1L; runend <- 0L }
    else if (on && runend >= n_end) on <- FALSE
    active[i] <- as.integer(on); run_out[i] <- run
  }
  list(active = active, start = start, run = run_out)
}

# Local change (dashboard): rows of each stretch of the series without a gap longer than gap_days between samples (has = day with a sample).
# The days inside such a gap belong to no stretch.
.ww_segments <- function(has, gap_days = 30L) {
  at <- which(has); cut_after <- which(diff(at) > gap_days)
  from <- at[c(1L, cut_after + 1L)]; to <- at[c(cut_after, length(at))]; from[1] <- 1L; to[length(to)] <- length(has)
  Map(seq, from, to)
}

# Episodes (start and end rows) of a 0/1 activity vector
.ww_episodes <- function(active) {
  r <- rle(as.integer(active)); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1L
  data.frame(start = starts[r$values == 1L], end = ends[r$values == 1L])
}

# Growth threshold: percent rise over k days <-> log10 units
.ww_delta <- function(pct) log10(1 + pct / 100)
