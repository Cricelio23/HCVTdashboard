# ww_alert.R - Smoothed series, probability of growth, alert rule and traffic light for one plant and one target.
#
# One fit on the whole series up to the last sample. For the LAST day this is strictly real time: the parameters and the filter use only data up to
# that day. The earlier alert windows use today's parameters (retrospective). In the paper, for ITS rule (no pause, no restart after a gap, one LOD
# per plant and pathogen), whole-series parameters gave almost the same alerts as parameters re-estimated in real time (same onset day in 62 % of
# plant-seasons, within 7 days in 86 %). That agreement has not been measured for the rule of this dashboard (pause, gap restart, pooled LOD, floor on sdB).
# The smoothed level (for display) uses later data; the probability of growth and the alerts use the FILTERED state (data up to each day).

WW_RULES <- list(conservative = list(p_star = 0.5, n_days = 14L, n_end = 14L),   # main rule of the paper
                 early = list(p_star = 0.5, n_days = 10L, n_end = 14L))          # about 5 days earlier, more false alarms
WW_STATUS <- data.frame(code = c("alert", "possible_rise", "no_rise", "insufficient"),
                        label = c("Alert", "Possible rise", "No rise", "Insufficient data"),
                        colour = c("#D7301F", "#FD8D3C", "#31A354", "#969696"))
WW_VALIDATED <- list(threshold = 62, rule = "conservative", targets = c("Influenza_A", "RSV"))   # combination evaluated in the paper

.ww_rule_of <- function(rule) if (is.character(rule)) { if (!rule %in% names(WW_RULES)) stop("unknown rule: ", rule); WW_RULES[[rule]] } else rule

#' Alert for one plant and target.
#' @param d output of ww_prepare() (date, conc, nondetect, lod, y)
#' @param threshold growth regarded as meaningful, in percent over `window` days (62 = the paper; doubling time about 20 days)
#' @param window days over which the growth is measured (14)
#' @param rule "conservative" (P >= 0.5 for 14 days), "early" (10 days) or list(p_star, n_days, n_end)
#' @param min_quantified an alert may start only if at least this many of the last 5 samples were quantified (3)
#' @param nondetects "censor" (left-censored at the LOD; main analysis) or "lod2" (replaced by LOD/2)
#' @param ref_date date of the data download; the series is "insufficient" if its last sample is more than `max_gap` days before it
#' @param min_days days of data before the first estimate (61, as in the paper)
#' @param gap_days a longer stretch without samples restarts the filter and ends any alert (30)
#' @param restart_days days of data after such a gap before the first estimate (30)
#' @param n_pause days in a row on which the count of the alert pauses (see .ww_rule()); 0 = the rule of the paper
#' @param target optional target name, only to flag whether the settings are those evaluated in the paper
#' @return list(daily, episodes, current, diagnostics, settings)
#' `validated` is TRUE only if the rule settings are those evaluated in the paper: threshold 62 %, conservative rule, censoring, no pause
#' (`n_pause = 0`), no restart after a gap (`gap_days = Inf`) and influenza A or RSV. The parameters (whole series, MAP, floor on sdB) and the LOD of the
#' dashboard are never those of the paper, so even then the result is not a replication of it.
ww_alert <- function(d, threshold = 62, window = 14L, rule = "conservative", min_quantified = 3L, nondetects = c("censor", "lod2"),
                     ref_date = NULL, max_gap = 14L, min_days = 61L, fit_method = "map", target = NULL, status_labels = WW_STATUS,
                     gap_days = 30L, restart_days = 30L, n_pause = 3L) {
  nondetects <- match.arg(nondetects); ru <- .ww_rule_of(rule)
  validated <- isTRUE(threshold == WW_VALIDATED$threshold) && identical(rule, WW_VALIDATED$rule) && nondetects == "censor" &&
    n_pause == 0L && !is.finite(gap_days) && (is.null(target) || target %in% WW_VALIDATED$targets)
  settings <- list(threshold = threshold, window = window, rule = ru, rule_name = if (is.character(rule)) rule else "custom",
                   min_quantified = min_quantified, nondetects = nondetects, validated = validated)
  warn <- character(0)
  has <- !is.na(d$y); nq <- sum(has & !d$nondetect)
  ref_date <- if (is.null(ref_date)) max(d$date) else as.Date(ref_date)
  last <- if (any(has)) max(d$date[has]) else as.Date(NA)
  diag <- data.frame(n_days = nrow(d), n_samples = sum(has), n_quantified = nq, pct_nondetect = if (any(has)) round(100 * mean(d$nondetect[has]), 1) else NA_real_,
                     last_sample = last, days_since_last = as.integer(ref_date - last), sdB = NA_real_, sdR = NA_real_, converged = NA, ok = FALSE, note = "")
  st <- function(code) status_labels[match(code, status_labels$code), ]
  empty <- function(note) {
    diag$note <- note
    cur <- data.frame(date = last, status = "insufficient", label = st("insufficient")$label, colour = st("insufficient")$colour, P_growth = NA_real_,
                      days_P_above = NA_integer_, days_in_alert = NA_integer_, level = NA_real_, below_lod = NA, change_pct = NA_real_, change_lo = NA_real_,
                      change_hi = NA_real_, change_below_lod = NA, doubling_time = NA_real_, threshold = threshold, validated = validated)
    list(daily = NULL, episodes = data.frame(start = as.Date(character(0)), end = as.Date(character(0)), ongoing = logical(0)), current = cur, diagnostics = diag, settings = settings)
  }
  if (sum(has) < 10) return(empty("fewer than 10 samples"))
  if (nq < 3) return(empty("fewer than 3 quantified samples"))

  lim <- if (nondetects == "censor") ifelse(d$nondetect & has, log10(d$lod), NA_real_) else NULL
  fit <- tryCatch(.ww_fit(d$y, lim = lim, method = fit_method), error = function(e) NULL)
  if (is.null(fit)) return(empty("the model fit failed"))
  if (fit$convergence != 0) warn <- c(warn, "optimiser did not report convergence")
  # Local change (dashboard): after more than `gap_days` without a sample the level and slope say nothing about what follows, so the filter,
  # the smoother and the rule restart. The days inside the gap have no estimate and no alert, and the first `restart_days` after it give none
  # either. The parameters (sdB, sdR) are still estimated once from the whole series.
  n_d <- nrow(d); segments <- .ww_segments(has, gap_days)
  na <- rep(NA_real_, n_d)
  P <- pg0 <- d_mean <- d_sd <- level <- level_sd <- level_f <- slope_f <- na
  segment <- rep(NA_integer_, n_d); early <- rep(TRUE, n_d); qok <- rep(FALSE, n_d); active <- run <- integer(n_d)
  for (j in seq_along(segments)) {
    i <- segments[[j]]
    gp <- .ww_growth(d$y[i], fit, lim = lim[i], k = window, delta = .ww_delta(threshold))
    fl <- gp$filter; sm <- .ww_smooth(fl)
    segment[i] <- j
    early[i] <- seq_along(i) < (if (j == 1L) min_days else restart_days)
    qok[i] <- if (is.null(lim)) TRUE else .ww_quantified_ok(d$y[i], lim[i], m = min_quantified)
    P[i] <- replace(gp$P, early[i], NA); pg0[i] <- replace(gp$pg0, early[i], NA)
    r <- .ww_rule(P[i], pg0[i], qok[i], ru$p_star, ru$n_days, ru$n_end, n_pause)
    active[i] <- r$active; run[i] <- r$run
    d_mean[i] <- gp$d_mean; d_sd[i] <- gp$d_sd
    level[i] <- sm$level; level_sd[i] <- sm$level_sd; level_f[i] <- fl$Mf[, 1]; slope_f[i] <- fl$Mf[, 2]
  }

  i <- which(!is.na(d$lod)); lod_cf <- d$lod[i][pmax(1L, findInterval(seq_len(nrow(d)), i))]   # LOD of the last sample, carried forward
  daily <- data.frame(date = d$date, conc = d$conc, nondetect = d$nondetect, lod = d$lod, lod_current = lod_cf,
                      below_lod = level < log10(lod_cf),           # with censoring the level below the LOD is biased downwards: show "< LOD", not the value
                      level = level, level_lo = level - 1.96 * level_sd, level_hi = level + 1.96 * level_sd,   # smoothed (retrospective), log10
                      level_filtered = level_f, slope_filtered = slope_f,                                                       # filtered (real time), log10 and log10/day
                      doubling_time = ifelse(slope_f > 0, log10(2) / slope_f, NA_real_),
                      P_growth = P, P_up = pg0, quantified_ok = qok, days_P_above = run, alert = active == 1L, segment = segment)
  # Change over the last `window` days estimated by the model (filtered, real time), in percent with its 80 % interval: the model version of the
  # two-week percent change. Not reported (NA, change_below_lod = TRUE) when the filtered level today or `window` days ago is below the LOD,
  # because there the censored level is biased downwards and the change would be overstated.
  low <- level_f < log10(lod_cf); low_back <- c(rep(TRUE, window), utils::head(low, -window))
  nochg <- early | is.na(d_mean) | low | low_back
  pct <- function(v) ifelse(nochg, NA_real_, 100 * (10^v - 1))
  z <- stats::qnorm(0.9)   # Local change (dashboard): 80 % interval for the change (the level band stays at 95 %)
  daily$change_pct <- pct(d_mean); daily$change_lo <- pct(d_mean - z * d_sd); daily$change_hi <- pct(d_mean + z * d_sd)
  daily$change_below_lod <- !(early | is.na(d_mean)) & (low | low_back)
  code <- ifelse(early | is.na(P), "insufficient", ifelse(daily$alert, "alert", ifelse(P >= ru$p_star, "possible_rise", "no_rise")))
  daily$status <- code; daily$label <- st(code)$label; daily$colour <- st(code)$colour

  ep <- .ww_episodes(daily$alert)
  episodes <- data.frame(start = d$date[ep$start], end = d$date[ep$end], ongoing = ep$end == nrow(d))

  n <- nrow(daily); cur_code <- daily$status[n]
  if (diag$days_since_last > max_gap) { cur_code <- "insufficient"; warn <- c(warn, sprintf("last sample %d days before the reference date", diag$days_since_last)) }
  run_alert <- if (daily$alert[n]) n - utils::tail(ep$start, 1) + 1L else 0L
  current <- data.frame(date = daily$date[n], status = cur_code, label = st(cur_code)$label, colour = st(cur_code)$colour, P_growth = round(daily$P_growth[n], 3),
                        days_P_above = daily$days_P_above[n], days_in_alert = run_alert, level = round(daily$level_filtered[n], 2),
                        below_lod = daily$level_filtered[n] < log10(lod_cf[n]),
                        change_pct = round(daily$change_pct[n]), change_lo = round(daily$change_lo[n]), change_hi = round(daily$change_hi[n]),
                        change_below_lod = daily$change_below_lod[n],
                        doubling_time = round(daily$doubling_time[n], 1), threshold = threshold, validated = validated)
  if (!validated) warn <- c(warn, "threshold, rule, pause, gap restart or target differ from those evaluated in the paper (62 %, conservative, no pause, no restart, influenza A / RSV)")
  diag$sdB <- signif(fit$sdB, 3); diag$sdR <- signif(fit$sdR, 3); diag$converged <- fit$convergence == 0; diag$ok <- TRUE; diag$note <- paste(warn, collapse = "; ")
  list(daily = daily, episodes = episodes, current = current, diagnostics = diag, settings = settings)
}

#' Threshold of a plant and target from the table of ww_calibrate(): the plant's own value if there is one, else the target's ("*"), else `default`.
ww_threshold_for <- function(calibration, site, target, default = 62) {
  if (is.null(calibration)) return(default)
  cal <- as.data.frame(calibration)
  v <- cal$threshold[cal$site_id == site & cal$target == target]
  if (!length(v)) v <- cal$threshold[cal$site_id == "*" & cal$target == target]
  if (length(v)) v[1] else default
}

#' Every plant and target of a WastewaterSCAN download.
#' @param scan data.frame read from scan.csv (already filtered to the plants of interest, or use `sites`)
#' @param targets targets to analyse, e.g. c("Influenza_A", "Influenza_B", "RSV", "SC2_N")
#' @param calibration table from ww_calibrate() (or read_calibration()); the threshold of each plant and target is taken from it (default 62)
#' @param lod_targets targets pooled to estimate the LOD of each plant (default: `targets`)
#' @param ... further arguments of ww_alert() (rule, window, min_quantified, ...)
#' @return list(summary = one row per plant and target with the current state, results = named list of ww_alert() outputs)
ww_alert_all <- function(scan, targets, calibration = NULL, sites = NULL, lod_targets = targets, lod_by = "plant", ref_date = NULL, min_quantified_by = NULL, ...) {
  # Local change (dashboard): `min_quantified_by` = named vector (target -> min_quantified) overriding `min_quantified` for those targets.
  dots <- list(...)
  long <- ww_long(scan, unique(c(targets, lod_targets)))
  if (!is.null(sites)) long <- long[long$site_id %in% sites, ]
  lodded <- ww_lod(long, by = lod_by)
  if (is.null(ref_date)) ref_date <- max(lodded$date[!is.na(lodded$conc)])
  combos <- unique(as.data.frame(lodded)[lodded$target %in% targets & !is.na(lodded$conc), c("site_id", "target")])
  res <- list(); rows <- list()
  for (i in seq_len(nrow(combos))) {
    s <- combos$site_id[i]; tg <- combos$target[i]; key <- paste(s, tg, sep = " || ")
    th <- ww_threshold_for(calibration, s, tg)
    args <- dots
    if (!is.null(min_quantified_by) && tg %in% names(min_quantified_by)) args$min_quantified <- as.integer(min_quantified_by[[tg]])
    out <- tryCatch(do.call(ww_alert, c(list(ww_prepare(lodded, s, tg), threshold = th, ref_date = ref_date, target = tg), args)),
                    error = function(e) list(current = data.frame(date = as.Date(NA), status = "insufficient", label = "Insufficient data", colour = "#969696",
                                                                  P_growth = NA_real_, days_P_above = NA_integer_, days_in_alert = NA_integer_, level = NA_real_,
                                                                  below_lod = NA, change_pct = NA_real_, change_lo = NA_real_, change_hi = NA_real_,
                                                                  change_below_lod = NA, doubling_time = NA_real_, threshold = th, validated = NA),
                                             diagnostics = data.frame(ok = FALSE, note = conditionMessage(e))))
    res[[key]] <- out
    rows[[key]] <- cbind(site_id = s, target = tg, out$current, note = out$diagnostics$note)
  }
  list(summary = do.call(rbind, unname(rows)), results = res, ref_date = ref_date)
}
