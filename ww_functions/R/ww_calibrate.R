# ww_calibrate.R - Growth threshold for each target and plant, chosen once on the history of the series and then kept fixed.
#
# Criterion: the HIGHEST candidate threshold (fewest alerts) whose alert rule still detects at least `min_detect` of the past waves.
#   * Past waves: local maxima of the smoothed level of the IRW (largest value within +-45 days, not in the last 30 days of the series) that rise at least
#     `min_rise` log10 above the lowest level since the previous maximum (searched at most 240 days back) and whose peak is above the LOD (a rise that
#     stays below the LOD is not measurable); as in Supplementary Section "Growth threshold" of the paper.
#   * A wave is detected if an alert episode starts between 30 days before its trough and its peak. Episodes that start in no such window are counted
#     as alerts outside waves (per year of data).
#   * The rule, window and quantification requirement are those that will be used in the dashboard (ww_alert()).
# Target threshold: pooled over the plants. Plant threshold: chosen on the plant alone only if it has at least `min_waves_plant` waves; otherwise the
# plant inherits the target's threshold.
# CAUTION: the waves come from the same model and series, so the calibration describes the trade-off in the history; it does not validate the alerts.
# Run it once (for example before each season) and keep the table fixed; recalibrating at every update would change the past alerts.

.ww_find_waves <- function(s, lod_log, min_rise = 0.3, W = 45L, back = 240L) {
  ok <- which(!is.na(s)); n <- length(s); if (length(ok) < 2 * W) return(data.frame())
  pk <- ok[vapply(ok, function(i) s[i] == max(s[max(ok[1], i - W):min(n, i + W)], na.rm = TRUE) && i <= n - 30 && i > ok[1] + 14, logical(1))]
  pk <- pk[c(TRUE, diff(pk) > 1)]
  out <- lapply(seq_along(pk), function(j) {
    i <- pk[j]; lo <- max(if (j == 1) ok[1] else pk[j - 1], i - back); k <- lo - 1L + which.min(s[lo:i]); rise <- s[i] - s[k]
    if (rise < min_rise || i - k < 14 || s[i] < lod_log) return(NULL)
    data.frame(i_trough = k, i_peak = i, rise = rise)
  })
  do.call(rbind, out)
}

# Calibration statistics of one series for every candidate threshold
.ww_calib_series <- function(d, grid, window, rule, min_quantified, min_rise, min_days, fit_method) {
  has <- !is.na(d$y); if (sum(has) < 10 || sum(has & !d$nondetect) < 3) return(NULL)
  lim <- ifelse(d$nondetect & has, log10(d$lod), NA_real_)
  fit <- .ww_fit(d$y, lim = lim, method = fit_method)
  fl <- .ww_filter(d$y, fit$sdB, fit$sdR, lim = lim, store = TRUE); s <- .ww_smooth(fl)$level
  w <- .ww_find_waves(s, log10(stats::median(d$lod[has], na.rm = TRUE)), min_rise = min_rise)
  if (is.null(w)) w <- data.frame()
  qok <- .ww_quantified_ok(d$y, lim, m = min_quantified); early <- seq_len(nrow(d)) < min_days
  years <- as.numeric(max(d$date[has]) - min(d$date[has])) / 365.25
  do.call(rbind, lapply(grid, function(th) {
    gp <- .ww_growth(d$y, fit, lim = lim, k = window, delta = .ww_delta(th))
    r <- .ww_rule(replace(gp$P, early, NA), replace(gp$pg0, early, NA), qok, rule$p_star, rule$n_days, rule$n_end)
    st <- which(r$start == 1L)
    det <- 0L; lead <- numeric(0); inwin <- rep(FALSE, length(st))
    if (nrow(w)) for (j in seq_len(nrow(w))) {
      hit <- st >= w$i_trough[j] - 30 & st <= w$i_peak[j]; inwin <- inwin | hit
      if (any(hit)) { det <- det + 1L; lead <- c(lead, w$i_peak[j] - min(st[hit])) }
    }
    data.frame(threshold = th, waves = nrow(w), detected = det, episodes = length(st), outside = sum(!inwin), years = years,
               lead_sum = sum(lead))
  }))
}

.ww_pick <- function(tab, min_detect) {
  tab <- tab[order(tab$threshold), ]; rate <- ifelse(tab$waves > 0, tab$detected / tab$waves, NA_real_)
  if (all(is.na(rate))) return(list(i = nrow(tab), met = FALSE))           # no waves: the highest candidate
  target_rate <- min(min_detect, max(rate, na.rm = TRUE))                    # if no threshold reaches min_detect: the best detection achievable
  okk <- which(!is.na(rate) & rate >= target_rate - 1e-9)
  list(i = max(okk), met = max(rate, na.rm = TRUE) >= min_detect)          # the highest threshold that reaches it (lowering it detects no more waves)
}

#' Choose the growth threshold of every target and plant.
#' @param scan data.frame read from scan.csv
#' @param targets targets to calibrate; @param sites optional plants (site_id "Site_Name | State")
#' @param grid candidate thresholds, percent over `window` days. The default stops at 62 %, the value evaluated in the paper.
#' @param min_detect share of past waves that must be detected (0.9)
#' @param min_waves_plant waves a plant needs to get its own threshold (5)
#' @param path optional CSV file where the table is written
#' @return list(thresholds = table used by ww_alert_all(): site_id ("*" = whole target), target, threshold, source, waves, detected_pct, alerts_outside_per_year,
#'   mean_lead_days, criterion_met, calibrated_on; grid = statistics of every candidate threshold)
ww_calibrate <- function(scan, targets, sites = NULL, grid = c(25, 30, 40, 50, 62), min_detect = 0.9, min_waves_plant = 5L,
                         window = 14L, rule = "conservative", min_quantified = 3L, min_rise = 0.3, min_days = 61L,
                         lod_targets = targets, lod_by = "plant", fit_method = "map", path = NULL) {
  ru <- .ww_rule_of(rule)
  long <- ww_long(scan, unique(c(targets, lod_targets))); if (!is.null(sites)) long <- long[long$site_id %in% sites, ]
  lodded <- ww_lod(long, by = lod_by)
  combos <- unique(as.data.frame(lodded)[lodded$target %in% targets & !is.na(lodded$conc), c("site_id", "target")])
  g <- do.call(rbind, lapply(seq_len(nrow(combos)), function(i) {
    x <- tryCatch(.ww_calib_series(ww_prepare(lodded, combos$site_id[i], combos$target[i]), grid, window, ru, min_quantified, min_rise, min_days, fit_method),
                  error = function(e) NULL)
    if (is.null(x)) NULL else cbind(site_id = combos$site_id[i], target = combos$target[i], x)
  }))
  if (is.null(g)) stop("no series could be calibrated")
  summ <- function(tab, site, tg, source) {
    p <- .ww_pick(tab, min_detect); r <- tab[order(tab$threshold), ][p$i, ]
    data.frame(site_id = site, target = tg, threshold = r$threshold, source = source, waves = r$waves,
               detected_pct = round(100 * r$detected / max(r$waves, 1), 1), alerts_outside_per_year = round(r$outside / r$years, 2),
               mean_lead_days = round(r$lead_sum / max(r$detected, 1), 1), criterion_met = p$met, calibrated_on = Sys.Date())
  }
  out <- list()
  for (tg in unique(g$target)) {
    gt <- g[g$target == tg, ]
    pooled <- stats::aggregate(cbind(waves, detected, episodes, outside, years, lead_sum) ~ threshold, data = gt, FUN = sum)
    base <- summ(pooled, "*", tg, "target (pooled over plants)"); out[[length(out) + 1]] <- base
    for (s in unique(gt$site_id)) {
      gs <- gt[gt$site_id == s, ]
      if (gs$waves[1] >= min_waves_plant) out[[length(out) + 1]] <- summ(gs, s, tg, "plant")
      else {                                                            # inherits the target threshold; its own statistics at that threshold are reported
        r <- gs[gs$threshold == base$threshold, ]; b <- base; b$site_id <- s
        b$source <- sprintf("target (plant has %d waves < %d)", r$waves, min_waves_plant); b$waves <- r$waves
        b$detected_pct <- if (r$waves > 0) round(100 * r$detected / r$waves, 1) else NA_real_
        b$alerts_outside_per_year <- round(r$outside / r$years, 2); b$mean_lead_days <- if (r$detected > 0) round(r$lead_sum / r$detected, 1) else NA_real_
        b$criterion_met <- NA
        out[[length(out) + 1]] <- b
      }
    }
  }
  thr <- do.call(rbind, out); rownames(thr) <- NULL
  if (!is.null(path)) utils::write.csv(thr, path, row.names = FALSE)
  list(thresholds = thr, grid = g)
}

#' Read a calibration table written by ww_calibrate(path = ...).
read_calibration <- function(path) utils::read.csv(path, stringsAsFactors = FALSE)
