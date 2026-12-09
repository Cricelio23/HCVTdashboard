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
  if (!length(pk)) return(data.frame())                                  # Local change (dashboard): a stretch with no peak
  pk <- pk[c(TRUE, diff(pk) > 1)]
  out <- lapply(seq_along(pk), function(j) {
    i <- pk[j]; lo <- max(if (j == 1) ok[1] else pk[j - 1], i - back); k <- lo - 1L + which.min(s[lo:i]); rise <- s[i] - s[k]
    if (rise < min_rise || i - k < 14 || s[i] < lod_log) return(NULL)
    data.frame(i_trough = k, i_peak = i, rise = rise)
  })
  do.call(rbind, out)
}

# Calibration statistics of one series for every candidate threshold
.ww_calib_series <- function(d, grid, window, rule, min_quantified, min_rise, min_days, fit_method,
                             half_life = NULL, ref_date = NULL, gap_days = 30L, restart_days = 30L) {
  # Local change (dashboard): optional recency weights, 0.5^(age / half_life); NULL = every wave and day weighs 1 (original behaviour).
  wt_of <- function(date) if (is.null(half_life)) rep(1, length(date)) else 0.5^(pmax(as.numeric(ref_date - date), 0) / 365.25 / half_life)
  has <- !is.na(d$y); if (sum(has) < 10 || sum(has & !d$nondetect) < 3) return(NULL)
  lim <- ifelse(d$nondetect & has, log10(d$lod), NA_real_)
  fit <- .ww_fit(d$y, lim = lim, method = fit_method)
  # Local change (dashboard): as in ww_alert(), the filter, the smoother, the waves and the rule restart after a gap without samples.
  segments <- .ww_segments(has, gap_days); lod_log <- log10(stats::median(d$lod[has], na.rm = TRUE))
  qok <- rep(FALSE, nrow(d)); early <- rep(TRUE, nrow(d)); found <- list()
  for (j in seq_along(segments)) {
    i <- segments[[j]]
    s <- .ww_smooth(.ww_filter(d$y[i], fit$sdB, fit$sdR, lim = lim[i], store = TRUE))$level
    x <- .ww_find_waves(s, lod_log, min_rise = min_rise)
    if (!is.null(x) && nrow(x)) { x$i_trough <- x$i_trough + i[1] - 1L; x$i_peak <- x$i_peak + i[1] - 1L; found[[length(found) + 1L]] <- x }
    qok[i] <- .ww_quantified_ok(d$y[i], lim[i], m = min_quantified)
    early[i] <- seq_along(i) < (if (j == 1L) min_days else restart_days)
  }
  w <- if (length(found)) do.call(rbind, found) else data.frame()
  wday <- wt_of(d$date); wwave <- if (nrow(w)) wt_of(d$date[w$i_peak]) else numeric(0)
  years <- sum(wday[has]) / 365.25                                    # effective years of data (= calendar years when unweighted)
  do.call(rbind, lapply(grid, function(th) {
    start <- integer(nrow(d))
    for (i in segments) {
      gp <- .ww_growth(d$y[i], fit, lim = lim[i], k = window, delta = .ww_delta(th))
      start[i] <- .ww_rule(replace(gp$P, early[i], NA), replace(gp$pg0, early[i], NA), qok[i], rule$p_star, rule$n_days, rule$n_end)$start
    }
    st <- which(start == 1L)
    det <- 0; lead_sum <- 0; inwin <- rep(FALSE, length(st))
    if (nrow(w)) for (j in seq_len(nrow(w))) {
      hit <- st >= w$i_trough[j] - 30 & st <= w$i_peak[j]; inwin <- inwin | hit
      if (any(hit)) { det <- det + wwave[j]; lead_sum <- lead_sum + wwave[j] * (w$i_peak[j] - min(st[hit])) }
    }
    data.frame(threshold = th, waves = sum(wwave), detected = det, episodes = length(st), outside = sum(wday[st[!inwin]]), years = years,
               lead_sum = lead_sum, n_real = nrow(w))                    # n_real: number of waves without recency weights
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
                         lod_targets = targets, lod_by = "plant", fit_method = "map", path = NULL, half_life = NULL,
                         groups = NULL, min_waves_target = 4L, default_threshold = 62, min_quantified_by = NULL,
                         min_real_waves_plant = 0L) {
  # Local change (dashboard): `min_real_waves_plant` = unweighted waves a plant also needs to get its own threshold.
  # Local change (dashboard): `min_quantified_by` = named vector (target -> min_quantified) overriding `min_quantified` for those targets.
  mq_of <- function(tg) if (!is.null(min_quantified_by) && tg %in% names(min_quantified_by)) as.integer(min_quantified_by[[tg]]) else min_quantified
  # Local changes (dashboard): `half_life` (recency weights, see .ww_calib_series) and `groups` (named list of target names): a target with fewer than
  # `min_waves_target` (effective) waves inherits the threshold chosen on the pooled waves of its group; its plants then inherit that value.
  group_of <- function(tg) { hit <- names(groups)[vapply(groups, function(x) tg %in% x, logical(1))]; if (length(hit)) hit[[1]] else NA_character_ }
  ru <- .ww_rule_of(rule)
  long <- ww_long(scan, unique(c(targets, lod_targets))); if (!is.null(sites)) long <- long[long$site_id %in% sites, ]
  lodded <- ww_lod(long, by = lod_by)
  combos <- unique(as.data.frame(lodded)[lodded$target %in% targets & !is.na(lodded$conc), c("site_id", "target")])
  ref_date <- max(as.Date(as.data.frame(lodded)$date), na.rm = TRUE)
  g <- do.call(rbind, lapply(seq_len(nrow(combos)), function(i) {
    x <- tryCatch(.ww_calib_series(ww_prepare(lodded, combos$site_id[i], combos$target[i]), grid, window, ru, mq_of(combos$target[i]), min_rise, min_days, fit_method,
                                   half_life = half_life, ref_date = ref_date),
                  error = function(e) NULL)
    if (is.null(x)) NULL else cbind(site_id = combos$site_id[i], target = combos$target[i], x)
  }))
  if (is.null(g)) stop("no series could be calibrated")
  summ <- function(tab, site, tg, source) {
    p <- .ww_pick(tab, min_detect); r <- tab[order(tab$threshold), ][p$i, ]
    data.frame(site_id = site, target = tg, threshold = r$threshold, source = source, waves = round(r$waves, 1),
               detected_pct = round(100 * r$detected / max(r$waves, 1e-9), 1), alerts_outside_per_year = round(r$outside / r$years, 2),
               mean_lead_days = round(r$lead_sum / max(r$detected, 1e-9), 1), criterion_met = p$met, calibrated_on = Sys.Date())
  }
  agg <- function(d) stats::aggregate(cbind(waves, detected, episodes, outside, years, lead_sum) ~ threshold, data = d, FUN = sum)
  # A level (plant, target, group) gets its own threshold only with enough effective waves and at least one detected wave.
  usable <- function(tab, row, min_waves) tab$waves[1] >= min_waves && isTRUE(row$detected_pct > 0)
  # Row inherited from a higher level: the lower level's own statistics at the inherited threshold (NA if it is not on the grid).
  inherit <- function(tab, site, tg, thr, source) {
    r <- tab[tab$threshold == thr, ]
    data.frame(site_id = site, target = tg, threshold = thr, source = source, waves = round(tab$waves[1], 1),
               detected_pct = if (nrow(r) && r$waves > 0) round(100 * r$detected / r$waves, 1) else NA_real_,
               alerts_outside_per_year = if (nrow(r)) round(r$outside / r$years, 2) else NA_real_,
               mean_lead_days = if (nrow(r) && r$detected > 0) round(r$lead_sum / r$detected, 1) else NA_real_,
               criterion_met = NA, calibrated_on = Sys.Date())
  }
  tgs <- unique(g$target)
  pooled <- lapply(stats::setNames(tgs, tgs), function(tg) agg(g[g$target == tg, ]))
  own <- lapply(tgs, function(tg) summ(pooled[[tg]], "*", tg, "target (pooled over plants)")); names(own) <- tgs
  own_ok <- vapply(tgs, function(tg) usable(pooled[[tg]], own[[tg]], min_waves_target), logical(1))
  # Last resort: the median threshold of the pathogens that met the detection criterion on their own, snapped to the grid.
  met <- tgs[own_ok & vapply(tgs, function(tg) isTRUE(own[[tg]]$criterion_met), logical(1))]
  fallback <- if (length(met)) grid[which.min(abs(grid - stats::median(vapply(met, function(tg) own[[tg]]$threshold, numeric(1)))))] else default_threshold
  base_of <- lapply(tgs, function(tg) {
    if (own_ok[[tg]]) return(own[[tg]])
    grp <- if (is.null(groups)) NA_character_ else group_of(tg)
    if (!is.na(grp)) {
      gpool <- agg(g[g$target %in% groups[[grp]], ]); gb <- summ(gpool, "*", tg, "")
      if (usable(gpool, gb, min_waves_target))
        return(inherit(pooled[[tg]], "*", tg, gb$threshold,
          sprintf("group %s (target has %.1f waves or none detected; group has %.1f)", grp, pooled[[tg]]$waves[1], gpool$waves[1])))
    }
    inherit(pooled[[tg]], "*", tg, fallback,
      sprintf("median of calibrated pathogens (target has %.1f waves or none detected; its group has too few)", pooled[[tg]]$waves[1]))
  }); names(base_of) <- tgs
  out <- list()
  for (tg in tgs) {
    base <- base_of[[tg]]; out[[length(out) + 1]] <- base
    gt <- g[g$target == tg, ]
    for (s in unique(gt$site_id)) {
      gs <- gt[gt$site_id == s, ]; plant <- summ(gs, s, tg, "plant")
      enough <- gs$n_real[1] >= min_real_waves_plant
      if (enough && usable(gs, plant, min_waves_plant)) {
        if (min_real_waves_plant > 0) plant$source <- sprintf("plant (%d real waves)", as.integer(gs$n_real[1]))
        out[[length(out) + 1]] <- plant
      } else {                                                          # inherits the target threshold; its own statistics at that threshold are reported
        src <- if (!enough) sprintf("target (plant has %d real waves < %d)", as.integer(gs$n_real[1]), as.integer(min_real_waves_plant)) else
          sprintf("target (plant has %.1f waves < %s or none detected)", gs$waves[1], format(min_waves_plant))
        if (grepl("^(group|median)", base$source)) src <- paste0(src, "; target threshold: ", sub(" [(].*", "", base$source))
        out[[length(out) + 1]] <- inherit(gs, s, tg, base$threshold, src)
      }
    }
  }
  thr <- do.call(rbind, out); rownames(thr) <- NULL
  if (!is.null(path)) utils::write.csv(thr, path, row.names = FALSE)
  list(thresholds = thr, grid = g)
}

#' Read a calibration table written by ww_calibrate(path = ...).
read_calibration <- function(path) utils::read.csv(path, stringsAsFactors = FALSE)
