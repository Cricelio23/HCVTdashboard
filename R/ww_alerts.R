# Growth alerts: adapter between the dashboard data and the functions in ww_functions/.
# The functions are loaded into their own environment (ww_env) so their internal names
# (.ww_*) never collide with anything else in the app. They are not modified here.
#
# Data rules (as in ww_functions): a 0 is a non-detect (censored below the LOD), not a zero
# and not a missing value; days without a sample are missing. Both are preserved in the
# `<pathogen>_raw` columns of the prepared dashboard data.
ww_env <- local({
  env <- new.env(parent = globalenv())
  files <- list.files(file.path("ww_functions", "R"), pattern = "[.]R$", full.names = TRUE)
  if (!length(files)) stop("ww_functions/R was not found; run the app from the project folder.")
  for (file in files) sys.source(file, envir = env)
  env
})

ww_alert_target <- function(pathogen) sub("_norm_PMMoV$", "", pathogen)

ww_alert_cities <- function(config) setdiff(config$reporting_cities, config$ww_alerts$exclude_cities)

ww_thresholds_path <- function(config) file.path(getwd(), config$ww_alerts$thresholds_file)

ww_read_thresholds <- function(config) {
  path <- ww_thresholds_path(config)
  if (file.exists(path)) ww_env$read_calibration(path) else NULL
}

# Dashboard data -> data.frame shaped like WastewaterSCAN's scan.csv (what ww_long() expects).
ww_alert_scan <- function(data, config) {
  x <- data[data$City %in% ww_alert_cities(config), , drop = FALSE]
  scan <- data.frame(City = x$City, Site_Name = x$Site_Name, State_Abbr = config$ww_alerts$state,
    Collection_Date = x$Collection_Date, stringsAsFactors = FALSE)
  for (pathogen in names(config$pathogens)) {
    target <- ww_alert_target(pathogen)
    raw <- paste0(pathogen, "_raw")
    wells <- paste0(pathogen, "_wells")
    scan[[paste0(target, "_gc_g_dry_weight")]] <- if (raw %in% names(x)) as.numeric(x[[raw]]) else NA_real_
    scan[[paste0(target, "_num_wells")]] <- if (wells %in% names(x)) as.numeric(x[[wells]]) else NA_real_
  }
  conc <- grep("_gc_g_dry_weight$", names(scan), value = TRUE)
  scan[rowSums(!is.na(scan[conc])) > 0L, , drop = FALSE]
}

ww_alert_active_targets <- function(scan) {
  conc <- grep("_gc_g_dry_weight$", names(scan), value = TRUE)
  has_data <- vapply(conc, function(column) any(is.finite(scan[[column]])), logical(1))
  sub("_gc_g_dry_weight$", "", conc[has_data])
}

# Limits what is shown: the fit and the filter use all the data, the figure keeps the last `history_years`.
ww_alert_trim <- function(result, from) {
  d <- result$daily
  if (!is.data.frame(d) || !any(d$date >= from)) return(result)
  result$daily <- d[d$date >= from, , drop = FALSE]
  ep <- result$episodes
  if (is.data.frame(ep) && nrow(ep)) {
    ep <- ep[ep$end >= from, , drop = FALSE]
    ep$start <- pmax(ep$start, from)
    result$episodes <- ep
  }
  result
}

# Same analysis as ww_functions' ww_alert_all(), but only for the series in `keep` (data.frame with city and pathogen; NULL = all).
# The LOD is still pooled over every target of the plant, so the results of the series that are analysed do not change.
# Series with too few detections (see compute_ww_status()) are not fitted: they only show detection.
ww_alert_selected <- function(scan, targets, config, thresholds, keep = NULL) {
  site_city <- unique(scan[c("City", "Site_Name")])
  site_city$site_id <- paste(site_city$Site_Name, config$ww_alerts$state, sep = " | ")
  lodded <- ww_env$ww_lod(ww_env$ww_long(scan, targets), by = "plant")
  ref_date <- max(lodded$date[!is.na(lodded$conc)])
  combos <- unique(as.data.frame(lodded)[!is.na(lodded$conc), c("site_id", "target")])
  if (!is.null(keep)) {
    city <- site_city$City[match(combos$site_id, site_city$site_id)]
    combos <- combos[paste(city, combos$target, sep = "\r") %in%
      paste(keep$city, sub("_norm_PMMoV$", "", keep$pathogen), sep = "\r"), , drop = FALSE]
  }
  if (!nrow(combos)) return(NULL)
  by_target <- config$ww_alerts$min_quantified_by_target
  res <- list(); rows <- list()
  for (i in seq_len(nrow(combos))) {
    s <- combos$site_id[i]; tg <- combos$target[i]; key <- paste(s, tg, sep = " || ")
    th <- ww_env$ww_threshold_for(thresholds, s, tg)
    mq <- if (!is.null(by_target) && tg %in% names(by_target)) as.integer(by_target[[tg]]) else config$ww_alerts$min_quantified
    out <- tryCatch(ww_env$ww_alert(ww_env$ww_prepare(lodded, s, tg), threshold = th, ref_date = ref_date, target = tg, min_quantified = mq),
      error = function(e) list(current = data.frame(date = as.Date(NA), status = "insufficient", label = "Insufficient data",
        colour = "#969696", P_growth = NA_real_, days_P_above = NA_integer_, days_in_alert = NA_integer_, level = NA_real_,
        below_lod = NA, change_pct = NA_real_, change_lo = NA_real_, change_hi = NA_real_, change_below_lod = NA,
        doubling_time = NA_real_, threshold = th, validated = NA),
        diagnostics = data.frame(ok = FALSE, note = conditionMessage(e))))
    res[[key]] <- out
    rows[[key]] <- cbind(site_id = s, target = tg, out$current, note = out$diagnostics$note)
  }
  list(summary = do.call(rbind, unname(rows)), results = res, ref_date = ref_date)
}

# Alerts for every plant and pathogen of the dashboard. Returns NULL when there is nothing to analyse.
compute_ww_alerts <- function(data, config, scan = ww_alert_scan(data, config),
    thresholds = ww_read_thresholds(config)) {
  targets <- ww_alert_active_targets(scan)
  if (!nrow(scan) || !length(targets)) return(NULL)
  # Only the series with enough detections are fitted (the dashboard shows detection only for the rest).
  status <- tryCatch(compute_ww_status(compute_ww_lod(data, config, scan), config), error = function(e) NULL)
  keep <- if (is.data.frame(status)) status[status$eligible, c("city", "pathogen"), drop = FALSE] else NULL
  result <- ww_alert_selected(scan, targets, config, thresholds, keep)
  if (is.null(result)) return(NULL)
  site_city <- unique(scan[c("City", "Site_Name")])
  site_city$site_id <- paste(site_city$Site_Name, config$ww_alerts$state, sep = " | ")
  summary <- result$summary
  summary$city <- site_city$City[match(summary$site_id, site_city$site_id)]
  summary$pathogen <- paste0(summary$target, "_norm_PMMoV")
  names(result$results) <- paste(summary$city, summary$pathogen, sep = "\r")
  years <- config$ww_alerts$history_years
  if (!is.null(years) && is.finite(years)) {
    from <- max(scan$Collection_Date, na.rm = TRUE) - round(365.25 * years)
    result$results <- lapply(result$results, ww_alert_trim, from = from)
  }
  result$summary <- summary
  result$thresholds <- thresholds
  result$calibrated <- !is.null(thresholds)
  result$computed_at <- Sys.time()
  result
}

# Real-time LOD of every sample (same pooled LOD that the alerts use). Cheap: a fraction of a second.
compute_ww_lod <- function(data, config, scan = ww_alert_scan(data, config)) {
  targets <- ww_alert_active_targets(scan)
  if (!nrow(scan) || !length(targets)) return(NULL)
  lodded <- as.data.frame(ww_env$ww_lod(ww_env$ww_long(scan, targets), by = "plant"))
  lodded <- lodded[!is.na(lodded$conc), , drop = FALSE]
  site_city <- unique(scan[c("City", "Site_Name")])
  site_city$site_id <- paste(site_city$Site_Name, config$ww_alerts$state, sep = " | ")
  data.frame(city = site_city$City[match(lodded$site_id, site_city$site_id)],
    pathogen = paste0(lodded$target, "_norm_PMMoV"), date = lodded$date, conc = lodded$conc, lod = lodded$lod,
    stringsAsFactors = FALSE)
}

# Which series get the growth-alert analysis. A series needs at least `enter` samples with a detection in the last `window_days`
# days (30 in 18 months) to start with it, and keeps it until it falls below `exit` (25), so it does not switch on and off between
# data updates. The state is replayed from the first sample, so it only depends on the data. The other series show detection only.
# `samples`: output of compute_ww_lod() (a conc of 0 is a non-detect). Recent counts are relative to the last sample of all the series.
compute_ww_status <- function(samples, config) {
  if (!is.data.frame(samples) || !nrow(samples)) return(NULL)
  rule <- config$ww_alerts$eligibility
  last_date <- max(samples$date, na.rm = TRUE)
  rows <- lapply(split(samples, paste(samples$city, samples$pathogen, sep = "\r")), function(z) {
    detected <- sort(as.numeric(z$date[z$conc > 0]))
    at <- sort(unique(c(as.numeric(z$date), as.numeric(last_date))))
    n <- findInterval(at, detected) - findInterval(at - rule$window_days, detected)   # detections in (t - window, t]
    on <- FALSE
    for (v in n) on <- if (on) v >= rule$exit else v >= rule$enter
    recent <- function(days) z$date > last_date - days
    data.frame(city = z$city[1], pathogen = z$pathogen[1], eligible = on, quantified_window = utils::tail(n, 1L),
      samples_window = sum(recent(rule$window_days)),
      last_detection = if (length(detected)) as.Date(max(detected), origin = "1970-01-01") else as.Date(NA),
      q14 = sum(recent(14L) & z$conc > 0), s14 = sum(recent(14L)), q30 = sum(recent(30L) & z$conc > 0), s30 = sum(recent(30L)),
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

ww_alert_key <- function(city, pathogen) paste(city, pathogen, sep = "\r")

# The analysis takes a few seconds per plant; reuse it while data, thresholds and code are unchanged.
ww_alerts_cache_path <- function(config) file.path(dirname(data_cache_path(config)), "ww-alerts.rds")

ww_alerts_signature <- function(scan, thresholds, settings = NULL) {
  code <- unname(tools::md5sum(list.files(file.path("ww_functions", "R"), full.names = TRUE)))
  tmp <- tempfile("ww-signature-")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(serialize(list(scan, thresholds, code, settings, 2L), connection = NULL, version = 2), tmp)
  unname(tools::md5sum(tmp))
}

load_or_compute_ww_alerts <- function(data, config) {
  scan <- ww_alert_scan(data, config)
  thresholds <- ww_read_thresholds(config)
  signature <- ww_alerts_signature(scan, thresholds,
    settings = list(config$ww_alerts$min_quantified, config$ww_alerts$min_quantified_by_target,
      config$ww_alerts$history_years, config$ww_alerts$eligibility))
  path <- ww_alerts_cache_path(config)
  old <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
  if (is.list(old) && identical(old$signature, signature) && !is.null(old$alerts)) return(old$alerts)
  alerts <- compute_ww_alerts(data, config, scan = scan, thresholds = thresholds)
  tryCatch({
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tmp <- tempfile("ww-alerts-", tmpdir = dirname(path), fileext = ".rds")
    saveRDS(list(signature = signature, alerts = alerts), tmp, compress = FALSE)
    if (!file.rename(tmp, path)) unlink(tmp)
  }, error = function(e) message("Could not save the growth-alert cache: ", conditionMessage(e)))
  alerts
}

# Pathogen groups used to give a threshold to pathogens with too few waves of their own (similar epidemiology).
ww_pathogen_groups <- function() list(
  influenza = c("Influenza_A", "Influenza_B", "InfA_H1", "InfA_H3", "InfA_H5"),
  respiratory = c("RSV", "HMPV_4", "SC2_N"),
  enteric = c("Noro_G2", "Rotavirus", "HAdV_F", "HAV", "EV.D68"),
  sporadic = c("MeV", "MPXV_G2R", "NDM", "C_auris", "Parvo_B19"))

# Calibration: run once (tools/calibrate_ww.R), never during an update.
# Rules: (1) a past wave is a rise of at least `min_rise` log10 (0.4: about 2.5 times the previous trough); candidate thresholds
# are `grid`; waves are weighted by recency (half-life `half_life` years); (2) a plant gets its own threshold with at least
# `min_real_waves_plant` waves (unweighted), `min_waves_plant` effective (weighted) waves and one detected; otherwise it uses
# its pathogen's, and a pathogen with fewer than `min_waves_target` effective waves inherits its group's; (3) if the
# threshold changes by more than `stability_range` points across the recency half-lives (`half_life` and
# `stability_half_lives`), the median of those calibrations is used.
ww_calibrate_dashboard <- function(data, config, path = ww_thresholds_path(config), years = NULL,
    min_waves_plant = 1L, min_waves_target = 4L, half_life = 2, stability_half_lives = c(1, 3),
    stability_range = 10, grid = seq(20, 75, by = 5), groups = ww_pathogen_groups(),
    min_real_waves_plant = 3L, min_rise = 0.4) {
  scan <- ww_alert_scan(data, config)   # whole history (recency-weighted)
  # `years` optionally drops everything older than that many years (hard window).
  if (!is.null(years) && is.finite(years)) {
    last_date <- max(as.Date(scan$Collection_Date), na.rm = TRUE)
    scan <- scan[as.Date(scan$Collection_Date) >= last_date - round(365.25 * years), , drop = FALSE]
  }
  targets <- ww_alert_active_targets(scan)
  run <- function(h) ww_env$ww_calibrate(scan, targets, grid = grid, min_waves_plant = min_waves_plant,
    min_waves_target = min_waves_target, groups = groups, half_life = h,
    default_threshold = config$ww_alerts$default_threshold, min_quantified = config$ww_alerts$min_quantified,
    min_quantified_by = config$ww_alerts$min_quantified_by_target, min_rise = min_rise,
    min_real_waves_plant = min_real_waves_plant)
  main <- run(half_life)
  thr <- main$thresholds
  if (length(stability_half_lives)) {
    key <- function(x) paste(x$site_id, x$target)
    others <- lapply(stability_half_lives, function(h) run(h)$thresholds)
    mat <- do.call(cbind, c(list(thr$threshold), lapply(others, function(o) o$threshold[match(key(thr), key(o))])))
    range_by_row <- apply(mat, 1, function(v) if (all(is.na(v))) NA_real_ else diff(range(v, na.rm = TRUE)))
    unstable <- which(!is.na(range_by_row) & range_by_row > stability_range)
    labels <- paste(c(half_life, stability_half_lives), collapse = "/")
    for (i in unstable) {
      thr$source[i] <- sprintf("%s [median of recency %s years: %s]", thr$source[i], labels, paste(mat[i, ], collapse = "/"))
      thr$threshold[i] <- stats::median(mat[i, ], na.rm = TRUE)
    }
  }
  if (!is.null(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(thr, path, row.names = FALSE)
  }
  list(thresholds = thr, grid = main$grid)
}
