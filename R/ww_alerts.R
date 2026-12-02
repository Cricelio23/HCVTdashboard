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

# Alerts for every plant and pathogen of the dashboard. Returns NULL when there is nothing to analyse.
compute_ww_alerts <- function(data, config, scan = ww_alert_scan(data, config),
    thresholds = ww_read_thresholds(config)) {
  targets <- ww_alert_active_targets(scan)
  if (!nrow(scan) || !length(targets)) return(NULL)
  result <- ww_env$ww_alert_all(scan, targets, calibration = thresholds)
  site_city <- unique(scan[c("City", "Site_Name")])
  site_city$site_id <- paste(site_city$Site_Name, config$ww_alerts$state, sep = " | ")
  summary <- result$summary
  summary$city <- site_city$City[match(summary$site_id, site_city$site_id)]
  summary$pathogen <- paste0(summary$target, "_norm_PMMoV")
  names(result$results) <- paste(summary$city, summary$pathogen, sep = "\r")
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
    pathogen = paste0(lodded$target, "_norm_PMMoV"), date = lodded$date, lod = lodded$lod,
    stringsAsFactors = FALSE)
}

ww_alert_key <- function(city, pathogen) paste(city, pathogen, sep = "\r")

# The analysis takes a few seconds per plant; reuse it while data, thresholds and code are unchanged.
ww_alerts_cache_path <- function(config) file.path(dirname(data_cache_path(config)), "ww-alerts.rds")

ww_alerts_signature <- function(scan, thresholds) {
  code <- unname(tools::md5sum(list.files(file.path("ww_functions", "R"), full.names = TRUE)))
  tmp <- tempfile("ww-signature-")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(serialize(list(scan, thresholds, code, 1L), connection = NULL, version = 2), tmp)
  unname(tools::md5sum(tmp))
}

load_or_compute_ww_alerts <- function(data, config) {
  scan <- ww_alert_scan(data, config)
  thresholds <- ww_read_thresholds(config)
  signature <- ww_alerts_signature(scan, thresholds)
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

# Calibration: run once (tools/calibrate_ww.R), never during an update.
ww_calibrate_dashboard <- function(data, config, path = ww_thresholds_path(config), years = 2,
    min_waves_plant = 2L) {
  scan <- ww_alert_scan(data, config)
  # Only the most recent `years` years choose the thresholds, so old waves weigh less.
  if (!is.null(years) && is.finite(years)) {
    last_date <- max(as.Date(scan$Collection_Date), na.rm = TRUE)
    scan <- scan[as.Date(scan$Collection_Date) >= last_date - round(365.25 * years), , drop = FALSE]
  }
  targets <- ww_alert_active_targets(scan)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  ww_env$ww_calibrate(scan, targets, min_waves_plant = min_waves_plant, path = path)
}
