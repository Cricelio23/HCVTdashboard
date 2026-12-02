# Initialize packages, configuration, helpers, modules, and the shared data model.
app_init <- function() {
  target_env <- parent.frame()
  sources <- c(
    "R/00_packages.R",
    "R/01_config.R",
    "R/i18n.R",
    "R/app_utils.R",
    "R/utils_percentiles.R",
    "R/utils_wval.R",
    "R/02_read_data.R",
    "R/ww_alerts.R",
    "R/mod_county_update.R",
    "R/mod_city_update.R",
    "R/mod_summary.R",
    "R/mod_influenza.R",
    "R/mod_city_pathogen.R",
    "R/mod_home.R",
    "R/app_ui.R",
    "R/app_server.R"
  )
  for (path in sources) sys.source(path, envir = target_env)

  base_config <- target_env$app_config()
  # Make Sys.Date()/Sys.time() follow the configured zone (Davis, CA) even on a UTC server.
  Sys.setenv(TZ = base_config$data_refresh$timezone)
  data_list <- target_env$read_all_data(config = base_config)
  cfg <- target_env$get_config(params = data_list$params, config = base_config)
  # The daily check counts as done only if the startup data are current (or no download is allowed);
  # otherwise the first session retries after the cooldown instead of waiting until tomorrow.
  today <- as.Date(Sys.time(), tz = cfg$data_refresh$timezone)
  startup_current <- cfg$data_mode %in% c("cache", "snapshot") || identical(data_list$source, "live") ||
    (!is.null(data_list$updated_at) && identical(as.Date(data_list$updated_at, tz = cfg$data_refresh$timezone), today))
  shared_state <- shiny::reactiveValues(
    model = data_list$model,
    error = data_list$error,
    params = data_list$params,
    updated_at = data_list$updated_at,
    source = data_list$source,
    refresh_error = data_list$refresh_error,
    refreshing = FALSE,
    last_attempt = Sys.time(),
    last_daily_check = if (startup_current) today else NULL
  )
  auth_user <- Sys.getenv("HCVT_AUTH_USER")
  auth_password <- Sys.getenv("HCVT_AUTH_PASSWORD")
  if (xor(nzchar(auth_user), nzchar(auth_password))) {
    stop("Set both HCVT_AUTH_USER and HCVT_AUTH_PASSWORD, or neither.")
  }

  list(
    cfg = cfg,
    state = shared_state,
    data = data_list$data,
    params = data_list$params,
    updated_at = data_list$updated_at,
    refresh_error = data_list$refresh_error,
    i18n = data_list$i18n,
    model = data_list$model,
    source = data_list$source,
    error = data_list$error,
    auth_enabled = nzchar(auth_user) && nzchar(auth_password),
    auth_user = auth_user,
    auth_password = auth_password
  )
}
