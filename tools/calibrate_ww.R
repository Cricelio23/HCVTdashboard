# Calibrate the growth-alert threshold of every pathogen and plant. Run it ONCE (for example
# before each season), from the project folder:
#   Rscript tools/calibrate_ww.R
# It reads the current data cache (it never downloads) and writes config/ww_thresholds.csv.
# Do not run it on every data update: recalibrating changes the past alerts too.
Sys.setenv(HCVT_DATA_MODE = "cache")
source("R/app_init.R")
app <- app_init()
if (!is.null(app$error)) stop("The data could not be loaded: ", app$error)
result <- ww_calibrate_dashboard(app$data, app$cfg)
thresholds <- result$thresholds
thresholds$site_id <- sub(" \\|.*", "", thresholds$site_id)
print(thresholds[, c("site_id", "target", "threshold", "source", "waves", "detected_pct",
  "alerts_outside_per_year", "mean_lead_days", "criterion_met")], row.names = FALSE)
cat("\nWritten to", ww_thresholds_path(app$cfg), "\n")
