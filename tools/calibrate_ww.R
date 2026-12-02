# Calibrate the growth-alert threshold of every pathogen and plant. Run it ONCE (for example
# before each season), from the project folder:
#   Rscript tools/calibrate_ww.R
# It reads the current data cache (it never downloads) and writes config/ww_thresholds.csv.
# Do not run it on every data update: recalibrating changes the past alerts too.
Sys.setenv(HCVT_DATA_MODE = "cache")
source("R/app_init.R")
app <- app_init()
if (!is.null(app$error)) stop("The data could not be loaded: ", app$error)
# Optional first argument: output file (default config/ww_thresholds.csv). Thresholds are chosen
# on the last 2 years; a plant needs at least 2 waves in that window to get its own threshold.
args <- commandArgs(trailingOnly = TRUE)
out_path <- if (length(args)) args[[1]] else ww_thresholds_path(app$cfg)
result <- ww_calibrate_dashboard(app$data, app$cfg, path = out_path, years = 2, min_waves_plant = 2L)
thresholds <- result$thresholds
thresholds$site_id <- sub(" \\|.*", "", thresholds$site_id)
print(thresholds[, c("site_id", "target", "threshold", "source", "waves", "detected_pct",
  "alerts_outside_per_year", "mean_lead_days", "criterion_met")], row.names = FALSE)
cat("\nWritten to", out_path, "\n")
