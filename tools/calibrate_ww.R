# Calibrate the growth-alert threshold of every pathogen and plant. Run it ONCE (for example
# before each season), from the project folder:
#   Rscript tools/calibrate_ww.R [output.csv] [half_life_years]
# It reads the current data cache (it never downloads) and writes config/ww_thresholds.csv
# (or the file given as first argument). Waves are weighted by recency (half-life in years,
# default 2; "none" = all equal), and the median over half-lives 1, 2 and 3 years is used when they
# disagree by more than 10 points. A past wave is a rise of at least 0.4 log10 (about 2.5 times).
# A plant gets its own threshold with at least 3 real (unweighted) waves; a pathogen needs 4 effective
# waves to avoid inheriting its group's. Candidate thresholds: 20 to 75 %.
# Do not run it on every data update: recalibrating changes the past alerts too.
Sys.setenv(HCVT_DATA_MODE = "cache")
source("R/app_init.R")
app <- app_init()
if (!is.null(app$error)) stop("The data could not be loaded: ", app$error)
args <- commandArgs(trailingOnly = TRUE)
out_path <- if (length(args) >= 1L) args[[1]] else ww_thresholds_path(app$cfg)
half_life <- if (length(args) >= 2L) { if (identical(args[[2]], "none")) NULL else as.numeric(args[[2]]) } else 2
result <- ww_calibrate_dashboard(app$data, app$cfg, path = out_path, half_life = half_life)
thresholds <- result$thresholds
thresholds$site_id <- sub(" \\|.*", "", thresholds$site_id)
print(thresholds[, c("site_id", "target", "threshold", "source", "waves", "detected_pct",
  "alerts_outside_per_year", "mean_lead_days", "criterion_met")], row.names = FALSE)
cat("\nWritten to", out_path, "\n")
