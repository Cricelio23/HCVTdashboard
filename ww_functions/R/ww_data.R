# ww_data.R - From the WastewaterSCAN file to daily series per plant and target, with a real-time limit of detection (LOD).
#
# Data rules (as in the paper):
#   * a reported 0 is a sample analysed without detection: a left-censored observation (below the LOD), not a true zero nor a missing value;
#   * days without a sample are missing data;
#   * quantified values below the LOD are kept as they are;
#   * concentrations are not normalised or winsorised; log10 is applied inside the model.

WW_LOD_DEFAULT <- 1000   # copies/g: typical WastewaterSCAN value, used until enough positives are available
WW_LOD_MIN_N <- 5L       # positives needed before the empirical LOD replaces the default
WW_WELLS_SPLIT <- 8L     # samples with >= 8 PCR wells (about 10) and with fewer (about 6) have different LODs

#' Long format of the WastewaterSCAN file: one row per plant, date and target.
#' @param scan data.frame read from scan.csv (columns Site_Name, State_Abbr, Collection_Date, <target>_gc_g_dry_weight, <target>_num_wells)
#' @param targets target prefixes, e.g. c("Influenza_A", "RSV"); NULL = every target in the file except PMMoV
#' @return data.table(site_id, target, date, conc, wells)
ww_long <- function(scan, targets = NULL) {
  scan <- data.table::as.data.table(scan)
  all_t <- sub("_gc_g_dry_weight$", "", grep("_gc_g_dry_weight$", names(scan), value = TRUE))
  all_t <- setdiff(all_t, "PMMoV")
  if (is.null(targets)) targets <- all_t
  miss <- setdiff(targets, all_t); if (length(miss)) stop("targets not in the file: ", paste(miss, collapse = ", "))
  site <- paste(scan$Site_Name, scan$State_Abbr, sep = " | "); date <- as.Date(scan$Collection_Date)
  out <- data.table::rbindlist(lapply(targets, function(tg) {
    w <- paste0(tg, "_num_wells")
    data.table::data.table(site_id = site, target = tg, date = date, conc = suppressWarnings(as.numeric(scan[[paste0(tg, "_gc_g_dry_weight")]])),
                           wells = if (w %in% names(scan)) suppressWarnings(as.numeric(scan[[w]])) else NA_real_)
  }))
  out <- out[!is.na(date)]
  out <- out[order(site_id, target, date, is.na(conc))]
  unique(out, by = c("site_id", "target", "date"))                       # one row per day: the first with a result
}

#' Real-time LOD of every sample: the smallest quantified concentration among the EARLIER samples of the same plant analysed with the same number of
#' PCR wells (>= 8 or fewer), pooling all the targets of the plant (by = "plant", the default: the LOD is a property of the sample - dry mass, volume
#' analysed - so pooling the targets gives more positives and a more stable estimate). by = "target" reproduces the paper (one LOD per plant and target).
#' With fewer than WW_LOD_MIN_N earlier positives, WW_LOD_DEFAULT. Uses past data only.
#' @param long output of ww_long() (all the targets that should contribute to the pooled LOD)
#' @return the same rows with the columns wells_group and lod (copies/g)
ww_lod <- function(long, by = c("plant", "target")) {
  by <- match.arg(by); x <- data.table::copy(data.table::as.data.table(long))
  x[, wells_group := ifelse(is.na(wells), NA, wells >= WW_WELLS_SPLIT)]
  x[, wells_group := { g <- wells_group; i <- which(!is.na(g)); if (length(i)) g[i][pmax(1L, findInterval(seq_along(g), i))] else rep(TRUE, .N) }, by = .(site_id, target)]
  keys <- if (by == "plant") c("site_id", "wells_group") else c("site_id", "target", "wells_group")
  x[, lod := {
    pos <- !is.na(conc) & conc > 0; pd <- as.numeric(date[pos]); pc <- conc[pos]; o <- order(pd); pd <- pd[o]; pc <- cummin(pc[o])
    k <- findInterval(as.numeric(date) - 0.5, pd)                       # positives strictly before each date
    ifelse(k >= WW_LOD_MIN_N, pc[pmax(k, 1L)], WW_LOD_DEFAULT)
  }, by = keys]
  x[]
}

#' Daily series of one plant and one target, ready for ww_alert().
#' @param lodded output of ww_lod()
#' @param site,target plant (site_id as "Site_Name | State") and target
#' @param end last day of the grid (default: last sample of the series)
#' @return data.frame(date, conc, nondetect, lod, y) with y = log10(conc) (non-detects: log10(LOD/2), used only for the substitution option)
ww_prepare <- function(lodded, site, target, end = NULL) {
  lodded <- as.data.frame(lodded)                                         # data.frame: `site` and `target` are the arguments, not columns
  z <- lodded[lodded$site_id == site & lodded$target == target & !is.na(lodded$conc), ]
  if (!nrow(z)) return(NULL)
  last <- if (is.null(end)) max(z$date) else as.Date(end)
  grid <- data.frame(date = seq(min(z$date), last, by = "day"))
  d <- merge(grid, as.data.frame(z)[, c("date", "conc", "lod")], by = "date", all.x = TRUE)
  d$nondetect <- !is.na(d$conc) & d$conc <= 0
  d$y <- ifelse(is.na(d$conc), NA_real_, ifelse(d$nondetect, log10(d$lod / 2), log10(d$conc)))
  d
}
