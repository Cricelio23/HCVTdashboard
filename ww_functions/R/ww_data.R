# ww_data.R - From the WastewaterSCAN file to daily series per plant and target, with a real-time limit of detection (LOD).
#
# Data rules (as in the paper):
#   * a reported 0 is a sample analysed without detection: a left-censored observation (below the LOD), not a true zero nor a missing value;
#   * days without a sample are missing data;
#   * quantified values below the LOD are kept as they are;
#   * concentrations are not normalised or winsorised; log10 is applied inside the model.

WW_LOD_DEFAULT <- 1000   # copies/g: typical WastewaterSCAN value, used until enough positives are available
WW_LOD_MIN_N <- 5L       # positives needed before the empirical LOD replaces the default
WW_WELLS_REF <- 6L      # usual number of PCR wells: from this number up, LOD per exact number of wells; below it, scaled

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

#' Real-time LOD of every sample, from past data only, pooling all the targets of the plant (by = "plant", the default: the LOD is a property of the
#' sample - dry mass, volume analysed - so pooling the targets gives more positives and a more stable estimate) or per plant and target (by = "target").
#'   * WW_WELLS_REF (6) or more PCR wells: the smallest quantified concentration among the EARLIER samples with the same number of wells; with fewer
#'     than WW_LOD_MIN_N earlier positives, WW_LOD_DEFAULT.
#'   * fewer wells: too few positives to estimate it, so the LOD of the last earlier sample with WW_WELLS_REF or more wells is scaled by
#'     (its wells / wells of this sample), assuming the LOD is inversely proportional to the number of wells (an approximation). Without such an
#'     earlier sample, WW_LOD_DEFAULT for WW_WELLS_REF wells, scaled in the same way.
#' A missing number of wells takes that of the previous sample of the same plant and target (WW_WELLS_REF if there is none).
#' @param long output of ww_long() (all the targets that should contribute to the pooled LOD)
#' @return the same rows with the columns wells_used and lod (copies/g)
ww_lod <- function(long, by = c("plant", "target")) {
  by <- match.arg(by); x <- data.table::copy(data.table::as.data.table(long))
  x[, wells_used := { w <- ifelse(!is.na(wells) & wells > 0, wells, NA); i <- which(!is.na(w))
    if (length(i)) w[i][pmax(1L, findInterval(seq_along(w), i))] else rep(as.numeric(WW_WELLS_REF), .N) }, by = .(site_id, target)]
  unit <- if (by == "plant") "site_id" else c("site_id", "target")
  x[, lod := NA_real_]
  x[wells_used >= WW_WELLS_REF, lod := {
    pos <- !is.na(conc) & conc > 0; pd <- as.numeric(date[pos]); pc <- conc[pos]; o <- order(pd); pd <- pd[o]; pc <- cummin(pc[o])
    k <- findInterval(as.numeric(date) - 0.5, pd)                       # positives strictly before each date
    ifelse(k >= WW_LOD_MIN_N, pc[pmax(k, 1L)], WW_LOD_DEFAULT)
  }, by = c(unit, "wells_used")]
  x[, lod := {
    ref <- which(wells_used >= WW_WELLS_REF); ref <- ref[order(date[ref], wells_used[ref])]; few <- which(wells_used < WW_WELLS_REF)
    out <- lod
    if (length(few)) {
      k <- findInterval(as.numeric(date[few]) - 0.5, as.numeric(date[ref]))  # last sample with enough wells strictly before
      has <- k > 0L; base <- rep(WW_LOD_DEFAULT, length(few)); n_base <- rep(as.numeric(WW_WELLS_REF), length(few))
      base[has] <- lod[ref[k[has]]]; n_base[has] <- wells_used[ref[k[has]]]
      out[few] <- base * n_base / wells_used[few]
    }
    out
  }, by = unit]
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
