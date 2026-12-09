# ww_plot.R - Interactive figure of one plant and target for Shiny (plotly::renderPlotly / plotlyOutput).
#   Top: measured concentration (non-detects as triangles at the LOD) and smoothed level with its 95 % band; where the smoothed level is below the LOD
#        it is drawn as a dotted line at the LOD ("< LOD"), because with censoring its value there is biased downwards. Shaded: alert windows (retrospective).
#   Bottom: filtered probability of growth, with the rule threshold; the last point is coloured by the traffic light.

#' @param res output of ww_alert()
#' @param title optional title (e.g. the plant and target)
ww_plot <- function(res, title = NULL, labels = NULL) {
  if (!requireNamespace("plotly", quietly = TRUE)) stop("install the plotly package")
  # Local change (2026-12-02): `labels` lets the dashboard translate the texts; the defaults keep the original English.
  L <- utils::modifyList(list(band = "95% band", smoothed = "Smoothed level", below_lod = "Below LOD", measured = "Measured",
                              nondetect = "Non-detect (< LOD)", pgrowth = "P(rise >= %g%% in %d d)", conc = "copies/g dry weight",
                              p = "P(growth)", insufficient = "insufficient data", hover_smoothed = "smoothed", hover_below = "below the LOD",
                              hover_nondetect = "non-detect, LOD", window = "Alert window (retrospective)",
                              change = "change in %d d: %+.0f%% (80%% CI %+.0f to %+.0f)", change_na = "change in %d d: not estimated (below the LOD)", pup = "P(any rise)", status = NULL), if (is.null(labels)) list() else labels)
  d <- res$daily
  if (is.null(d)) return(plotly::layout(plotly::plotly_empty(type = "scatter", mode = "markers"), title = paste(title, "-", L$insufficient)))
  ep <- res$episodes; cur <- res$current; pstar <- res$settings$rule$p_star
  q <- d[!is.na(d$conc) & !d$nondetect, ]; nd <- d[!is.na(d$conc) & d$nondetect, ]
  d$lev <- ifelse(d$below_lod, NA, 10^d$level)
  d$lo <- pmax(10^d$level_lo, d$lod_current); d$hi <- pmax(10^d$level_hi, d$lod_current)   # band cut at the LOD (no NA: plotly ribbons do not break at gaps)
  d$under <- ifelse(d$below_lod, d$lod_current, NA)
  shapes <- lapply(seq_len(nrow(ep)), function(i) list(type = "rect", xref = "x", yref = "paper", x0 = ep$start[i], x1 = ep$end[i], y0 = 0, y1 = 1,
                                                       fillcolor = "rgba(215,48,31,0.12)", line = list(width = 0), layer = "below"))
  p1 <- plotly::plot_ly(d, x = ~date)
  # Local change (dashboard): one ribbon per segment, so the band is not drawn across a gap without samples.
  bands <- split(d[!is.na(d$segment), ], d$segment[!is.na(d$segment)])
  for (j in seq_along(bands)) p1 <- plotly::add_ribbons(p1, data = bands[[j]], ymin = ~lo, ymax = ~hi, name = L$band, legendgroup = "band",
    showlegend = j == 1L, fillcolor = "rgba(0,114,178,0.18)", line = list(width = 0), hoverinfo = "skip")
  p1 <- p1 |>
    plotly::add_lines(y = ~lev, name = L$smoothed, line = list(color = "#0072B2", width = 2),
                      hovertemplate = paste0("%{x|%d %b %Y}<br>", L$hover_smoothed, " %{y:.3s} ", L$conc, "<extra></extra>")) |>
    plotly::add_lines(y = ~under, name = L$below_lod, line = list(color = "#0072B2", width = 2, dash = "dot"),
                      hovertemplate = paste0("%{x|%d %b %Y}<br>", L$hover_below, " (%{y:.3s})<extra></extra>")) |>
    plotly::add_markers(data = q, y = ~conc, name = L$measured, marker = list(color = "#666666", size = 4),
                        hovertemplate = paste0("%{x|%d %b %Y}<br>%{y:.3s} ", L$conc, "<extra></extra>")) |>
    plotly::add_markers(data = nd, y = ~lod, name = L$nondetect, marker = list(color = "#999999", size = 5, symbol = "triangle-down-open"),
                        hovertemplate = paste0("%{x|%d %b %Y}<br>", L$hover_nondetect, " %{y:.3s}<extra></extra>")) |>
    plotly::layout(yaxis = list(type = "log", title = L$conc), shapes = shapes)
  status_label <- if (is.null(L$status)) cur$label else L$status
  w <- res$settings$window
  d$chg_txt <- ifelse(!is.na(d$change_pct), sprintf(L$change, w, d$change_pct, d$change_lo, d$change_hi),
                      ifelse(d$change_below_lod %in% TRUE, sprintf(L$change_na, w), ""))
  p2 <- plotly::plot_ly(d, x = ~date) |>
    plotly::add_lines(y = ~P_growth, text = ~chg_txt, name = sprintf(L$pgrowth, res$settings$threshold, w), line = list(color = "#333333", width = 1.2),
                      hovertemplate = paste0("%{x|%d %b %Y}<br>", L$p, " %{y:.2f}<br>%{text}<extra></extra>")) |>
    # Local change (dashboard): probability of a rise of any size, the one that ends an alert.
    plotly::add_lines(y = ~P_up, name = L$pup, line = list(color = "#8C8C8C", width = 1.2, dash = "dash"),
                      hovertemplate = paste0(L$pup, " %{y:.2f}<extra></extra>")) |>
    plotly::add_markers(data = utils::tail(d, 1), y = ~P_growth, name = status_label, marker = list(color = cur$colour, size = 11),
                        hovertemplate = paste0(status_label, "<br>%{x|%d %b %Y}<br>", L$p, " %{y:.2f}<extra></extra>")) |>
    plotly::layout(yaxis = list(range = c(0, 1.02), title = L$p),
                   shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = pstar, y1 = pstar, line = list(dash = "dot", color = "#808080"))))
  # Shapes do not appear in the legend. A marker placed outside the fixed y range (not drawn) gives the shaded alert windows a legend entry.
  if (nrow(ep)) p2 <- plotly::add_markers(p2, x = d$date[1], y = 5, name = L$window, hoverinfo = "skip",
                                          marker = list(symbol = "square", size = 12, color = "rgba(215,48,31,0.30)"))
  plotly::subplot(p1, p2, nrows = 2, shareX = TRUE, heights = c(0.62, 0.38), titleY = TRUE) |>
    plotly::layout(title = title, legend = list(orientation = "h", y = -0.12), hovermode = "x unified")
}
