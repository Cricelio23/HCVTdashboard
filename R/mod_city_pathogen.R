city_pathogen_group <- function(group, config) {
  switch(group,
    seasonal = config$seasonal,
    nonseasonal = setdiff(names(config$pathogens), config$seasonal),
    respiratory = config$respiratory,
    gastrointestinal = config$gastrointestinal,
    names(config$pathogens))
}

city_pathogen_card_colors <- function(metric, key = NA_character_, value = NA_real_) {
  missing <- c(background = "#eef1f3", text = "#17324a", border = "#CDC9C9")
  if (is.na(key)) return(missing)
  if (metric == "trend") {
    borders <- c(very_likely_upward = "#b2182b", likely_upward = "#ef8a62",
      upward = "#fddbc7", no_trend = "#d9d9d9", downward = "#d1e5f0",
      likely_downward = "#67a9cf", very_likely_downward = "#2166ac", sporadic = "#8aa8e8")
    backgrounds <- c(very_likely_upward = "#f3d4d7", likely_upward = "#f9ded4",
      upward = "#fdf0e9", no_trend = "#FFFAFA", downward = "#edf4f8",
      likely_downward = "#dceaf3", very_likely_downward = "#d4e0ee", sporadic = "#f0f4ff")
    text <- if (key %in% c("very_likely_upward", "likely_upward", "upward")) "#8c1d27" else
      if (key %in% c("very_likely_downward", "likely_downward", "downward")) "#174f83" else
        if (key == "sporadic") "#2458c6" else "#17324a"
    if (!key %in% names(backgrounds)) return(missing)
    return(c(background = unname(backgrounds[[key]]), text = text,
      border = unname(borders[[key]])))
  }
  if (metric == "pc") {
    if (key == "numeric" && is.finite(value)) {
      if (value > 0) return(c(background = "#fdebea", text = "#8f1c14", border = "#b42318"))
      if (value < 0) return(c(background = "#edf7ef", text = "#125c35", border = "#167342"))
      return(c(background = "#FFFAFA", text = "#17324a", border = "#d9d9d9"))
    }
    if (key %in% c("nd", "sporadic", "low_baseline")) {
      return(c(background = "#f0f4ff", text = "#2458c6", border = "#8aa8e8"))
    }
    return(missing)
  }
  backgrounds <- c(low = "#edf7ef", medium = "#fff8dc", high = "#fdebea")
  borders <- c(low = "green", medium = "gold", high = "#b2182b")
  text <- c(low = "#125c35", medium = "#6f5700", high = "#8f1c14")
  if (!key %in% names(backgrounds)) return(missing)
  c(background = unname(backgrounds[[key]]), text = unname(text[[key]]), border = unname(borders[[key]]))
}

city_pathogen_card <- function(label, value, class, colors) {
  style <- paste0("background:", colors[["background"]], ";border-left-color:",
    colors[["border"]], ";color:", colors[["text"]], ";")
  shiny::div(class = paste("metric-card", class), style = style,
    shiny::div(class = "metric-card-label", style = paste0("color:", colors[["text"]], ";"), label),
    shiny::div(class = "metric-card-value", style = paste0("color:", colors[["text"]], ";"), value))
}

# lod_by_date: optional data.frame(date, lod) with the real-time LOD of each sample (from the growth alerts).
# Without it, non-detects are drawn at the smallest positive value of the series.
city_pathogen_plot <- function(data, city, pathogen, start_date, end_date, config, lang, lod_by_date = NULL) {
  series <- metric_series(data, city, pathogen, end_date)
  cuts <- level_cutoffs(series, pathogen, end_date, config)
  visible <- series[series$date >= start_date & series$date <= end_date, , drop = FALSE]
  observed <- visible[is.finite(visible$raw), , drop = FALSE]
  if (!nrow(observed)) return(NULL)
  positive <- observed$raw[observed$raw > 0]
  series_positive <- series$raw[is.finite(series$raw) & series$raw > 0]
  lod <- if (length(series_positive)) min(series_positive) else 1
  quantified <- positive[positive > lod]
  raw_quantile <- if (length(quantified)) as.numeric(stats::quantile(quantified, config$city_pathogen$raw_cap_prob,
    na.rm = TRUE, names = FALSE, type = config$preprocessing$quantile_type)) else lod
  # The axis follows the data. The medium cutoff is always shown; the high cutoff only when the data come
  # within half of it, so a far-away cutoff does not flatten the series against the bottom of the figure.
  data_max <- c(raw_quantile, visible$smooth[visible$smooth > 0])
  data_max <- if (any(is.finite(data_max))) max(data_max[is.finite(data_max)]) else NA_real_
  y_limit <- max(c(data_max, cuts[1])[is.finite(c(data_max, cuts[1]))], na.rm = TRUE)
  if (is.finite(cuts[2]) && y_limit >= .5 * cuts[2]) y_limit <- max(y_limit, cuts[2])
  if (!is.finite(y_limit) || y_limit <= 0) y_limit <- max(lod * 10, 1)

  observed$truncated <- observed$raw > y_limit
  # A reported 0 is a non-detect, drawn at the LOD of that sample; quantified values stay where they are.
  observed$nondetect <- observed$raw <= 0
  nondetect_lod <- rep(lod, nrow(observed))
  if (is.data.frame(lod_by_date) && nrow(lod_by_date)) {
    matched <- match(observed$date, lod_by_date$date)
    known <- !is.na(matched) & is.finite(lod_by_date$lod[matched])
    nondetect_lod[known] <- lod_by_date$lod[matched][known]
  }
  observed$plot_raw <- ifelse(observed$nondetect, pmin(nondetect_lod, y_limit), pmin(observed$raw, y_limit))
  observed$plot_y <- observed$plot_raw
  regular <- observed[!observed$truncated & !observed$nondetect, , drop = FALSE]
  nondetect <- observed[observed$nondetect, , drop = FALSE]
  truncated <- observed[observed$truncated, , drop = FALSE]

  bands <- NULL
  if (all(is.finite(cuts)) && cuts[1] <= cuts[2]) {
    bands <- data.frame(ymin = c(0, cuts[1], cuts[2]),
      ymax = pmin(c(cuts[1], cuts[2], y_limit), y_limit), level = c("low", "medium", "high"))
    bands <- bands[bands$ymax > bands$ymin, , drop = FALSE]
  }
  labels <- c(raw = tr("raw_observations", lang), nondetect = tr("nondetect_at_lod", lang),
    moving = tr("moving_geometric_mean", lang), truncated = tr("above_plotting_limit", lang))
  units <- if (identical(city, "Modesto")) "copies/L" else "gc/g dry weight"
  plot <- ggplot2::ggplot()
  if (!is.null(bands) && nrow(bands)) {
    plot <- plot + ggplot2::geom_rect(data = bands,
      ggplot2::aes(xmin = start_date, xmax = end_date, ymin = ymin, ymax = ymax, fill = level),
      inherit.aes = FALSE, alpha = .28) +
      ggplot2::geom_hline(yintercept = cuts[cuts <= y_limit], color = "#6f7f89", linetype = "dashed", linewidth = .45)
  }
  if (nrow(regular)) {
    plot <- plot + ggplot2::geom_point(data = regular,
      ggplot2::aes(x = date, y = plot_y, color = labels[["raw"]]), size = 1.9)
  }
  if (nrow(nondetect)) {
    plot <- plot + ggplot2::geom_point(data = nondetect,
      ggplot2::aes(x = date, y = plot_y, color = labels[["nondetect"]]),
      shape = 1, size = 2.2, stroke = .9)
  }
  if (nrow(truncated)) {
    plot <- plot + ggplot2::geom_point(data = truncated,
      ggplot2::aes(x = date, y = plot_y, color = labels[["truncated"]],
        shape = labels[["truncated"]]), size = 3)
  }
  moving <- visible
  moving$segment <- cumsum(!is.finite(moving$smooth))
  # Keep zeros: an all-zero window has a moving mean of 0 and the line must drop to it.
  moving <- moving[is.finite(moving$smooth) & moving$smooth >= 0, , drop = FALSE]
  if (nrow(moving)) {
    plot <- plot + ggplot2::geom_line(data = moving,
      ggplot2::aes(x = date, y = smooth, color = labels[["moving"]], group = segment), linewidth = .8)
  }
  if (nrow(truncated)) {
    plot <- plot + ggplot2::scale_shape_manual(
      values = stats::setNames(17, labels[["truncated"]]), name = NULL)
  }
  plot +
    ggplot2::scale_fill_manual(values = c(low = "#b9e5a8", medium = "#f9df86", high = "#f7aaa4"),
      labels = metric_label(c("low", "medium", "high"), lang), name = tr("viral_activity_level", lang)) +
    ggplot2::scale_color_manual(values = stats::setNames(c("#172b3a", "#426b8a",
      "#087eae", "#9c2f2f"), unname(labels)), name = NULL) +
    ggplot2::scale_x_date(limits = c(start_date, end_date), expand = ggplot2::expansion(mult = c(.005, .01))) +
    ggplot2::scale_y_continuous(limits = c(0, y_limit), labels = scales::label_number(scale_cut = scales::cut_short_scale()),
      expand = ggplot2::expansion(mult = c(0, .05), add = c(0, 0))) +
    ggplot2::labs(x = tr("sample_date", lang),
      y = paste0(tr("wastewater_concentration", lang), " (", units, ")")) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
}

# ---- Growth alert (ww_functions/) ----
city_pathogen_alert_labels <- function(lang, status = NULL) {
  keys <- c("band", "smoothed", "below_lod", "measured", "nondetect", "pgrowth", "conc", "p",
    "insufficient", "hover_smoothed", "hover_below", "hover_nondetect", "window", "change", "change_na", "pup", "above")
  labels <- as.list(stats::setNames(tr(paste0("alert_plot_", keys), lang), keys))
  if (!is.null(status)) labels$status <- tr(paste0("alert_status_", status), lang)
  labels
}

city_pathogen_alert_card <- function(entry, city, lang, config, calibrated = TRUE, unavailable = FALSE,
    computing = FALSE) {
  box <- function(text, colors = c(background = "#eef1f3", text = "#17324a", border = "#CDC9C9"), detail = NULL) {
    shiny::div(class = "metric-card ww-alert-card", style = paste0("background:", colors[["background"]],
        ";border-left-color:", colors[["border"]], ";color:", colors[["text"]], ";"),
      shiny::div(class = "metric-card-label", style = paste0("color:", colors[["text"]], ";"), tr("alert_title", lang)),
      shiny::div(class = "metric-card-value", style = paste0("color:", colors[["text"]], ";"), text), detail)
  }
  if (isTRUE(unavailable)) {
    return(box(if (isTRUE(computing)) "…" else "NA", detail = shiny::div(class = "metric-card-detail",
      tr(if (isTRUE(computing)) "alert_computing" else "alert_unavailable", lang))))
  }
  if (city %in% config$ww_alerts$exclude_cities) return(box("NA", detail = shiny::div(class = "metric-card-detail", tr("alert_excluded", lang))))
  current <- if (is.list(entry)) entry$current else NULL
  if (!is.data.frame(current) || !nrow(current)) {
    return(box("NA", detail = shiny::div(class = "metric-card-detail", tr("alert_no_series", lang))))
  }
  status <- as.character(current$status[1])
  colour <- as.character(current$colour[1])
  colors <- c(background = grDevices::adjustcolor(colour, alpha.f = .14), text = "#17324a", border = colour)
  lines <- if (identical(status, "insufficient")) {
    list(tr("alert_insufficient_detail", lang))
  } else {
    pct <- function(x) paste0(ifelse(x > 0, "+", ""), format(round(x), big.mark = ",", trim = TRUE), "%")
    # Three groups: probabilities (the definition of growth sits under the probability that uses it), the change estimated
    # by the model, and the count of the alert. `indent` marks a line that explains the one above it.
    indent <- function(x) shiny::div(style = "padding-left: 1.1em; opacity: .85;", x)
    group <- function(...) shiny::div(style = "margin-top: .5em;", ...)
    c(list(shiny::div(sprintf(tr("alert_p_growth", lang), sprintf("%.0f%%", 100 * current$P_growth[1]))),
        # A rise of x% in 14 days is the same as doubling every 14 * log(2) / log(1 + x / 100) days.
        indent(sprintf(tr("alert_threshold", lang), format(current$threshold[1]),
          format(round(14 * log(2) / log(1 + current$threshold[1] / 100))))),
        shiny::div(sprintf(tr("alert_p_any", lang), sprintf("%.0f%%", 100 * utils::tail(entry$daily$P_up, 1))))),
      if (all(is.finite(unlist(current[c("change_pct", "change_lo", "change_hi")]))))
        list(group(sprintf(tr("alert_change", lang), pct(current$change_pct[1])),
          indent(sprintf(tr("alert_change_interval", lang), pct(current$change_lo[1]), pct(current$change_hi[1])))))
      else if (isTRUE(current$change_below_lod[1])) {
        list(group(tr(if (isTRUE(current$below_lod[1])) "alert_change_low_now" else "alert_change_low_before", lang)))
      },
      if (status == "alert") list(group(sprintf(tr("alert_days_in_alert", lang), as.integer(current$days_in_alert[1])),
        # The alert ends after n_end days in a row on which a rise of any size is no longer more likely than not.
        shiny::div(sprintf(tr("alert_days_ending", lang), sum(cumprod(rev(entry$daily$P_up) <= 0.5 & !is.na(rev(entry$daily$P_up)))),
          as.integer(entry$settings$rule$n_end)))))
      else list(group(sprintf(tr("alert_days_counted", lang), as.integer(current$days_P_above[1]),
        as.integer(entry$settings$rule$n_days)))))
  }
  if (!isTRUE(calibrated)) lines <- c(lines, list(tr("alert_uncalibrated", lang)))
  box(tr(paste0("alert_status_", status), lang), colors,
    shiny::div(class = "metric-card-detail", lapply(lines, shiny::div)))
}

# Series without enough detections for the growth-alert analysis: when it was last detected and how many recent samples were.
city_pathogen_detection_card <- function(row, lang, config) {
  colors <- c(background = "#eef1f3", text = "#17324a", border = "#9AA5B1")
  count <- function(key, detected, samples) shiny::div(sprintf(tr("detection_count", lang), tr(key, lang),
    as.integer(detected), as.integer(samples)))
  last <- if (!is.na(row$last_detection)) sprintf(tr("detection_last", lang), format(row$last_detection, "%m/%d/%Y")) else
    tr("detection_none", lang)
  shiny::div(class = "metric-card ww-alert-card", style = paste0("background:", colors[["background"]],
      ";border-left-color:", colors[["border"]], ";color:", colors[["text"]], ";"),
    shiny::div(class = "metric-card-label", style = paste0("color:", colors[["text"]], ";"), tr("detection_title", lang)),
    shiny::div(class = "metric-card-value", style = paste0("color:", colors[["text"]], ";"), tr("detection_value", lang)),
    shiny::div(class = "metric-card-detail",
      shiny::div(last), count("detection_14", row$q14, row$s14), count("detection_30", row$q30, row$s30),
      count("detection_window", row$quantified_window, row$samples_window),
      shiny::div(style = "margin-top: .5em;", sprintf(tr("detection_needed", lang), as.integer(config$ww_alerts$eligibility$enter),
        as.integer(row$quantified_window)))))
}

# Only the samples (detected values; non-detects at their LOD), without smoothing or probabilities.
city_pathogen_detection_plot <- function(samples, title, lang, start_date, end_date) {
  shiny::validate(shiny::need(is.data.frame(samples) && nrow(samples), tr("alert_no_series", lang)))
  detected <- samples[samples$conc > 0, , drop = FALSE]
  nondetect <- samples[samples$conc <= 0, , drop = FALSE]
  conc <- tr("alert_plot_conc", lang)
  v <- c(detected$conc, nondetect$lod); v <- v[is.finite(v) & v > 0]
  k <- if (length(v)) floor(log10(min(v))):ceiling(log10(max(v))) else 0:1
  ticks <- sort(c(10^k, 3 * 10^k))
  plot <- plotly::plot_ly() |>
    plotly::add_markers(data = detected, x = ~date, y = ~conc, name = tr("alert_plot_measured", lang),
      marker = list(color = "#444444", size = 7),
      hovertemplate = paste0("%{x|%d %b %Y}<br>%{y:.3s} ", conc, "<extra></extra>")) |>
    plotly::add_markers(data = nondetect, x = ~date, y = ~lod, name = tr("alert_plot_nondetect", lang),
      marker = list(color = "#999999", size = 5, symbol = "triangle-down-open"),
      hovertemplate = paste0("%{x|%d %b %Y}<br>", tr("alert_plot_hover_nondetect", lang), " %{y:.3s}<extra></extra>"))
  plotly::layout(plot, title = title, autosize = TRUE, hovermode = "x unified",
    legend = list(orientation = "h", y = -0.15),
    xaxis = list(range = c(format(start_date), format(end_date))),
    yaxis = list(type = "log", title = conc, tickmode = "array", tickvals = ticks, ticktext = ww_env$.ww_tick_label(ticks)))
}

city_pathogen_clean_legend <- function(widget, lang) {
  replacements <- c(
    "level: low" = metric_label("low", lang),
    "level: medium" = metric_label("medium", lang),
    "level: high" = metric_label("high", lang),
    "(low," = metric_label("low", lang),
    "(medium," = metric_label("medium", lang),
    "(high," = metric_label("high", lang),
    stats::setNames(tr("raw_observations", lang), tr("raw_observations", lang)),
    stats::setNames(tr("above_plotting_limit", lang), tr("above_plotting_limit", lang)),
    stats::setNames(tr("moving_geometric_mean", lang), tr("moving_geometric_mean", lang))
  )
  widget$x$data <- lapply(widget$x$data, function(trace) {
    name <- if (is.null(trace$name)) "" else as.character(trace$name)
    if (grepl(tr("nondetect_at_lod", lang), name, fixed = TRUE)) {
      trace$name <- tr("nondetect_at_lod", lang)
      trace$legendgroup <- trace$name
      return(trace)
    }
    for (pattern in names(replacements)) {
      if (grepl(pattern, name, fixed = TRUE)) {
        trace$name <- unname(replacements[[pattern]])
        trace$legendgroup <- unname(replacements[[pattern]])
        break
      }
    }
    trace
  })
  widget
}

mod_city_pathogen_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h2(shiny::textOutput(ns("title"))),
    shiny::div(class = "city-pathogen-controls",
      shiny::selectInput(ns("city"), label = NULL, choices = character()),
      shiny::selectInput(ns("group"), label = NULL, choices = character()),
      shiny::selectInput(ns("pathogen"), label = NULL, choices = character()),
      shiny::div(class = "city-pathogen-window",
        shiny::radioButtons(ns("window"), label = NULL,
          choices = stats::setNames(c(30L, 183L, 365L, 730L, 0L),
            tr(c("month1", "months6", "year1", "years2", "all_history"), "en")),
          selected = app_config()$city_pathogen$default_window, inline = TRUE))),
    # Work in progress: hidden by default; the analysis is only calculated after the button is used.
    shiny::div(class = "ww-alert-toggle",
      shiny::actionButton(ns("toggle_alerts"), label = tr("alert_toggle_show", "en"), class = "btn-default")),
    shiny::div(class = "metric-cards",
      shiny::uiOutput(ns("trend_card")), shiny::uiOutput(ns("pc_card")),
      shiny::uiOutput(ns("level_card")), shiny::uiOutput(ns("alert_card"))),
    shiny::div(class = "city-pathogen-plot",
      plotly::plotlyOutput(ns("plot"), width = "100%", height = "560px")),
    shiny::uiOutput(ns("alert_title_ui")),
    shiny::uiOutput(ns("alert_plot_ui")),
    shiny::uiOutput(ns("alert_note"))
  )
}

# ww: list(alerts, computing, request) from app_server (shared, on-demand growth alerts).
mod_city_pathogen_server <- function(id, model, lang, config, ww) {
  shiny::moduleServer(id, function(input, output, session) {
    output$title <- shiny::renderText(tr("city_pathogen_title", lang()))
    shiny::observe({
      city <- shiny::isolate(if (!is.null(input$city) && input$city %in% config$reporting_cities) input$city else
        config$city_pathogen$default_city)
      shiny::updateSelectInput(session, "city", label = tr("selected_city", lang()),
        choices = config$reporting_cities, selected = city)
      group_choices <- stats::setNames(c("all", "seasonal", "nonseasonal", "respiratory", "gastrointestinal", "alert"),
        tr(c("all", "seasonal", "nonseasonal", "respiratory", "gastrointestinal", "alert_pathogens"), lang()))
      group <- shiny::isolate(if (!is.null(input$group) && input$group %in% unname(group_choices)) input$group else "all")
      shiny::updateSelectInput(session, "group", label = tr("pathogen_group", lang()),
        choices = group_choices, selected = group)
      window_choices <- stats::setNames(unname(config$city_pathogen$windows),
        tr(names(config$city_pathogen$windows), lang()))
      shiny::updateRadioButtons(session, "window", label = tr("lookback_window", lang()),
        choices = window_choices, selected = shiny::isolate(if (is.null(input$window))
          config$city_pathogen$default_window else input$window), inline = TRUE)
    })
    shiny::observe({
      group <- if (is.null(input$group)) "all" else input$group
      # "Pathogens with alert analysis": the ones with enough detections in the selected city (see compute_ww_status()).
      available <- if (identical(group, "alert")) {
        status <- tryCatch(model()$ww_status, error = function(e) NULL)
        if (is.data.frame(status) && !is.null(input$city)) status$pathogen[status$city == input$city & status$eligible] else
          character(0)
      } else city_pathogen_group(group, config)
      choices <- pathogen_choices(config, lang())
      choices <- choices[unname(choices) %in% available]
      if (!length(choices)) choices <- pathogen_choices(config, lang())   # no series with the analysis (or no data yet): show all
      current_pathogen <- shiny::isolate(input$pathogen)
      selected <- if (!is.null(current_pathogen) && current_pathogen %in% unname(choices)) current_pathogen else
        if (config$city_pathogen$default_pathogen %in% unname(choices)) config$city_pathogen$default_pathogen else
          unname(choices[1L])
      shiny::updateSelectInput(session, "pathogen", label = tr("selected_pathogen", lang()),
        choices = choices, selected = selected)
    })
    selected_metric <- shiny::reactive({
      value <- model()
      value$city_metrics[value$city_metrics$location == input$city &
        value$city_metrics$pathogen == input$pathogen, , drop = FALSE]
    })
    output$trend_card <- shiny::renderUI({
      row <- selected_metric()
      key <- if (nrow(row)) row$trend[1] else NA_character_
      city_pathogen_card(tr("trend", lang()), metric_label(key, lang()), "trend",
        city_pathogen_card_colors("trend", key))
    })
    output$pc_card <- shiny::renderUI({
      row <- selected_metric()
      value <- if (nrow(row)) format_pc(row$pc[1], row$pc_status[1], lang()) else "NA"
      status <- if (nrow(row)) row$pc_status[1] else NA_character_
      numeric_value <- if (nrow(row)) row$pc[1] else NA_real_
      city_pathogen_card(tr("percent_change", lang()), value, "pc",
        city_pathogen_card_colors("pc", status, numeric_value))
    })
    output$level_card <- shiny::renderUI({
      row <- selected_metric()
      key <- if (nrow(row)) row$level[1] else NA_character_
      city_pathogen_card(tr("viral_activity_level", lang()),
        metric_label(key, lang()), "level", city_pathogen_card_colors("level", key))
    })
    # ---- Growth alert: hidden until the button is used (optionally behind an access code) ----
    alerts_on <- shiny::reactiveVal(FALSE)
    access_granted <- shiny::reactiveVal(FALSE)
    code_required <- function() nzchar(Sys.getenv("HCVT_ALERTS_CODE", ""))
    shiny::observe({
      shiny::updateActionButton(session, "toggle_alerts",
        label = tr(if (alerts_on()) "alert_toggle_hide" else "alert_toggle_show", lang()))
    })
    shiny::observeEvent(input$toggle_alerts, {
      if (alerts_on()) return(alerts_on(FALSE))
      if (!code_required() || access_granted()) return(alerts_on(TRUE))
      shiny::showModal(shiny::modalDialog(title = tr("alert_code_title", lang()),
        shiny::passwordInput(session$ns("alert_code"), tr("alert_code_prompt", lang())),
        footer = shiny::tagList(shiny::modalButton(tr("alert_code_cancel", lang())),
          shiny::actionButton(session$ns("alert_code_ok"), tr("alert_code_ok", lang()), class = "btn-primary")),
        easyClose = TRUE))
    })
    shiny::observeEvent(input$alert_code_ok, {
      if (identical(input$alert_code, Sys.getenv("HCVT_ALERTS_CODE", ""))) {
        access_granted(TRUE)
        shiny::removeModal()
        alerts_on(TRUE)
      } else {
        shiny::showNotification(tr("alert_code_wrong", lang()), type = "error")
      }
    })
    # The analysis starts when the section is opened and again whenever the data are refreshed.
    shiny::observe({
      if (alerts_on()) {
        model()
        ww$request()
      }
    })
    selected_alert <- shiny::reactive({
      alerts <- ww$alerts()
      if (is.null(alerts)) return(NULL)
      alerts$results[[ww_alert_key(input$city, input$pathogen)]]
    })
    # Series without enough detections: detection only (card and figure), no alert analysis.
    detection_only <- shiny::reactive({
      status <- model()$ww_status
      if (!is.data.frame(status) || is.null(input$city) || is.null(input$pathogen)) return(FALSE)
      row <- status[status$city == input$city & status$pathogen == input$pathogen, , drop = FALSE]
      nrow(row) == 1L && !isTRUE(row$eligible)
    })
    output$alert_card <- shiny::renderUI({
      if (!alerts_on()) return(NULL)
      shiny::req(input$city, input$pathogen)
      if (detection_only()) {
        status <- model()$ww_status
        return(city_pathogen_detection_card(status[status$city == input$city & status$pathogen == input$pathogen, , drop = FALSE],
          lang(), config))
      }
      alerts <- ww$alerts()
      if (is.null(alerts)) {
        return(city_pathogen_alert_card(NULL, "", lang(), config, unavailable = TRUE, computing = ww$computing()))
      }
      city_pathogen_alert_card(selected_alert(), input$city, lang(), config, calibrated = isTRUE(alerts$calibrated))
    })
    output$alert_title_ui <- shiny::renderUI({
      if (alerts_on()) shiny::h3(tr(if (detection_only()) "detection_figure_title" else "alert_figure_title", lang()))
    })
    output$alert_note <- shiny::renderUI({
      if (!alerts_on()) return(NULL)
      rule <- config$ww_alerts$eligibility
      eligibility <- shiny::p(sprintf(tr("alert_note_eligibility", lang()), as.integer(rule$enter),
        as.integer(round(rule$window_days / 30.44)), as.integer(rule$exit)))
      if (detection_only()) return(shiny::div(class = "ww-alert-note", eligibility))
      shiny::div(class = "ww-alert-note", shiny::p(sprintf(tr("alert_note_realtime", lang()), config$ww_alerts$history_years)),
        shiny::p(tr("alert_note_rule", lang())), shiny::p(tr("alert_note_change", lang())),
        shiny::p(tr("alert_note_validation", lang())), eligibility)
    })
    # The figure only exists when there is a result; otherwise show why, without an empty box.
    output$alert_plot_ui <- shiny::renderUI({
      if (!alerts_on()) return(NULL)
      shiny::req(input$city, input$pathogen)
      if (detection_only()) return(shiny::div(class = "city-pathogen-plot",
        plotly::plotlyOutput(session$ns("alert_plot"), width = "100%", height = "420px")))
      entry <- selected_alert()
      if (is.list(entry) && is.data.frame(entry$daily)) {
        # Scale of the concentration axis: logarithmic (default; the alert is about relative growth) or linear.
        shiny::tagList(
          shiny::radioButtons(session$ns("alert_scale"), label = NULL, inline = TRUE,
            choices = stats::setNames(c("log", "linear"), tr(c("alert_scale_log", "alert_scale_linear"), lang())),
            selected = shiny::isolate(if (is.null(input$alert_scale)) "log" else input$alert_scale)),
          shiny::div(class = "city-pathogen-plot",
            plotly::plotlyOutput(session$ns("alert_plot"), width = "100%", height = "560px")))
      } else {
        shiny::div(class = "ww-alert-note", if (input$city %in% config$ww_alerts$exclude_cities)
          tr("alert_excluded", lang()) else if (is.null(ww$alerts()))
            tr(if (isTRUE(ww$computing())) "alert_computing" else "alert_unavailable", lang()) else
            if (is.list(entry)) tr("alert_status_insufficient", lang()) else tr("alert_no_series", lang()))
      }
    })
    output$alert_plot <- plotly::renderPlotly({
      value <- model()
      shiny::req(input$city, input$pathogen, input$window)
      if (detection_only()) {
        samples <- value$ww_lod[value$ww_lod$city == input$city & value$ww_lod$pathogen == input$pathogen, , drop = FALSE]
        days <- suppressWarnings(as.integer(input$window))
        sampled <- samples$date
        if (!is.na(days) && days > 0L) sampled <- sampled[sampled >= value$analysis_end - days + 1L]
        start_date <- if (length(sampled)) min(sampled) else min(samples$date, na.rm = TRUE)
        title <- paste(input$city, unname(pathogen_labels(config, lang())[input$pathogen]), sep = " - ")
        return(plotly::config(city_pathogen_detection_plot(samples, title, lang(), start_date,
          max(value$analysis_end, samples$date)), responsive = TRUE))
      }
      entry <- selected_alert()
      shiny::validate(shiny::need(is.list(entry) && is.data.frame(entry$daily),
        if (input$city %in% config$ww_alerts$exclude_cities) tr("alert_excluded", lang()) else
          tr("alert_no_series", lang())))
      days <- suppressWarnings(as.integer(input$window))
      end_date <- value$analysis_end
      # Start at the first sample inside the window (not at the window limit), as in the main figure.
      sampled <- entry$daily$date[!is.na(entry$daily$conc)]
      if (!is.na(days) && days > 0L) sampled <- sampled[sampled >= end_date - days + 1L]
      start_date <- if (length(sampled)) min(sampled) else min(entry$daily$date, na.rm = TRUE)
      title <- paste(input$city, unname(pathogen_labels(config, lang())[input$pathogen]), sep = " - ")
      log_scale <- !identical(input$alert_scale, "linear")
      # Linear axis: capped like the main figure (a high quantile of the quantified values), so a peak does not flatten the rest.
      y_max <- NULL
      if (!log_scale) {
        shown <- entry$daily[entry$daily$date >= start_date & entry$daily$date <= end_date, , drop = FALSE]
        quantified <- shown$conc[!is.na(shown$conc) & !shown$nondetect & shown$conc > 0]
        smooth <- 10^shown$level[!shown$below_lod %in% TRUE & is.finite(shown$level)]
        top <- c(if (length(quantified)) as.numeric(stats::quantile(quantified, config$city_pathogen$raw_cap_prob,
          na.rm = TRUE, names = FALSE, type = config$preprocessing$quantile_type)), smooth)
        if (length(top)) y_max <- 1.08 * max(top, na.rm = TRUE)
      }
      widget <- ww_env$ww_plot(entry, title, labels = city_pathogen_alert_labels(lang(), entry$current$status[1]),
        log_scale = log_scale, y_max = y_max)
      widget <- plotly::layout(widget, autosize = TRUE,
        xaxis = list(range = c(format(start_date), format(max(end_date, entry$daily$date)))),
        xaxis2 = list(range = c(format(start_date), format(max(end_date, entry$daily$date)))))
      plotly::config(widget, responsive = TRUE)
    })
    output$plot <- plotly::renderPlotly({
      value <- model()
      shiny::req(input$city, input$pathogen, input$window)
      days <- suppressWarnings(as.integer(input$window))
      end_date <- value$analysis_end
      # Start at the first sample of THIS series inside the window (a series may have gaps), so no empty stretch is shown.
      raw <- value$data[[paste0(input$pathogen, "_raw")]]
      series_dates <- value$data$Collection_Date[value$data$City == input$city & is.finite(raw)]
      window_start <- if (is.na(days) || days <= 0L) NULL else end_date - days + 1L
      if (!is.null(window_start)) series_dates <- series_dates[series_dates >= window_start]
      start_date <- if (length(series_dates)) min(series_dates) else if (!is.null(window_start)) window_start else
        min(value$data$Collection_Date, na.rm = TRUE)
      # Real-time LOD per sample (cheap to compute, independent of the growth-alert section).
      lod_table <- value$ww_lod
      lod_by_date <- if (is.data.frame(lod_table)) {
        lod_rows <- lod_table[lod_table$city == input$city & lod_table$pathogen == input$pathogen, c("date", "lod")]
        if (nrow(lod_rows)) lod_rows else NULL
      }
      plot <- city_pathogen_plot(value$data, input$city, input$pathogen,
        start_date, end_date, config, lang(), lod_by_date = lod_by_date)
      shiny::validate(shiny::need(!is.null(plot), tr("no_plot_data", lang())))
      widget <- city_pathogen_clean_legend(plotly::ggplotly(plot), lang())
      widget <- plotly::layout(widget, autosize = TRUE)
      plotly::config(widget, responsive = TRUE)
    })
  })
}
