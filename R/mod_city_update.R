mod_city_update_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h2(shiny::textOutput(ns("title"))),
    shiny::uiOutput(ns("period")),
    shiny::checkboxInput(ns("include_modesto"), label = tr("include_modesto", "en"), value = FALSE),
    shiny::strong(shiny::textOutput(ns("selector_label"))),
    shiny::div(class = "pathogen-controls",
      shiny::actionButton(ns("all"), label = "", class = "btn-default"),
      shiny::actionButton(ns("seasonal"), label = "", class = "btn-default"),
      shiny::actionButton(ns("nonseasonal"), label = "", class = "btn-default"),
      shiny::actionButton(ns("respiratory"), label = "", class = "btn-default"),
      shiny::actionButton(ns("gastrointestinal"), label = "", class = "btn-default"),
      shiny::actionButton(ns("clear"), label = "", class = "btn-default")),
    shiny::div(class = "pathogen-selector",
      shiny::checkboxGroupInput(ns("pathogens"), label = NULL,
        choices = pathogen_choices(app_config(), "en"), selected = app_config()$selected)),
    shiny::h3(shiny::textOutput(ns("pc_title"))), gt::gt_output(ns("pc_table")),
    shiny::h3(shiny::textOutput(ns("trend_title"))), gt::gt_output(ns("trend_table")),
    shiny::h3(shiny::textOutput(ns("comparison_title"))), gt::gt_output(ns("comparison_table")),
    shiny::uiOutput(ns("legend"))
  )
}

mod_city_update_server <- function(id, model, lang, config) {
  shiny::moduleServer(id, function(input, output, session) {
    output$title <- shiny::renderText(tr("city_title", lang()))
    output$period <- shiny::renderUI(report_period_ui(model()$report_end, lang()))
    output$selector_label <- shiny::renderText(tr("selected_pathogens", lang()))
    output$pc_title <- shiny::renderText(tr("pc_level", lang()))
    output$trend_title <- shiny::renderText(tr("trend_level", lang()))
    output$comparison_title <- shiny::renderText(tr("level_comparison", lang()))
    output$legend <- shiny::renderUI(table_legend_ui(lang(), config))
    shiny::observe({
      shiny::updateCheckboxInput(session, "include_modesto", label = tr("include_modesto", lang()))
      labels <- pathogen_choices(config, lang())
      # Keep the current selection when the language changes (NULL = cleared by the user).
      selected <- shiny::isolate(input$pathogens)
      shiny::updateCheckboxGroupInput(session, "pathogens",
        label = NULL, choices = labels,
        selected = intersect(selected, unname(labels)))
      for (key in c("all", "seasonal", "nonseasonal", "respiratory", "gastrointestinal", "clear")) {
        shiny::updateActionButton(session, key, label = tr(key, lang()))
      }
    })
    shiny::observeEvent(input$all, shiny::updateCheckboxGroupInput(session, "pathogens",
      selected = unname(pathogen_choices(config, lang()))))
    shiny::observeEvent(input$seasonal, shiny::updateCheckboxGroupInput(session, "pathogens",
      selected = intersect(config$seasonal, names(config$pathogens))))
    shiny::observeEvent(input$nonseasonal, shiny::updateCheckboxGroupInput(session, "pathogens",
      selected = setdiff(names(config$pathogens), config$seasonal)))
    shiny::observeEvent(input$respiratory, shiny::updateCheckboxGroupInput(session, "pathogens",
      selected = intersect(config$respiratory, names(config$pathogens))))
    shiny::observeEvent(input$gastrointestinal, shiny::updateCheckboxGroupInput(session, "pathogens",
      selected = intersect(config$gastrointestinal, names(config$pathogens))))
    shiny::observeEvent(input$clear, shiny::updateCheckboxGroupInput(session, "pathogens", selected = character()))
    table_locations <- shiny::reactive({
      if (isFALSE(input$include_modesto)) setdiff(config$reporting_cities, "Modesto") else
        config$reporting_cities
    })
    output$pc_table <- gt::render_gt({
      value <- model()
      selected <- if (is.null(input$pathogens)) character() else input$pathogens
      build_metric_table(value$city_metrics, selected,
        table_locations(), c("pc", "level"), config, lang(), "pc_level",
        show_latest_sample = TRUE)
    }) |> shiny::bindCache("city_pc", model()$city_metrics, input$pathogens, table_locations(), lang())
    output$trend_table <- gt::render_gt({
      value <- model()
      selected <- if (is.null(input$pathogens)) character() else input$pathogens
      build_metric_table(value$city_metrics, selected,
        table_locations(), c("trend", "level"), config, lang(), "trend_level")
    }) |> shiny::bindCache("city_trend", model()$city_metrics, input$pathogens, table_locations(), lang())
    output$comparison_table <- gt::render_gt({
      value <- model()
      selected <- if (is.null(input$pathogens)) character() else input$pathogens
      build_metric_table(value$city_metrics, selected, table_locations(),
        c("level", "wlevel", "wval"), config, lang(), "level_comparison")
    }) |> shiny::bindCache("city_comparison", model()$city_metrics, input$pathogens, table_locations(), lang())
  })
}
