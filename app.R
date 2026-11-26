if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("The Research Studio requires shiny. Install it with install.packages(\"shiny\").")
}

ui <- shiny::fluidPage(
  shiny::titlePanel("CAPEnewsindex Research Studio"),
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h4("Index construction"),
      shiny::textInput("archive", "Archive folder"),
      shiny::textInput("keywords", "Keyword file", value = ""),
      shiny::selectInput(
        "index_spec", "Index groups",
        choices = c(
          "Economic policy uncertainty" = "economic,policy,uncertainty",
          "Trade policy uncertainty" = "trade,policy,uncertainty",
          "Energy policy uncertainty" = "energy,policy,uncertainty",
          "Custom" = "custom"
        )
      ),
      shiny::textInput("custom_groups", "Custom groups (comma-separated)", value = ""),
      shiny::textInput("index_name", "Index name", value = ""),
      shiny::textInput("countries", "Countries (comma-separated, or all)", value = "all"),
      shiny::textInput("start", "Start month (YYYY-MM)", value = ""),
      shiny::textInput("end", "End month (YYYY-MM)", value = ""),
      shiny::textInput("history", "History period (start,end)", value = ""),
      shiny::textInput("gdp", "GDP file (optional)", value = ""),
      shiny::selectInput(
        "gdp_frequency", "GDP frequency",
        choices = c("Auto" = "auto", "Annual" = "annual",
                    "Quarterly" = "quarterly", "Monthly" = "monthly")
      ),
      shiny::textAreaInput(
        "groups_json", "Country groups as JSON (optional)",
        placeholder = '{"West Africa":["Nigeria","Ghana"]}', rows = 3
      ),
      shiny::selectInput("rules", "Matching rules", choices = c("cape", "legacy")),
      shiny::actionButton("build", "Build index", class = "btn-primary"),
      shiny::hr(),
      shiny::textInput("output_folder", "Export folder", value = "capenewsindex_results"),
      shiny::selectInput(
        "export_files", "Export",
        choices = c("Excel" = "excel", "CSV" = "csv", "Chart" = "chart",
                    "Dashboard" = "dashboard", "All" = "all")
      ),
      shiny::actionButton("export", "Save results")
    ),
    shiny::mainPanel(
      shiny::tabsetPanel(
        shiny::tabPanel("Index studio", shiny::verbatimTextOutput("summary")),
        shiny::tabPanel(
          "Analytics",
          shiny::selectInput(
            "chart", "Chart",
            choices = c("Index trend" = "line", "Country heatmap" = "heatmap",
                        "Latest ranking" = "rank", "Distribution" = "distribution")
          ),
          shiny::plotOutput("analytics_plot", height = "500px"),
          shiny::tableOutput("index_table")
        ),
        shiny::tabPanel(
          "Regional & group aggregation",
          shiny::plotOutput("groups_plot", height = "500px"),
          shiny::tableOutput("groups_table")
        ),
        shiny::tabPanel(
          "Dictionary workbench",
          shiny::actionButton("inspect_dictionary", "Validate keyword file"),
          shiny::verbatimTextOutput("dictionary_report"),
          shiny::tableOutput("dictionary_table")
        ),
        shiny::tabPanel(
          "Archive diagnostics",
          shiny::actionButton("scan_archive", "Scan archive"),
          shiny::tableOutput("coverage_table"),
          shiny::tableOutput("validation_table"),
          shiny::verbatimTextOutput("health_report")
        ),
        shiny::tabPanel(
          "Export & publication",
          shiny::verbatimTextOutput("export_report"),
          shiny::downloadButton("download_report", "Download HTML report")
        ),
        shiny::tabPanel(
          "QA & test telemetry",
          shiny::verbatimTextOutput("environment_report"),
          shiny::actionButton("run_tests", "Run package tests"),
          shiny::verbatimTextOutput("test_report")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  result <- shiny::reactiveVal(NULL)
  export_status <- shiny::reactiveVal("Build an index before exporting.")
  test_status <- shiny::reactiveVal("Tests have not been run.")

  shiny::observeEvent(input$build, {
    groups <- if (identical(input$index_spec, "custom")) {
      trimws(strsplit(input$custom_groups, ",", fixed = TRUE)[[1]])
    } else {
      trimws(strsplit(input$index_spec, ",", fixed = TRUE)[[1]])
    }
    groups <- groups[nzchar(groups)]
    if (length(groups) < 2L) {
      shiny::showNotification("Choose at least two keyword groups.", type = "error")
      return()
    }
    countries <- trimws(strsplit(input$countries, ",", fixed = TRUE)[[1]])
    countries <- countries[nzchar(countries)]
    if (identical(tolower(input$countries), "all")) countries <- "all"
    history <- NULL
    if (nzchar(trimws(input$history))) {
      history <- trimws(strsplit(input$history, ",", fixed = TRUE)[[1]])
      if (length(history) != 2L) {
        shiny::showNotification("History must be two comma-separated YYYY-MM values.", type = "error")
        return()
      }
    }
    country_groups <- NULL
    if (nzchar(trimws(input$groups_json))) {
      country_groups <- tryCatch(
        jsonlite::fromJSON(input$groups_json, simplifyVector = FALSE),
        error = function(error) {
          shiny::showNotification(conditionMessage(error), type = "error")
          NULL
        }
      )
      if (is.null(country_groups)) return()
    }
    built <- tryCatch(
      capenewsindex::build_index(
        archive = input$archive,
        keywords = input$keywords,
        countries = countries,
        start = if (nzchar(input$start)) input$start else NULL,
        end = if (nzchar(input$end)) input$end else NULL,
        history = history,
        index = groups,
        name = if (nzchar(trimws(input$index_name))) trimws(input$index_name) else NULL,
        gdp = if (nzchar(trimws(input$gdp))) input$gdp else NULL,
        gdp_frequency = input$gdp_frequency,
        groups = country_groups,
        rules = input$rules,
        verbose = TRUE
      ),
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error", duration = NULL)
        NULL
      }
    )
    if (!is.null(built)) {
      result(built)
      shiny::showNotification("Index built successfully.", type = "message")
    }
  })

  output$summary <- shiny::renderPrint({
    current <- result()
    if (is.null(current)) "Configure the index and select Build index." else {
      print(current)
      capenewsindex::result_show(current, months = 6)
    }
  })

  output$analytics_plot <- shiny::renderPlot({
    current <- result()
    shiny::req(current)
    table <- current$country
    if (is.null(table) || !nrow(table)) table <- current$no_history
    shiny::req(!is.null(table), nrow(table) > 0)
    switch(
      input$chart,
      heatmap = capenewsindex::plot_heatmap(table),
      rank = capenewsindex::plot_rank(table, max(table$year_month)),
      distribution = capenewsindex::plot_distribution(table),
      capenewsindex::plot_index(table)
    )
  })

  output$index_table <- shiny::renderTable({
    current <- result()
    shiny::req(current)
    capenewsindex::result_table(current)
  })

  output$groups_plot <- shiny::renderPlot({
    current <- result()
    shiny::req(current, !is.null(current$groups), nrow(current$groups) > 0)
    capenewsindex::plot_regions(current$groups)
  })
  output$groups_table <- shiny::renderTable({
    current <- result()
    shiny::req(current)
    current$groups
  })

  dictionary_check <- shiny::eventReactive(input$inspect_dictionary, {
    tryCatch(
      {
        dictionary <- capenewsindex::dictionary_read(input$keywords)
        list(dictionary = dictionary,
             issues = capenewsindex::dictionary_validate(dictionary))
      },
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error")
        NULL
      }
    )
  })
  output$dictionary_report <- shiny::renderPrint({
    checked <- dictionary_check()
    shiny::req(checked)
    if (!nrow(checked$issues)) "Dictionary validation passed." else checked$issues
  })
  output$dictionary_table <- shiny::renderTable({
    checked <- dictionary_check()
    shiny::req(checked)
    capenewsindex::dictionary_to_table(checked$dictionary)
  })

  archive_scan <- shiny::eventReactive(input$scan_archive, {
    tryCatch(
      list(
        coverage = capenewsindex::coverage(input$archive),
        validation = capenewsindex::validate_archive(input$archive),
        health = if (nzchar(trimws(input$keywords))) {
          capenewsindex::health_check(input$archive, input$keywords, verbose = FALSE)
        } else NULL
      ),
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error")
        NULL
      }
    )
  })
  output$coverage_table <- shiny::renderTable({
    scan <- archive_scan()
    shiny::req(scan)
    scan$coverage
  })
  output$validation_table <- shiny::renderTable({
    scan <- archive_scan()
    shiny::req(scan)
    scan$validation
  })
  output$health_report <- shiny::renderPrint({
    scan <- archive_scan()
    shiny::req(scan)
    if (is.null(scan$health)) "Provide a keyword file to run the health check." else scan$health
  })

  shiny::observeEvent(input$export, {
    current <- result()
    if (is.null(current)) {
      shiny::showNotification("Build an index before exporting.", type = "error")
      return()
    }
    saved <- tryCatch(
      {
        capenewsindex::result_save(
          current, folder = input$output_folder, files = input$export_files
        )
        paste("Results saved to", normalizePath(input$output_folder, mustWork = FALSE))
      },
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error")
        NULL
      }
    )
    if (!is.null(saved)) export_status(saved)
  })
  output$export_report <- shiny::renderText(export_status())
  output$download_report <- shiny::downloadHandler(
    filename = function() {
      current <- result()
      if (is.null(current)) "capenewsindex_report.html" else {
        paste0(tolower(current$measure), "_report.html")
      }
    },
    content = function(file) {
      current <- result()
      shiny::req(current)
      table <- current$country
      if (is.null(table) || !nrow(table)) table <- current$no_history
      capenewsindex::save_report(table, file, format = "html")
    }
  )

  output$environment_report <- shiny::renderPrint({
    list(
      package_version = as.character(utils::packageVersion("capenewsindex")),
      R_version = R.version.string,
      platform = R.version$platform,
      optional_packages = c("ggplot2", "openxlsx", "arrow", "testthat"),
      installed = vapply(c("ggplot2", "openxlsx", "arrow", "testthat"),
                         requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
    )
  })
  shiny::observeEvent(input$run_tests, {
    if (!requireNamespace("testthat", quietly = TRUE)) {
      test_status("Install testthat to run the package test suite.")
      return()
    }
    output_text <- tryCatch(
      capture.output(testthat::test_local(".", reporter = "summary")),
      error = function(error) paste("Test run failed:", conditionMessage(error))
    )
    test_status(paste(output_text, collapse = "\n"))
  })
  output$test_report <- shiny::renderText(test_status())
}

shiny::shinyApp(ui = ui, server = server)
