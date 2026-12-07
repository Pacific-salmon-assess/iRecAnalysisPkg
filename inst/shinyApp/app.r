library(dplyr, warn.conflicts = FALSE)
library(purrr)
library(stringr)
library(glue)
library(fs)

LicYears <- 2012:as.integer(format(Sys.Date(), "%Y"))
LicYears <-
  iRecAnalysisPkg::getLicenceYearText(LicYears) %>%
  sort(decreasing = TRUE)

#################### UI

# textInput("adj_lic_text", "Adjust Licence IDs", ""),
# actionButton(inputId = "create_adj", label = "Create Adjustment File"),
# tags$hr(),

ui <- fluidPage(
  tags$head(
    tags$style(HTML(
      "
      /* Application header */
      .app-header {
        display: flex;
        justify-content: space-between;
        align-items: center;
        padding: 20px 0;
        border-bottom: 1px solid #dddddd;
        margin-bottom: 25px;
      }

      .app-title {
        margin: 0;
        font-size: 24px;
        font-weight: 600;
        color: #222222;
      }

      .app-subtitle {
        color: #666666;
        font-size: 14px;
        margin: 5px 0 0 0;
      }

      .version-badge {
        background-color: #eeeeee;
        color: #444444;
        border-radius: 20px;
        padding: 5px 12px;
        font-size: 12px;
        font-weight: 600;
      }

      /* Sidebar container */
      .well {
        background-color: #f8f9fa;
        border: 1px solid #e0e0e0;
        border-radius: 8px;
        padding: 22px;
        box-shadow: none;
      }

      /* Sidebar section headings */
      .sidebar-section {
        font-size: 16px;
        font-weight: 600;
        color: #222222;
        margin-top: 5px;
        margin-bottom: 16px;
      }

      /* Input labels */
      .well .control-label {
        font-size: 13px;
        font-weight: 500;
        color: #666666;
        margin-bottom: 8px;
      }

      /* Input fields */
      .well .form-control,
      .well .selectize-input {
        border: 1px solid #d6d6d6;
        border-radius: 6px;
        box-shadow: none;
      }

      /* Sidebar buttons */
      .well .btn {
        width: 100%;
        margin-bottom: 12px;
        padding: 10px;
        border-radius: 6px;
        font-size: 13px;
        white-space: normal;
        transition: background-color 0.2s ease;
      }

      .well .btn-default {
        background-color: #f1f1f1;
        border-color: #d6d6d6;
        color: #222222;
      }

      .well .btn-default:hover {
        background-color: #e5e5e5;
        border-color: #cccccc;
      }

      /* NRLS retrieval button */
      #refresh_licences {
        background-color: #245781;
        border-color: #245781;
        color: white;
        font-weight: 500;
      }

      #refresh_licences:hover {
        background-color: #1b4263;
        border-color: #1b4263;
      }

      /* Section dividers */
      .well hr {
        border-top: 1px solid #d6d6d6;
        margin: 22px 0;
      }
    "
    ))
  ),

  # Application header
  tags$div(
    class = "app-header",

    tags$div(
      tags$h3(
        "iREC Analysis",
        class = "app-title"
      ),

      tags$p(
        "Internet Recreational Effort and Catch",
        class = "app-subtitle"
      )
    ),

    tags$span(
      paste0("v", packageVersion("iRecAnalysisPkg")),
      class = "version-badge"
    )
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      # Survey settings
      tags$h4(
        "Survey settings",
        class = "sidebar-section"
      ),

      selectInput(
        "lic_year",
        "Licence year",
        LicYears
      ),

      selectInput(
        "month",
        "Survey month",
        c(
          month.name[iRecAnalysisPkg:::LicenceMonthStart:12],
          month.name[1:(iRecAnalysisPkg:::LicenceMonthStart - 1)]
        ),
        selected = month.name[iRecAnalysisPkg:::LicenceMonthStart]
      ),

      tags$hr(),

      # NRLS licence data
      tags$h4(
        "NRLS licence data",
        class = "sidebar-section"
      ),

      passwordInput(
        "nrls_pw",
        "NRLS password",
        ""
      ),

      actionButton(
        "refresh_licences",
        "Retrieve licences"
      ),

      tags$hr(),

      # Survey analysis
      tags$h4(
        "Survey analysis",
        class = "sidebar-section"
      ),

      actionButton(
        "month_analysis",
        "Run monthly analysis"
      ),

      actionButton(
        "annual_analysis",
        "Run annual analysis"
      ),

      actionButton(
        "export",
        "Export survey responses"
      ),
    ),

    mainPanel(
      width = 9,

      tags$h2("Run Log"),
      textOutput("run_month_analysis_log"),
      textOutput("run_annual_analysis_log"),
      textOutput("refresh_nrls_lic_log"),
      textOutput("export_file_log"),

      tags$h2("Survey Parameters"),
      tableOutput("survey_param")
    )
  )
)
#################### Server

server <- function(input, output) {
  output$survey_param <- renderTable({
    survey_params <-
      tibble(
        Parameter = c(
          "iRec Analysis Directory",
          "Licence Year",
          "Survey Month"
        ),
        Value = c(
          iRecAnalysisPkg:::getiRecAnalysisDir(),
          input$lic_year,
          input$month
        )
      )

    year_path <- iRecAnalysisPkg:::getSurveyYearPath(input$lic_year)
    if (dir_exists(year_path) == FALSE) {
      return(glue("The survey year directory '{year_path}' does not exist"))
    }

    year_config <- iRecAnalysisPkg:::loadAnalysisYearConfig(input$lic_year)

    survey_dir <- iRecAnalysisPkg:::getSurveyPath(
      input$month,
      year_config$year_data_path,
      year_config$annual_expire_date
    )

    if (dir_exists(survey_dir) == FALSE) {
      return(glue("The survey directory '{survey_dir}' does not exist"))
    }

    config <- iRecAnalysisPkg::loadAnalysisConfig(
      input$lic_year,
      input$month,
      year_config = year_config,
      irec_dir_root = iRecAnalysisPkg:::getiRecAnalysisDir()
    )
    if (is.list(config)) {
      config <-
        config %>%
        map(paste0, collapse = ",")

      survey_params <-
        tibble(Parameter = names(config), Value = unlist(config)) %>%
        bind_rows(survey_params)
    }
    return(survey_params)
  })

  # run_month_analysis_func <- eventReactive(input$month_analysis, {
  #   lic_year <- as.integer(str_sub(input$lic_year, 1, 4))
  #   result <- iRecAnalysisPkg::runSingleMonthAnalysis(lic_year, input$month)
  #   return(result)
  # })
  #
  # run_annual_analysis_func <- eventReactive(input$annual_analysis, {
  #   lic_year <- as.integer(str_sub(input$lic_year, 1, 4))
  #   result <- iRecAnalysisPkg::runAnnualAnalysis(lic_year)
  #   return(result)
  # })

  run_month_analysis_func <- eventReactive(input$month_analysis, {
    lic_year <- as.integer(str_sub(input$lic_year, 1, 4))
    result <- iRecAnalysisPkg::runSingleMonthAnalysis(lic_year, input$month)

    shiny::showNotification(
      glue("Monthly analysis completed: {input$month} {input$lic_year}"),
      type = "message",
      duration = 30
    )

    return(result)
  })

  run_annual_analysis_func <- eventReactive(input$annual_analysis, {
    lic_year <- as.integer(str_sub(input$lic_year, 1, 4))
    result <- iRecAnalysisPkg::runAnnualAnalysis(lic_year)

    shiny::showNotification(
      glue("Annual analysis completed: {input$lic_year}"),
      type = "message",
      duration = 30
    )

    return(result)
  })
  refresh_nrls_lic_func <- eventReactive(input$refresh_licences, {
    lic_year <- as.integer(str_sub(input$lic_year, 1, 4))

    result <- shiny::withProgress(
      message = "Retrieving NRLS licences",
      detail = "Initializing...",
      value = 0,
      {
        iRecAnalysisPkg::refreshNrlsLicenceFile(
          lic_year,
          password = input$nrls_pw,
          progress = function(value, detail) {
            message(sprintf("Progress: %.0f%% | %s", value * 100, detail))

            shiny::setProgress(
              value = value,
              detail = detail
            )
          }
        )
      }
    )

    return(result)
  })

  # create_adj_func <- eventReactive(input$create_adj, {
  #   config <- iRecAnalysisPkg::loadAnalysisConfig(input$lic_year, input$month)
  #   licence_ids <- iRecAnalysisPkg:::parseLicenceIds(input$adj_lic_text)
  #   return(iRecAnalysisPkg::createAdjFile(licence_ids, config))
  # })

  export_func <- eventReactive(input$export, {
    lic_year <- as.integer(str_sub(input$lic_year, 1, 4))
    export_filename <- exportSingleMonthResults(lic_year, input$month)
    return(export_filename)
  })

  # output$run_month_analysis_log <- renderText({
  #   analysis_filename <- run_month_analysis_func()
  #   glue("Analysis result at: {analysis_filename}")
  # })
  #
  # output$run_annual_analysis_log <- renderText({
  #   analysis_filename <- run_annual_analysis_func()
  #   glue("Analysis result at: {analysis_filename}")
  # })

  output$run_month_analysis_log <- renderText({
    analysis_filename <- run_month_analysis_func()

    glue(
      "Monthly analysis completed successfully. ",
      "Results saved to: {analysis_filename}"
    )
  })

  output$run_annual_analysis_log <- renderText({
    analysis_filename <- run_annual_analysis_func()

    glue(
      "Annual analysis completed successfully. ",
      "Results saved to: {analysis_filename}"
    )
  })

  output$refresh_nrls_lic_log <- renderText({
    refresh_log <- refresh_nrls_lic_func()
    glue("Refresh NRLS licence result: {refresh_log}")
  })

  # output$create_adj_file_log <- renderText({
  #   adj_filename <- create_adj_func()
  #   glue("Adjustment file created at: {adj_filename}")
  # })

  output$export_file_log <- renderText({
    export_filename <- export_func()
    glue("Export file created at: {export_filename}")
  })
}

shinyApp(ui = ui, server = server)
