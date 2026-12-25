#' Run Single Month Analysis
#'
#' Run analysis for single survey month and write results to an Excel file
#'
#' @param lic_year Licence year (e.g. 2016 for licence year 2016/17)
#' @param month_name Month to analyse take from month.name (e.g "February")
#' @param irec_dir_root Path to the iRec data root directory
#'
#' @return The Excel document file name that contains all the month's survey data
#'
#' @export
#'
runSingleMonthAnalysis <- function(
  lic_year,
  month_name,
  irec_dir_root = getiRecAnalysisDir()
) {
  clearLogMessages()
  lic_year_txt <- getLicenceYearText(lic_year)

  if (month_name %notin% month.name) {
    stop(glue("The provided month {month_name} is invalid."))
  }

  # -----------------------------------------------------------------------------
  # Record basic analysis information
  # -----------------------------------------------------------------------------

  analysis_method <- if (lic_year < InstLicYearStart) {
    "Pre/Post"
  } else {
    "Instantaneous"
  }

  addLogMessages(
    "Licence year: {lic_year_txt}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "Survey month: {month_name}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "Estimation methodology: {analysis_method}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "Package version: {utils::packageVersion('iRecAnalysisPkg')}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "R session time zone: {Sys.timezone()}",
    section = "Analysis",
    level = "INFO"
  )

  config <- loadAnalysisConfig(
    lic_year_txt,
    month_name,
    irec_dir_root = irec_dir_root
  )
  # -----------------------------------------------------------------------------
  # Record survey dates and input filenames
  # -----------------------------------------------------------------------------

  addLogMessages(
    "Survey start date: {config$survey_dates[1]}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "Survey end date: {config$survey_dates[2]}",
    section = "Analysis",
    level = "INFO"
  )

  addLogMessages(
    "Survey response file: {basename(config$survey_result_filename)}",
    section = "Input files",
    level = "INFO"
  )

  addLogMessages(
    "Reading NRLS licence file: {basename(config$licence_filename)}",
    section = "Licence data",
    level = "INFO"
  )

  elic_data <-
    loadLicenceFile(
      config$licence_filename,
      config$annual_date_range[1],
      config$annual_date_range[2]
    ) %>%
    subsetLicences(config$survey_dates[1], config$survey_dates[2])

  if ("stamp_purchase_date" %in% colnames(elic_data)) {
    elic_data <-
      elic_data %>%
      mutate(
        stamp = if_else(
          !is.na(stamp_purchase_date) &
            ((licence_type == LicTypeAnnual &
              stamp_purchase_date < config$survey_dates[2]) |
              (licence_type != LicTypeAnnual &
                stamp_purchase_date <= config$survey_dates[2])),
          TRUE,
          FALSE
        )
      )
  }
  if (lic_year < InstLicYearStart) {
    result_list <- runPrePostSurveyAnalysis(config, elic_data)
  } else {
    result_list <- runInstSurveyAnalysis(config, elic_data)
  }

  result_doc <- createWorkbook()

  result_list$log <-
    result_list$log %>%
    mutate(log_messages = stri_trans_general(log_messages, "latin-ascii"))

  addXlWorksheet(result_list$licence_summary, result_doc, "Licence Summary")
  addXlWorksheet(result_list$survey_summary, result_doc, "Survey Summary")
  addXlWorksheet(
    result_list$survey_sample_sizes,
    result_doc,
    "Survey Sample Sizes"
  )
  addXlWorksheet(
    result_list$survey_specific_variance,
    result_doc,
    "Survey Individual Variance"
  )
  addXlWorksheet(
    result_list$detail_estimated_catch,
    result_doc,
    "Detailed Estimated Catch"
  )
  addXlWorksheet(
    result_list$summary_estimated_catch,
    result_doc,
    "Summary Estimated Catch"
  )

  addXlWorksheet(
    result_list$total_variance,
    result_doc,
    "Summary Total Variance"
  )

  # Export Halibut length records when available
  if (!is.null(result_list$halibut_lengths)) {
    addXlWorksheet(
      result_list$halibut_lengths,
      result_doc,
      "Halibut Lengths"
    )
  }

  addXlWorksheet(result_list$log, result_doc, "Log")

  saveWorkbook(
    result_doc,
    file = config$analysis_result_filename,
    overwrite = FALSE
  )

  return(config$analysis_result_filename)
}

#' Add Annual Excel Worksheet
#'
#' Helper function to combine list of monthly data frames into a single annual data frames
#' and writes it to a provided Excel document as a new worksheet
#'
#' @param data_list with monthly survey results
#' @param data_name name of data frames to combine
#' @param result_doc An excel document
#' @param worksheet_name The name of the work sheet to add
#'
#' @return The list provided as data_list is returned (allows writing multiple worksheets in a pipe)
#'
#' @importFrom purrr map_dfr
#' @importFrom dplyr arrange
#'
addAnnualXlWorksheet <- function(
  data_list,
  data_name,
  result_doc,
  worksheet_name
) {
  data_list %>%
    map_dfr(data_name) %>%
    arrange(Year, Month_Id) %>%
    select(-Month_Id) %>%
    addXlWorksheet(result_doc, worksheet_name)

  return(data_list)
}

#' Run Annual Analysis
#'
#' Run analysis for all months within a licence year to a single annual Excel file
#'
#' @param lic_year Licence year (e.g. 2016 for licence year 2016/17)
#' @param irec_dir_root Path to the iRec data root directory
#'
#' @return The Excel document file name that contains all the annual data
#'
#' @export
#'
#' @importFrom purrr map
#' @importFrom fs dir_exists
#' @importFrom openxlsx createWorkbook saveWorkbook
#' @importFrom stringi stri_trans_general
#'
runAnnualAnalysis <- function(lic_year, irec_dir_root = getiRecAnalysisDir()) {
  lic_year_txt <- getLicenceYearText(lic_year)

  year_config <- loadAnalysisYearConfig(
    lic_year_txt,
    irec_dir_root = irec_dir_root
  )

  elic_data <-
    loadLicenceFile(
      year_config$licence_filename,
      year_config$annual_date_range[1],
      year_config$annual_date_range[2]
    )

  funRunMonthAnalysis <- function(
    month_name,
    lic_year_txt,
    elic_data,
    irec_dir_root,
    year_config
  ) {
    print(glue("Processing {month_name}"))

    survey_path <- getSurveyPath(
      month_name,
      year_config$year_data_path,
      year_config$annual_expire_date
    )

    clearLogMessages()

    if (dir_exists(survey_path) == FALSE) {
      addLogMessages("WARNING: Survey data is missing from '{survey_path}'")
      return(list(log = getLogMessages()))
    }

    config <- loadAnalysisConfig(
      lic_year_txt,
      month_name,
      irec_dir_root = irec_dir_root,
      year_config = year_config
    )

    elic_data <-
      elic_data %>%
      subsetLicences(config$survey_dates[1], config$survey_dates[2])

    if ("stamp_purchase_date" %in% colnames(elic_data)) {
      elic_data <-
        elic_data %>%
        mutate(
          stamp = if_else(
            !is.na(stamp_purchase_date) &
              ((licence_type == LicTypeAnnual &
                stamp_purchase_date < config$survey_dates[2]) |
                (licence_type != LicTypeAnnual &
                  stamp_purchase_date <= config$survey_dates[2])),
            TRUE,
            FALSE
          )
        )
    }

    if (lic_year < InstLicYearStart) {
      survey_data <- runPrePostSurveyAnalysis(config, elic_data)
    } else {
      survey_data <- runInstSurveyAnalysis(config, elic_data)
    }

    survey_data <- map(
      survey_data,
      ~ .x %>%
        mutate(
          Year = year(config$survey_dates[1]),
          Month_Id = which(month_name %in% month.name),
          Month = month_name
        ) %>%
        select(Year, Month_Id, Month, everything()),
      month_name
    )

    return(survey_data)
  }

  x <- map(
    month.name,
    funRunMonthAnalysis,
    lic_year_txt,
    elic_data,
    irec_dir_root,
    year_config
  )

  result_doc <- createWorkbook()

  x$log <-
    x$log %>%
    mutate(log_messages = stri_trans_general(log_messages, "latin-ascii"))

  x %>%
    addAnnualXlWorksheet("licence_summary", result_doc, "Licence Summary") %>%
    addAnnualXlWorksheet("survey_summary", result_doc, "Survey Summary") %>%
    addAnnualXlWorksheet(
      "survey_sample_sizes",
      result_doc,
      "Survey Sample Sizes"
    ) %>%
    addAnnualXlWorksheet(
      "survey_specific_variance",
      result_doc,
      "Survey Individual Variance"
    ) %>%
    addAnnualXlWorksheet(
      "detail_estimated_catch",
      result_doc,
      "Detailed Estimated Catch"
    ) %>%
    addAnnualXlWorksheet(
      "summary_estimated_catch",
      result_doc,
      "Summary Estimated Catch"
    ) %>%
    addAnnualXlWorksheet(
      "total_variance",
      result_doc,
      "Summary Total Variance"
    ) %>%
    addAnnualXlWorksheet("log", result_doc, "Log")

  saveWorkbook(
    result_doc,
    file = year_config$annual_irec_result_filename,
    overwrite = FALSE
  )

  return(year_config$annual_irec_result_filename)
}


#' Run iRecAnalysis User Interface
#'
#' Start a shiny server with the user interface for the iRecAnalysis package
#'
#' @param analysis_dir Directory where iRec analysis is maintained
#' @param port Port number to run shiny server on
#'
#' @export
#'
#' @import shiny
#' @importFrom utils packageName
#'
runUI <- function(analysis_dir, port = 9001) {
  setiRecAnalysisDir(analysis_dir)
  appDir <- system.file("shinyApp", package = packageName())
  if (appDir == "") {
    stop(
      glue(
        "Could not find example directory. Try re-installing `{packageName()}`."
      ),
      call. = FALSE
    )
  }

  shiny::runApp(appDir, display.mode = "normal", port = port)
}


#' Export Single Month Survey Results
#'
#' Combine the survey results with licence category information and export to an excel file.
#' This includes applying all adjustments.
#'
#' @param lic_year Licence year (e.g. 2016 for licence year 2016/17)
#' @param month_name Month to analyze taken from month.name (e.g "February")
#' @param irec_dir_root Path to the iRec data root directory
#'
#' @return The Excel document file name that contains all the month's survey responses
#'
#' @export
#'
exportSingleMonthResults <- function(
  lic_year,
  month_name,
  irec_dir_root = getiRecAnalysisDir()
) {
  clearLogMessages()
  lic_year_txt <- getLicenceYearText(lic_year)

  if (month_name %notin% month.name) {
    stop(glue("The provided month {month_name} is invalid."))
  }

  config <- loadAnalysisConfig(
    lic_year_txt,
    month_name,
    irec_dir_root = irec_dir_root
  )
  addLogMessages(
    "Reading survey response file: ",
    basename(config$licence_filename)
  )

  elic_data <-
    loadLicenceFile(
      config$licence_filename,
      config$annual_date_range[1],
      config$annual_date_range[2]
    ) %>%
    subsetLicences(config$survey_dates[1], config$survey_dates[2])

  if ("stamp_purchase_date" %in% colnames(elic_data)) {
    elic_data <-
      elic_data %>%
      mutate(
        stamp = if_else(
          !is.na(stamp_purchase_date) &
            ((licence_type == LicTypeAnnual &
              stamp_purchase_date < config$survey_dates[2]) |
              (licence_type != LicTypeAnnual &
                stamp_purchase_date <= config$survey_dates[2])),
          TRUE,
          FALSE
        )
      )
  }

  survey_data <-
    loadSurveyResults(
      config$survey_result_filename,
      config$survey_start_date,
      config$exclude_filename,
      config$survey_adj_filename
    ) %>%
    select(-first_name, -last_name, -email)

  if (
    "survey_access_key" %in%
      colnames(elic_data) &&
      any(!is.na(elic_data$survey_access_key))
  ) {
    survey_data <-
      elic_data %>%
      filter(!is.na(survey_access_key)) %>%
      right_join(survey_data, by = c(survey_access_key = "surveykey"))
  } else {
    survey_data <- mergeELicSurveyData(survey_data, elic_data)
  }

  result_doc <- createWorkbook()

  addXlWorksheet(survey_data, result_doc, "Survey Export")
  addXlWorksheet(getLogMessages(), result_doc, "Log")

  export_filename <- fs::path(
    config$survey_data_path,
    glue("{month_name}_survey_export_{getTimeStampText()}.xlsx")
  )

  saveWorkbook(result_doc, file = export_filename, overwrite = FALSE)

  return(export_filename)
}

#' Remove Invalid Fishing Date Records
#'
#' Removes survey records where the reported fishing date falls outside
#' the licence validity period, according to the survey methodology.
#'
#' For the Pre/Post methodology, fishing dates are validated for all term
#' licences and annual Post licences. Annual Pre licences are exempt
#' from fishing date validation.
#'
#' For the instantaneous methodology, fishing dates are validated only
#' for term licences.
#'
#' Fishing dates equal to the licence start or end date are considered
#' valid. Records with missing fishing dates, missing licence validity
#' dates, or undetermined validation eligibility are retained.
#'
#' The function assumes that survey records have already been matched
#' with licence information and filtered to eligible survey responses.
#'
#' @param survey_data A data frame containing survey records matched
#'   with licence information. Required columns are \code{datefished},
#'   \code{start_date}, \code{end_date}, and \code{licence_type}.
#'   The Pre/Post methodology additionally requires \code{draw_type}.
#'   Date columns must be of class \code{Date}.
#' @param methodology Character string specifying the survey methodology.
#'   Either \code{"prepost"} or \code{"instantaneous"}.
#'
#' @return A data frame with invalid fishing date records removed.
#'   All original columns are retained. The number of removed records
#'   is recorded in the analysis log.
#'
#' @keywords internal
removeInvalidFishingDates <- function(
  survey_data,
  methodology = c("prepost", "instantaneous")
) {
  methodology <- match.arg(methodology)

  required_cols <- c(
    "datefished",
    "start_date",
    "end_date",
    "licence_type"
  )

  if (methodology == "prepost") {
    required_cols <- c(required_cols, "draw_type")
  }

  missing_cols <- setdiff(
    required_cols,
    names(survey_data)
  )

  if (length(missing_cols) > 0) {
    stop(
      "Missing columns for fishing date validation: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  validate_licence <-
    survey_data$licence_type %in% LicTypeTerm

  if (methodology == "prepost") {
    validate_licence <-
      validate_licence |
      (survey_data$licence_type == LicTypeAnnual &
        survey_data$draw_type == DrawTypePost)
  }

  invalid_date <-
    validate_licence &
    !is.na(survey_data$datefished) &
    !is.na(survey_data$start_date) &
    !is.na(survey_data$end_date) &
    (survey_data$datefished < survey_data$start_date |
      survey_data$datefished > survey_data$end_date)

  invalid_date <- dplyr::coalesce(
    invalid_date,
    FALSE
  )

  invalid_records <- survey_data[invalid_date, ]

  addLogMessages(
    "Invalid fishing date records removed: {nrow(invalid_records)}"
  )

  return(survey_data[!invalid_date, ])
}
