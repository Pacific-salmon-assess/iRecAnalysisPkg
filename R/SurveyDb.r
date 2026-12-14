LicenceMonthStart <- 4 #licences start April 1st

AgeCatJuvenile <- "Juvenile (under 16 years)"
AgeCatAdult <- "Adult (16-64)"
AgeCatSenior <- "Senior (65+)"
AgeCatAdultSenior <- "All Ages above 15 (Pacific)"
AgeCatValid <- c(AgeCatJuvenile, AgeCatAdult, AgeCatSenior, AgeCatAdultSenior)

ResStatusRes <- "Resident"
ResStatusNon <- "Non-Resident"
ResStatusValid <- c(ResStatusRes, ResStatusNon)

LicTypeAnnual <- "Annual"
LicType5Day <- "5 Days"
LicType3Day <- "3 Days"
LicType1Day <- "1 Day"
LicTypeTerm <- c(LicType5Day, LicType3Day, LicType1Day)
LicTypeValid <- c(LicTypeAnnual, LicTypeTerm)

PeriodTypeMonthlyId <- 1
PeriodTypeAnnualId <- 2
PeriodTypeValidId <- c(PeriodTypeMonthlyId, PeriodTypeAnnualId)

DrawTypePost <- "Post"
DrawTypePre <- "Pre"
DrawTypeUnspec <- "Unspecified"

PraStartDate <- as.Date("2015-07-01")

PraDidNotFish <- 1 # "Did not fish in the month"
PraDidFish <- 2 # "Fished in the month"
PraDidFishValid <- c(PraDidNotFish, PraDidFish)

PraCompleteSurvey <- "Complete"
PraIncompleteSurvey <- "Incomplete"
PraCompleteSurveyValid <- c(PraCompleteSurvey, PraIncompleteSurvey)

#' Load Exclude File
#'
#' Read in the exclude csv file of licence IDs or Survey Keys that are to be
#' excluded from iRec Survey
#'
#' @param exclude_file_name File name of excluded licences or survey access code
#'
#' @return A data frame of licence_id or survey_access_key to exclude
#'
loadExcludeFile <- function(exclude_file_name = NA) {
  key_col_names <- c("licence_id", "survey_access_key")

  if (length(exclude_file_name) == 0 || is.null(exclude_file_name)) {
    return(NULL)
  }
  if (is.na(exclude_file_name)) {
    return(NULL)
  }

  if (fs::file_exists(exclude_file_name) == FALSE) {
    addLogMessages(
      "WARNING - exclude file '{exclude_file_name}' does not exist"
    )
    return(NULL)
  }

  exclude_df <- read_csv(exclude_file_name)
  if ("licence.id" %in% names(exclude_df)) {
    exclude_df %<>%
      rename(licence_id = licence.id)
  }

  found_key_col <-
    names(exclude_df) %>%
    dplyr::intersect(key_col_names)

  if (length(found_key_col) == 0) {
    key_col_txt <-
      stop(glue(
        "No ",
        str_c("\"", key_col_names, "\"", collapse = " or "),
        " columns identified in the exclude file"
      ))
  }

  return(exclude_df)
}

#' Get Licence Year Start
#'
#' Helper method to get the starting date for the a licence year, inferred from provided date.
#'
#' @param survey_start_date Date a survey is carried out for.
#'
#' @return A start date for the licence year that the survey_start_date falls within
#'
getLicenceYearStart <- function(survey_start_date) {
  year_range <- getSurveyYears(survey_start_date)
  lubridate::as_date(paste0(year_range[1], "-", LicenceMonthStart, "-01"))
}

#' Get Licence Year Start Date
#'
#' Helper method to get the starting date for the a licence year,
#' inferred from provided licence year end date.
#'
#' @param lic_end_date Date a licence year ends
#'
#' @return Start date for the licence year
#'
#' @importFrom lubridate years days
#'
getLicYearStartDate <- function(lic_end_date) {
  lic_start_date <- lic_end_date - lubridate::years(1) + lubridate::days(1)
  return(lic_start_date)
}

#' Get Survey Years
#'
#' Helper method to get the start and end year of the current licence year based on a survey.start.date
#'
#' @param survey_start_date Date a survey is carried out for
#'
#' @return A vector with two elements - e.g  c(Start Year, End Year)
#'
getSurveyYears <- function(survey_start_date) {
  month <- as.integer(format(survey_start_date, "%m"))
  year <- as.integer(format(survey_start_date, "%Y"))

  #year_range <- c()
  #The licence year starts on April 1 of each year, so if after March then the licence year runs into the next year
  if (month >= LicenceMonthStart) {
    year_range <- c(year, year + 1L)
  } else {
    year_range <- c(year - 1L, year)
  }
  #return(year_range)
}

#' LOad Survey Results
#'
#' Load Survey Results from either EKOS or PRA into a common format.
#'
#' @param survey_result_filename Survey result file name
#' @param survey_start_date Survey start data
#' @param exclude_lic_filename Exclusion licence file name
#' @param survey_adj_filename Survey adjustment file name (no adjustment applied if file name is excluded)
#'
#' @return A data frame with survey results with common stratification columns in common format
#'
#' @importFrom dplyr as_tibble if_else sym pull bind_rows filter
#' @importFrom stringr str_length str_to_lower str_sub
#' @importFrom glue glue
#'
loadSurveyResults <- function(
  survey_result_filename,
  survey_start_date,
  exclude_lic_filename,
  survey_adj_filename
) {
  exclude_id <- c()

  exclude_lic <- loadExcludeFile(exclude_lic_filename)
  if (!is.null(exclude_lic) && nrow(exclude_lic) > 0) {
    if ("licence_id" %in% colnames(exclude_lic)) {
      exclude_id <- pull(exclude_lic, licence_id)
    } else {
      exclude_id <- pull(exclude_lic, survey_access_key)
    }
  }

  if (survey_start_date < PraStartDate) {
    survey_results <-
      loadEkosSurveyResults(survey_result_filename, exclude_id)
  } else {
    survey_results <-
      loadPraSurveyResults(survey_result_filename, exclude_id)
  }

  id_col_name <-
    if_else(
      "surveykey" %in% colnames(survey_results),
      "surveykey",
      "licence_id"
    ) %>%
    sym()

  if (!is.null(survey_adj_filename)) {
    if (
      !is.na(survey_adj_filename) &
        str_length(survey_adj_filename) > 0
    ) {
      if (!file_exists(survey_adj_filename)) {
        addLogMessages(
          "WARNING-The specified adjustment file does not exist: {survey_adj_filename}"
        )
      } else {
        #Adjustments provided
        adjust <- loadSurveyAdjustments(survey_adj_filename)

        if (survey_start_date >= PraStartDate) {
          survey_raw <- haven::read_spss(survey_result_filename)

          # Convert fishing date before matching records
          adjust$datefished <- parseDate(adjust$datefished)

          # Restore missing spatial and Halibut length fields
          adjust <- restoreAdjustmentFields(adjust, survey_raw)
        }

        # Convert column types after restoring missing fields
        # Prepare historical EKOS adjustments
        if (survey_start_date < PraStartDate) {
          adjust <- prepareEkosAdjustments(
            adjust,
            survey_results
          )
        }

        adjust <- convertColTypes(adjust, survey_results)

        adjust_lic_ids <-
          adjust %>%
          pull(!!id_col_name) %>%
          unique()

        survey_results <-
          survey_results %>%
          filter(!!id_col_name %notin% adjust_lic_ids) %>%
          bind_rows(adjust)
      }
    }
  }

  # Standardise historical EKOS area and fishing method labels
  if (survey_start_date < PraStartDate) {
    survey_results <- survey_results |>
      mutate(
        area = recodeAreaToCode(area),
        method = recodeMethodToCode(method)
      )
  }

  return(survey_results)
}

#' Load EKOS Survey Results
#'
#' Load survey results from a EKOS survey file format
#'
#' @param ekos_filename File name of the Ekos survey results
#' @param exclude_lic_id A vector licences IDs to exclude from the results
#'
#' @return The survey results loaded from an Ekos file.
#'
#' @importFrom haven read_spss
#' @importFrom stringr str_trim
#' @importFrom dplyr mutate_all inner_join vars
#'
loadEkosSurveyResults <- function(ekos_filename, exclude_lic_id) {
  #The number below identifies the maximum total proportion that does not have a Licence ID in the results
  # For example, 0.01 means that if more then 1% of ekos records is missing licence IDs then throw an error.
  max_prop_miss_id <- 0.01

  #Ekos file name is in SPSS format.
  ekos_data <-
    read_spss(ekos_filename) %>%
    as_tibble()

  total_ekos_rows <- nrow(ekos_data)
  if (total_ekos_rows == 0) {
    stop(
      "The Ekos file has no responses, please check the file and contact Ekos for an upated file."
    )
  }

  #remove results that do not have a licence ID, these seem like dumby responses
  ekos_data <-
    ekos_data %>%
    filter(!is.na(Licence_ID))

  if (total_ekos_rows > nrow(ekos_data)) {
    addLogMessages(
      "{total_ekos_rows - nrow(ekos_data)} Ekos result records are missing ",
      "licence IDs"
    )

    if (
      (total_ekos_rows - nrow(ekos_data)) > (total_ekos_rows * max_prop_miss_id)
    ) {
      stop(glue(
        "More then {format(max_prop_miss_id * 100.0, 3)}% ",
        "of {total_ekos_rows} Ekos result records are missing licence IDs"
      ))
    }
  }

  ekos_data <-
    ekos_data %>%
    mutate(
      Licence_ID = trimws(Licence_ID),
      DNF_1 = !is.na(DNF_1),
      First_name = trimws(First_name),
      Last_name = trimws(Last_name),
      AMAIL = trimws(AMAIL),
      REPDAY = as.integer(REPDAY - 1000),
      REPYEAR = as.integer(REPYEAR)
    ) %>%
    rename(
      did_not_fish = DNF_1,
      licence_id = Licence_ID,
      first_name = First_name,
      last_name = Last_name,
      email = AMAIL,
      area = REPZONE,
      method = REPMETHOD,
      year = REPYEAR,
      month = REPMONTH,
      day = REPDAY,
      effort_days = COMPLETE
    ) %>%
    mutate_at(vars(area, method, month), labelText)

  if (!is.null(exclude_lic_id) && length(exclude_lic_id) > 0) {
    ekos_data <-
      ekos_data %>%
      filter(licence_id %notin% exclude_lic_id)
    if (total_ekos_rows > nrow(ekos_data)) {
      addLogMessages(
        "Based on excluded licence IDs, {total_ekos_rows - nrow(ekos_data)}",
        " Ekos result records were exclude from analysis."
      )
    }
  } else {
    addLogMessages("WARNING - no licences were excluded from the EKOS results")
  }

  complete_surveys <-
    ekos_data %>%
    filter(effort_days == 1 | did_not_fish == TRUE)

  addLogMessages(
    "Total number of incomplete survey responses: ",
    "{nrow(ekos_data) - nrow(complete_surveys)}"
  )

  ekos_data <-
    complete_surveys %>%
    mutate(effort_days = if_else(did_not_fish == 1, 0, effort_days))

  if ("QLODGE" %in% names(ekos_data)) {
    ekos_data <-
      ekos_data %>%
      rename(lodge = QLODGE, guided = QGUIDE)

    ekos_last_catch_col <- which(names(ekos_data) == "REVIEW") - 1
    ekos_data_catch <- ekos_data[, c(13, 16:ekos_last_catch_col)]

    later_col <- which(names(ekos_data) %in% c("effort_days", "did_not_fish"))
    ekos_data_strata <- ekos_data[, c(3:11, 14:15, later_col)]

    ekos_data_strata <-
      ekos_data_strata %>%
      mutate(
        lodge = coalesce(as.character(lodge), UnspecifiedText),
        guided = coalesce(as.character(guided), UnspecifiedText)
      )
  } else {
    #Past ekos result files do not have the QLODGE or QGUIDE columns
    ekos_data_catch <- ekos_data[, 13:338]
    ekos_data_strata <-
      ekos_data[, c(3:11, 341:342)] %>%
      mutate(lodge = UnspecifiedText, guided = UnspecifiedText)
  }

  #ensure the order of the strata columns, important for column indexing later.
  ekos_data_strata <-
    ekos_data_strata %>%
    select(
      licence_id,
      first_name,
      last_name,
      email,
      area,
      method,
      year,
      month,
      day,
      guided,
      lodge,
      did_not_fish,
      effort_days
    )

  #extracting all of the columns in the df starting with A
  ekos_data_catch <- ekos_data_catch[,
    str_sub(colnames(ekos_data_catch), 1, 1) == "A"
  ]
  #Remove the leading "A" from from the catch data fields
  colnames(ekos_data_catch) <-
    str_sub(colnames(ekos_data_catch), 2) %>%
    str_to_lower()

  ekos_data_catch <-
    ekos_data_catch %>%
    mutate_all(coalesce, 0)

  ekos_data <-
    bind_cols(ekos_data_strata, ekos_data_catch) %>%
    rename(juv_effort_days = juvepres) %>%
    mutate(
      datefished = lubridate::make_date(
        year = year,
        month = match(month, month.name),
        day = day
      )
    )

  n_missing_fishing_dates <- sum(
    ekos_data$did_not_fish %in% FALSE & is.na(ekos_data$datefished)
  )

  addLogMessages(
    "Fishing records with missing or invalid calendar dates: {n_missing_fishing_dates}"
  )

  return(ekos_data)
}

#' Load PRA Survey Results
#'
#' Loads the survey results from PRA and merging the data into common format
#' for analysis
#'
#' @param survey_result_filename The file name that the PRA survey results saved too
#' @param exclude_id A vector licence_id(s) or survey_access_key(s) that should have their survey results
#'                excluded from analysis
#' @param strata_col_names Strata and analysis columns to preserve in loaded file
#'
#' @return A tibble with the survey results
#'
#' @importFrom haven zap_labels as_factor is.labelled
#' @importFrom dplyr everything mutate_if
#' @importFrom haven read_spss
#' @importFrom stringr str_replace_all
#'
loadPraSurveyResults <- function(
  survey_result_filename,
  exclude_id,
  strata_col_names
) {
  #  This commented code is another approach to loading SPSS
  #   survey.importer <- spss.system.file(survey.result.filename)
  #   survey.data <- as.data.set(survey.importer)
  #
  #   strata.names <- names(survey.data)[c(1:6, 11:12, 14:15)]
  #   catch.names <- names(survey.data)[c(13, 16:161)]
  #
  #   strata.data <- subset(survey.data, select=c(1:6, 11:12, 14:15))
  #
  #   catch.data <- data.frame(as.integer(survey.data[[catch.names[1]]]))
  #   for (col.idx in 2:length(catch.names)) {
  #     catch.data <- cbind(catch.data, as.integer(survey.data[[catch.names[col.idx]]]))
  #   }
  #   names(catch.data) <- catch.names
  #
  #   survey.result <- data.frame(strata.data, catch.data)

  #After some trial and error, the below "read_spss" function from
  survey_result <-
    read_spss(survey_result_filename) %>%
    as_tibble() %>%
    select_all(tolower)

  survey_result_spp <-
    survey_result %>%
    select()

  strata_col_names <-
    c(
      "licence_id",
      "surveykey",
      "first_name",
      "last_name",
      "email",
      "didnotfish",
      "completesurvey",
      "datefished",
      "area",
      "method",
      "fishedfromlodge",
      "fishedwithguide",
      "totaljuveniles",
      "checkprawns",
      "checkcrabs",
      "checkcrabsprawns"
    ) %>%
    intersect(colnames(survey_result))

  # survey_result <-
  #   survey_result %>%
  #   select(strata_col_names, getCatchColNames(survey_result))

  # Identify all available Halibut length fields
  halibut_length_cols <- grep(
    "^halibutlength\\.[0-9]+$",
    names(survey_result),
    value = TRUE
  )

  # Retain survey strata, catch and Halibut length fields
  survey_result <- survey_result |>
    select(
      all_of(strata_col_names),
      all_of(getCatchColNames(survey_result)),
      all_of(halibut_length_cols)
    )

  #The number below identifies the maximum total proportion that does not have a Licence ID in the results
  # For example, 0.01 means that if more then 1% of PRA records is missing licence IDs then throw an error.
  max.prop.miss.id <- 0.01

  total_rows <- nrow(survey_result)
  if (total_rows == 0) {
    stop(
      "The PRA file has no responses, please check the file and contact PRA for an upated file."
    )
  }

  key_id <- ""
  if ("licence_id" %in% names(survey_result)) {
    key_id <- "licence_id"
    survey_result <-
      survey_result %>%
      mutate(licence_id = str_trim(str_replace_all(licence_id, "[.]", "")))
  } else if ("surveykey" %in% names(survey_result)) {
    key_id <- "surveykey"
  } else {
    stop("No key column found in survey results!")
  }
  key_id <- sym(key_id)

  #remove results that do not have a licence ID or survey keys, these seem like dumby responses
  survey_result <-
    survey_result %>%
    filter(!is.na(!!key_id)) %>%
    mutate_at(vars(!!key_id), str_trim)

  survey_result <-
    survey_result %>%
    mutate(area = str_trim(area), method = str_trim(method)) %>%
    mutate(
      area = if_else(str_length(area) == 0, NA_character_, area),
      method = if_else(str_length(method) == 0, NA_character_, method),
      didnotfish = validateValueDomain(didnotfish, PraDidFishValid)
    )

  if (total_rows > nrow(survey_result)) {
    addLogMessages(
      "{total_rows - nrow(survey_result)} PRA result records are missing licence IDs or survey keys"
    )
    if ((total_rows - nrow(survey_result)) > (total_rows * max.prop.miss.id)) {
      stop(sprintf(
        "More then %.3f%% of %d PRA result records are missing licence IDs or survey keys\n",
        max.prop.miss.id * 100.0,
        total_rows
      ))
    }
  }

  #The effort days for each row is 1 if they actual fished (!DidNotFish)
  survey_result <-
    survey_result %>%
    mutate(didnotfish = if_else(didnotfish == PraDidNotFish, TRUE, FALSE)) %>%
    mutate(effort_days = if_else(didnotfish, 0L, 1L)) %>%
    rename(did_not_fish = didnotfish)

  if (!is.null(exclude_id) && any(!is.na(exclude_id))) {
    pre.exclude.total.rows <- nrow(survey_result)

    survey_result <-
      survey_result %>%
      filter(!!key_id %notin% exclude_id)

    if (pre.exclude.total.rows > nrow(survey_result)) {
      addLogMessages(
        "Based on excluded licence IDs/access keys, ",
        "{pre.exclude.total.rows - nrow(survey_result)} PRA result records were exclude from analysis.\n"
      )
    }
  } else {
    addLogMessages(
      "WARNING - no licences were identified for exclusion from the PRA results"
    )
  }

  #make sure the licence ID is character as the licence file is loaded with character licence ID
  if ("licence_id" %in% colnames(survey_result)) {
    if (is.character(survey_result$licence_id) == FALSE) {
      survey_result <-
        survey_result %>%
        mutate(licence_id = as.character(licence_id))
    }
  }

  survey_result <-
    survey_result %>%
    mutate(
      completesurvey = validateValueDomain(
        str_trim(completesurvey),
        PraCompleteSurveyValid
      )
    ) %>%
    mutate(completesurvey = completesurvey == PraCompleteSurvey)

  incomplete_total <-
    survey_result %>%
    filter(completesurvey == FALSE) %>%
    count() %>%
    pull()

  addLogMessages(
    "Total number of incomplete survey responses: {incomplete_total}\n"
  )

  #Reuse the Complete Survey column to use as effort days value
  survey_result <-
    survey_result %>%
    filter(completesurvey == TRUE) %>%
    rename(
      lodge = fishedfromlodge,
      guided = fishedwithguide,
      juv_effort_days = totaljuveniles
    ) %>%
    select(-completesurvey)

  strata_col_names <-
    c(
      "licence_id",
      "surveykey",
      "first_name",
      "last_name",
      "email",
      "did_not_fish",
      "datefished",
      "area",
      "method",
      "lodge",
      "guided",
      "checkcrabs",
      "checkprawns",
      "checkcrabsprawns"
    ) %>%
    intersect(colnames(survey_result))

  #Catch columns are all columns that are not stratafication fields
  #The "select(effort_days, everything())" moves the effort_days column to the first column
  survey_result_catch <-
    survey_result %>%
    select(getCatchColNames(survey_result)) %>%
    select(effort_days, everything()) %>%
    mutate_if(is.integer, coalesce, 0L) %>% #autofill all the empty catch cells with zero
    mutate_if(is.double, coalesce, 0)

  factor_to_char_col <-
    c("lodge", "guided", "checkcrabs", "checkprawns", "checkcrabsprawns") %>%
    base::intersect(colnames(survey_result))

  survey_result_strata <-
    survey_result %>%
    select(strata_col_names) %>%
    mutate_at(factor_to_char_col, ~ coalesce(labelText(.), UnspecifiedText))

  if ("checkcrabsprawns" %in% factor_to_char_col) {
    survey_result_strata <-
      survey_result_strata %>%
      mutate(
        checkcrabsprawns = str_replace_all(checkcrabsprawns, "rrawn", "prawn")
      )
  }

  #ensure the order of the strata columns, important for column indexing later.
  # survey_result <-
  #   survey_result_strata %>%
  #   bind_cols(survey_result_catch) %>%
  #   mutate_if(is.labelled, zap_labels)

  # Retain Halibut lengths without replacing missing values
  survey_result_halibut <- survey_result |>
    select(all_of(halibut_length_cols)) |>
    mutate(across(everything(), as.character))

  # Combine survey strata, catch and Halibut length data
  survey_result <- survey_result_strata |>
    bind_cols(survey_result_catch) |>
    bind_cols(survey_result_halibut) |>
    mutate_if(is.labelled, zap_labels)

  return(survey_result)
}


#' Load Survey Adjustments
#'
#' Loads and validates the survey adjustment file
#'
#' @param survey_adj_filename CSV file name of survey adjustments
#'
#' @return A tibble of updated survey data to replace original survey results
#'
#' @importFrom dplyr distinct count starts_with
#' @importFrom readr read_csv cols
#'
loadSurveyAdjustments <- function(survey_adj_filename) {
  adj_data <-
    read_csv(survey_adj_filename, col_types = cols(.default = "c")) %>%
    mutate(did_not_fish = str_to_lower(did_not_fish)) %>%
    mutate(
      did_not_fish = case_when(
        "yes" == did_not_fish ~ TRUE,
        "no" == did_not_fish ~ FALSE,
        TRUE ~ NA
      )
    ) %>%
    select_all(str_to_lower) %>%
    select(-starts_with("...")) #Remove empty columns in adj file

  id_col_name <-
    if_else("surveykey" %in% colnames(adj_data), "surveykey", "licence_id") %>%
    sym()
  #Identify if and licence IDs have mixed fishing/did not fish records
  mix_dnf <-
    adj_data %>%
    distinct(!!id_col_name, did_not_fish) %>%
    count(!!id_col_name) %>%
    filter(n > 1)

  if (nrow(mix_dnf) > 0) {
    mix_dnf_lic_text <-
      pull(mix_dnf, !!id_col_name) %>%
      paste0(collapse = ",")

    error_msg <- glue(
      "Can not load survey adjustment file because the following licence IDs have a mix of fishing and did not fish:\n",
      mix_dnf_lic_text,
      "\n"
    )
    stop(error_msg)
  }

  catch_col_names <- getCatchColNames(adj_data)

  mix_na <-
    adj_data %>%
    group_by(!!id_col_name) %>%
    summarize_at(catch_col_names, function(.) {
      all(is.na(.)) | all(!is.na(.))
    }) %>%
    ungroup() %>%
    gather(col_name, status, -!!id_col_name) %>%
    filter(status == FALSE) %>%
    select(-status)

  if (nrow(mix_na) > 0) {
    mix_na_lic_text <- str_c(
      pull(mix_na, !!id_col_name),
      pull(mix_na, col_name),
      sep = ",",
      collapse = "\n"
    )
    error_msg <- glue(
      "Can not load survey adjustment file because the following licence IDs have a mix of NA and values for particular catch columns:\n{mix_na_lic_text}\n"
    )
    stop(error_msg)
  }

  return(adj_data)
}

#' Subset Licences
#'
#' Limit licences to those eligible for a survey
#'
#' @param licence_df A data frame of all licences
#' @param start_survey_date start date of the survey (used to limit terms)
#' @param end_survey_date The date licence records are cut off at, this date
#'   will be used to exclude licence records that start after this date.
#'
#' @return A data frame with the licence records limited to those aligning with a survey
#'
subsetLicences <- function(licence_df, start_survey_date, end_survey_date) {
  #Remove licences that start on a date after the provided cutoff date.
  licence_df <-
    licence_df %>%
    filter(start_date <= end_survey_date)

  #Remove annual licences issued on the survey end date. Annual licences good for only 1 day in the survey period are excluded.
  annual_licence_df <-
    licence_df %>%
    filter(licence_type == LicTypeAnnual & start_date < end_survey_date)

  # With Instantaneous Licence Selection, term licences are limited to the month
  # that the majority of days occur.  So a licence that starts July 29th will have
  # 3 days in July and 2 days in August.  Because most of the days are in July, the
  # licence is valid for July only for the purposes of analyzing instantaneous licence
  # selection results.
  if (year(getLicenceYearStart(start_survey_date)) >= InstLicYearStart) {
    #the term licence mid point halfway between start and end date must be between survey dates
    term_licence_df <-
      licence_df %>%
      mutate(mid_date = start_date + trunc((end_date - start_date) / 2L)) %>%
      filter(
        licence_type %in% LicTypeTerm,
        mid_date >= start_survey_date,
        mid_date <= end_survey_date
      ) %>%
      mutate(mid_date = NULL)
  } else {
    term_licence_df <-
      licence_df %>%
      filter(licence_type %in% LicTypeTerm)
  }

  licence_df <-
    annual_licence_df %>%
    bind_rows(term_licence_df)

  return(licence_df)
}

#' Load Vendor Sales
#'
#' Loads the full set of vendor sales totals by month and licence categories (e.g. annual/term).
#'	Based on the survey month and the annual licence expire date, the months total sales are summarized into
#'   those that occurred before the month and in the month.
#'
#' @param vendor_sales_filename The file name that has vendors sales by month for all 12 months of the licence year.
#' @param survey_month The month name of the current month that is being analyzed
#' @param annual_expire_date The end date of the current annual licence year.
#'
#' @return A data frame with the vendor sales summarized to the licence types for before- and in-month sales.
#'
#' @importFrom dplyr contains n_distinct bind_cols rename
#'
loadVendorSalesData <- function(
  vendor_sales_filename,
  survey_month,
  annual_expire_date
) {
  if (survey_month %notin% month.name) {
    stop(glue(
      "Invalid survey month {survey.month} provided for loading the vendor sales file."
    ))
  }

  survey_month_id <- which(month.name == survey_month)

  if (length(vendor_sales_filename) == 0) {
    stop(glue(
      "No vendor sales filename defined in the year configuration file."
    ))
  }

  if (fs::file_exists(vendor_sales_filename) == FALSE) {
    stop(glue("A vendor sale file '{vendor_sales_filename}' must exist"))
  }

  vendor_data <-
    read_csv(vendor_sales_filename) %>%
    rename(
      resident_status = resident.status,
      licence_type = licence.type,
      age_category = age.category
    )

  validateValueDomain(
    vendor_data$resident_status,
    ResStatusValid,
    "The following resident status values in the vendor sales file are invalid:\n\n%s\n\n"
  )

  validateValueDomain(
    vendor_data$licence_type,
    LicTypeValid,
    "The following licence types in the vendor sales file are invalid:\n\n%s\n\n"
  )

  validateValueDomain(
    vendor_data$age_category,
    AgeCatValid,
    "The following age categories in the vendor sales file are invalid:\n\n%s\n\n"
  )

  vendor_months <- names(vendor_data)[4:ncol(vendor_data)]
  validateValueDomain(
    vendor_months,
    month.name,
    "The following month columns in the vendor sales file are invalid:\n\n%s\n\n"
  )

  if (n_distinct(vendor_months) != 12) {
    stop("All 12 months must be provided in the vendor sales file.")
  }

  start_month_id <- as.integer(format(annual_expire_date, "%m")) + 1
  if (survey_month_id == start_month_id) {
    #if this is the first month of the licence year, there are no before months, so pad with zeros
    before_month_total <- rep(0, nrow(vendor_data))
  } else {
    #organize months into the sequence for licence year
    annual_months <- c(
      month.name[start_month_id:12],
      month.name[1:start_month_id - 1]
    )
    #subset months to those that are before the current month
    before_months <- annual_months[1:which(survey_month == annual_months) - 1]

    before_month_values <- vendor_data[, names(vendor_data) %in% before_months]
    before_month_total <- 0
    if (is.vector(before_month_values)) {
      before_month_total <- sum(before_month_values, na.rm = TRUE)
    } else {
      before_month_total <- rowSums(before_month_values, na.rm = TRUE, dims = 1)
    }
  }

  month_total <-
    vendor_data %>%
    select(contains(survey_month))

  colnames(month_total) <- "month_total"

  if (
    sum(month_total, na.rm = TRUE) == 0 &&
      as.integer(format(annual_expire_date, "%Y")) < 2015
  ) {
    stop(
      "No vendor sales provided for the survey month.  You must provide vendor sales for the month to analyze survey results."
    )
  }

  vendor_summary <-
    vendor_data %>%
    select(resident_status, licence_type, age_category) %>%
    mutate(before_month_total = before_month_total) %>%
    bind_cols(month_total)

  return(vendor_summary)
}

#' Load Licence File
#'
#' Based on the licence start year, this function reads the appropriate licence file
#' format
#'
#' @param licence_filename File name that licence records are saved in CSV format
#' @param lic_start_date Licence year start date
#' @param lic_end_date Licence year end date
#'
#' @return A data frame with the licence records
#'
#' @importFrom dplyr select_all select mutate mutate_at tally pull case_when count
#' @importFrom magrittr %<>%
#' @importFrom readr read_csv
#' @importFrom lubridate dmy
#' @importFrom stringr str_sub
#'
loadLicenceFile <- function(licence_filename, lic_start_date, lic_end_date) {
  elic_data <-
    loadNrlsLicenceFile(licence_filename, lic_start_date, lic_end_date)

  return(elic_data)
}


#' Restore Additional Adjustment Fields
#'
#' Recover missing spatial coordinates and Halibut lengths from
#' the original survey data while preserving existing adjustment values.
#'
#' Records are matched by survey key, fishing date, area and method.
#' Existing non-missing adjustment values, including zeros, take priority.
#'
#' @param adjust A data frame containing survey adjustments.
#' @param survey_raw A data frame containing original survey responses.
#' @return A data frame containing the updated survey adjustments.
#'
restoreAdjustmentFields <- function(adjust, survey_raw) {
  if (is.null(adjust) || nrow(adjust) == 0L) {
    return(adjust)
  }

  survey_raw <- dplyr::rename_with(survey_raw, tolower)

  join_cols <- c("surveykey", "datefished", "area", "method")

  extra_cols <- grep(
    "latitude|longitude|^halibutlength",
    names(survey_raw),
    value = TRUE
  )

  # No additional fields available in the original survey
  if (length(extra_cols) == 0L) {
    return(adjust)
  }

  # Check that matching columns are available
  if (
    !all(join_cols %in% names(survey_raw)) ||
      !all(join_cols %in% names(adjust))
  ) {
    addLogMessages(
      "WARNING: Cannot restore additional adjustment fields: missing matching columns."
    )

    return(adjust)
  }

  extra_data <- survey_raw |>
    dplyr::select(dplyr::all_of(c(join_cols, extra_cols))) |>
    dplyr::mutate(datefished = as.Date(datefished)) |>
    dplyr::semi_join(
      adjust,
      by = join_cols,
      na_matches = "never"
    )

  adjust <- adjust |>
    dplyr::left_join(
      extra_data |>
        dplyr::rename_with(
          ~ paste0(.x, "_raw"),
          dplyr::all_of(extra_cols)
        ),
      by = join_cols,
      relationship = "many-to-one",
      na_matches = "never"
    )

  for (col in extra_cols) {
    raw_col <- paste0(col, "_raw")

    if (col %in% names(adjust)) {
      adjust[[col]] <- dplyr::coalesce(
        dplyr::na_if(as.character(adjust[[col]]), ""),
        dplyr::na_if(as.character(adjust[[raw_col]]), "")
      )
    } else {
      adjust[[col]] <- adjust[[raw_col]]
    }

    adjust[[raw_col]] <- NULL
  }

  return(adjust)
}


#' Prepare Halibut Length Data
#'
#' Prepare activity-level Halibut catch and length records
#' from survey data after exclusions and adjustments.
#'
#' @param survey_data Processed survey data with licence information.
#' @param survey_start_date Start date of the survey reporting month.
#' @return A data frame containing Halibut catch and length records.
#' @noRd
prepareHalibutLengths <- function(survey_data, survey_start_date) {
  length_cols <- grep(
    "^halibutlength\\.[0-9]+$",
    names(survey_data),
    value = TRUE
  )

  if (length(length_cols) == 0L) {
    return(NULL)
  }

  # Order length columns numerically
  length_cols <- length_cols[
    order(as.integer(sub("^halibutlength\\.", "", length_cols)))
  ]

  # Determine fishing season and survey type
  fishing_season <- paste(
    getSurveyYears(survey_start_date),
    collapse = "-"
  )

  survey_type <- paste(
    "iREC",
    format(survey_start_date, "%B %Y")
  )

  # Standardize missing lengths
  halibut_data <- survey_data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(length_cols),
        ~ dplyr::na_if(trimws(as.character(.x)), "")
      )
    ) |>
    dplyr::mutate(
      has_halibut_catch = dplyr::coalesce(halibut_halibut_kept, 0) > 0 |
        dplyr::coalesce(halibut_halibut_rele, 0) > 0,
      has_halibut_length = dplyr::if_any(
        dplyr::all_of(length_cols),
        ~ !is.na(.x)
      )
    ) |>
    dplyr::filter(
      has_halibut_catch | has_halibut_length
    )

  # Identify positive lengths without Halibut catch
  length_issues <- halibut_data |>
    dplyr::filter(
      !has_halibut_catch,
      dplyr::if_any(
        dplyr::all_of(length_cols),
        ~ dplyr::coalesce(
          suppressWarnings(as.numeric(.x)),
          0
        ) >
          0
      )
    )

  if (nrow(length_issues) > 0L) {
    addLogMessages(
      "WARNING: {nrow(length_issues)} fishing activities have Halibut lengths but no Halibut catch."
    )

    for (i in seq_len(nrow(length_issues))) {
      addLogMessages(
        "Halibut length inconsistency: surveykey {length_issues$surveykey[i]}, date {length_issues$datefished[i]}, area {length_issues$area[i]}, method {length_issues$method[i]}."
      )
    }
  }

  # Prepare output fields
  halibut_data <- halibut_data |>
    dplyr::transmute(
      FISHING_SEASON = fishing_season,
      TYPE = survey_type,
      SURVEYKEY = surveykey,
      LIC_TYPE_CAT_CODE = lic_type_cat_code,
      DATEFISHED = datefished,
      YEAR = lubridate::year(datefished),
      MONTH = lubridate::month(datefished),
      DAY = lubridate::day(datefished),
      AREA = area,
      METHOD = method,
      TOTALJUVENILES = juv_effort_days,
      FISHEDFROMLODGE = dplyr::case_when(
        lodge == "Yes" ~ 1L,
        lodge == "No" ~ 2L,
        TRUE ~ NA_integer_
      ),
      FISHEDWITHGUIDE = dplyr::case_when(
        guided == "Yes" ~ 1L,
        guided == "No" ~ 2L,
        TRUE ~ NA_integer_
      ),
      HALIBUT_HALIBUT_KEPT = halibut_halibut_kept,
      HALIBUT_HALIBUT_RELE = halibut_halibut_rele,
      dplyr::across(dplyr::all_of(length_cols))
    ) |>
    dplyr::rename_with(toupper)

  return(halibut_data)
}


#' Prepare EKOS Survey Adjustments
#'
#' Standardises historical EKOS survey adjustments to match the
#' survey results structure used by the analysis package.
#'
#' Supports both legacy adjustment files containing licence_id,
#' year, month and day, and standardised adjustment files
#' containing surveykey and datefished.
#'
#' @param adjust A data frame containing survey adjustments.
#' @param survey_results A data frame containing the original
#'   processed EKOS survey results.
#'
#' @return A data frame containing standardised survey adjustments.
#'
#' @keywords internal
prepareEkosAdjustments <- function(adjust, survey_results) {
  # Standardise the licence identifier
  if (!"licence_id" %in% names(adjust)) {
    if ("surveykey" %in% names(adjust)) {
      adjust <- adjust |>
        rename(licence_id = surveykey)
    } else {
      stop("EKOS adjustments are missing a licence identifier.")
    }
  }

  adjust <- adjust |>
    mutate(licence_id = trimws(as.character(licence_id)))

  if (any(is.na(adjust$licence_id) | adjust$licence_id == "")) {
    stop("EKOS adjustments contain missing licence IDs.")
  }

  # Standardise fishing dates
  if ("datefished" %in% names(adjust)) {
    if (!inherits(adjust$datefished, "Date")) {
      raw_dates <- trimws(as.character(adjust$datefished))

      parsed_dates <- as.Date(
        lubridate::parse_date_time(
          raw_dates,
          orders = c("ymd", "mdy"),
          quiet = TRUE,
          tz = "UTC"
        )
      )

      invalid_dates <- !is.na(raw_dates) &
        raw_dates != "" &
        is.na(parsed_dates)

      if (any(invalid_dates)) {
        stop("EKOS adjustments contain unrecognised fishing dates.")
      }

      adjust$datefished <- parsed_dates
    }

    adjust <- adjust |>
      mutate(
        year = lubridate::year(datefished),
        month = month.name[lubridate::month(datefished)],
        day = lubridate::day(datefished)
      )
  } else {
    required_date_cols <- c("year", "month", "day")

    if (!all(required_date_cols %in% names(adjust))) {
      stop("EKOS adjustments are missing required date columns.")
    }

    adjust <- adjust |>
      mutate(
        datefished = lubridate::make_date(
          year = as.integer(year),
          month = match(month, month.name),
          day = as.integer(day)
        )
      )
  }

  # Convert standardised area codes to historical area labels
  adjust <- adjust |>
    mutate(
      area = case_when(
        stringr::str_detect(area, "^A[0-9]{3}$") ~
          paste(
            "Area",
            as.integer(
              stringr::str_extract(area, "[0-9]+")
            )
          ),
        TRUE ~ area
      )
    )

  # Historical area label variants
  area_mapping <- list(
    A002W = c("Area 2 West", "Area 2W"),
    A002E = c("Area 2 East", "Area 2E"),
    A019MP = c("Area 19 Main Portion", "Area 19 (JDF)"),
    A019SI = c("Area 19 Saanich Inlet only", "Area 19 (GS)"),
    A020E = "Area 20 (East)",
    A020W = "Area 20 (West)",
    A023AI = c("Area 23 Alberni Inlet", "Area 23 (Alberni Canal)"),
    A023BS = c("Area 23 Barkley Sound", "Area 23 (Barkley)"),
    A029GS = c("Area 29 Georgia Strait", "Area 29 (Marine)"),
    A029IR = c(
      "Area 29 In River",
      "Area 29 (In River)"
    )
  )

  for (area_code in names(area_mapping)) {
    if (area_code %in% adjust$area) {
      matching_labels <- intersect(
        area_mapping[[area_code]],
        unique(survey_results$area)
      )

      if (length(matching_labels) != 1L) {
        stop(
          "Cannot determine a unique historical area label for: ",
          area_code
        )
      }

      adjust$area[which(adjust$area == area_code)] <-
        matching_labels
    }
  }

  # Convert standardised fishing method codes
  adjust <- adjust |>
    mutate(
      method = recode(
        method,
        "angleboat" = "Angling from boat",
        "angleshore" = "Angling from shore",
        "trapboat" = "Shellfish trapping by boat",
        "trapshore" = "Shellfish trapping from shore or dock",
        "beach" = "Beach digging or hand picking",
        "dive" = "Dive-based or other",
        .default = method
      )
    )

  # Check for unresolved standardised area codes
  unresolved_areas <- unique(
    adjust$area[
      which(stringr::str_detect(adjust$area, "^A[0-9]"))
    ]
  )

  if (length(unresolved_areas) > 0) {
    stop(
      "Unrecognised EKOS adjustment area codes: ",
      paste(unresolved_areas, collapse = ", ")
    )
  }

  # Check compatibility with the original survey results
  missing_cols <- setdiff(
    names(survey_results),
    names(adjust)
  )

  if (length(missing_cols) > 0) {
    stop(
      "Missing EKOS adjustment columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  # Retain the original EKOS survey schema
  adjust <- adjust |>
    select(all_of(names(survey_results)))

  # Log fishing records with missing dates
  n_missing_fishing_dates <- sum(
    adjust$did_not_fish %in% FALSE & is.na(adjust$datefished)
  )

  addLogMessages(
    "EKOS adjustment records prepared: {nrow(adjust)}"
  )

  addLogMessages(
    "Adjusted fishing records with missing dates: {n_missing_fishing_dates}"
  )

  return(adjust)
}


#' Standardise Fishing Area Codes
#'
#' Converts historical fishing area labels to standardised area codes.
#'
#' @param area Character vector of fishing area labels.
#' @return Character vector of standardised area codes.
#' @keywords internal
recodeAreaToCode <- function(area) {
  area <- trimws(as.character(area))

  dplyr::case_when(
    area %in% c("Area 19 Main Portion", "Area 19 (JDF)") ~ "A019MP",
    area %in% c("Area 19 Saanich Inlet only", "Area 19 (GS)") ~ "A019SI",
    area %in% c("Area 23 Alberni Inlet", "Area 23 (Alberni Canal)") ~ "A023AI",
    area %in% c("Area 23 Barkley Sound", "Area 23 (Barkley)") ~ "A023BS",
    area %in% c("Area 29 Georgia Strait", "Area 29 (Marine)") ~ "A029GS",
    area %in% c("Area 29 In River", "Area 29 (In River)") ~ "A029IR",
    area %in% c("Area 2 West", "Area 2W") ~ "A002W",
    area %in% c("Area 2 East", "Area 2E") ~ "A002E",
    area == "Area 20 (East)" ~ "A020E",
    area == "Area 20 (West)" ~ "A020W",
    stringr::str_detect(area, "^Area\\s+\\d+$") ~
      paste0(
        "A",
        stringr::str_pad(
          stringr::str_extract(area, "\\d+"),
          3,
          pad = "0"
        )
      ),
    TRUE ~ area
  )
}


#' Standardise Fishing Method Codes
#'
#' Converts historical fishing method labels to standardised method codes.
#'
#' @param method Character vector of fishing method labels.
#' @return Character vector of standardised method codes.
#' @keywords internal
recodeMethodToCode <- function(method) {
  method <- stringr::str_squish(as.character(method))

  dplyr::case_when(
    method == "Shellfish trapping by boat" ~ "trapboat",
    method == "Beach digging or hand picking" ~ "beach",
    method == "Angling from boat" ~ "angleboat",
    method == "Angling from shore" ~ "angleshore",
    method == "Shellfish trapping from shore or dock" ~ "trapshore",
    method == "Dive-based or other" ~ "dive",
    TRUE ~ method
  )
}
