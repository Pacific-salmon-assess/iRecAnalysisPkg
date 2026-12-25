#' Setup NRLS Database Connection
#'
#' Gets log-in information and sets up a connection to Oracle.
#'
#' @param db_user_name The user name to log into Oracle with
#' @param db_conn_text Database connection text
#' @param db_pass Password for user, if not provided with prompt user to provide
#'
#' @return An ROracle connection
#'
#' @importFrom glue glue
#' @importFrom DBI dbDriver dbGetQuery dbConnect
#' @importFrom askpass askpass
#'
setupNrlsConn <- function(db_user_name, db_conn_text, db_pass = NULL) {
  db_driver <- dbDriver("Oracle")
  print(glue("Connecting to NRLS DB: {db_conn_text}"))

  if (is.null(db_pass)) {
    db_pass <-
      askpass(glue("Enter database password for '{db_user_name}':"))
  }

  db_conn <-
    dbConnect(
      db_driver,
      username = db_user_name,
      password = db_pass,
      dbname = db_conn_text
    )

  return(db_conn)
}

#' Convert NRLS timestamps from Eastern to Pacific time
#'
#' Interprets NRLS timestamps as Eastern local time and converts
#' them to Pacific time using R's time zone database.
#' Historical and current time zone rules are applied according
#' to the installed time zone database.
#'
#' @param x A POSIXct or POSIXlt vector containing NRLS timestamps
#'   recorded in Eastern local time.
#'
#' @returns A date-time vector representing the same instants
#'   in the America/Vancouver time zone.
#'
#' @export
#'
#' @examples
#' x <- "2026-07-01 01:30:00"
#' convertNrlsToPacific(x)
#'
convertNrlsToPacific <- function(x) {
  if (!is.character(x)) {
    stop("Input must contain character timestamps.")
  }

  # NRLS stores timestamps in Eastern local time.
  # Interpret the original clock values as Eastern time.
  eastern <- as.POSIXct(
    x,
    format = "%Y-%m-%d %H:%M:%S",
    tz = "America/Toronto"
  )

  # Represent the same instant in Pacific time
  attr(eastern, "tzone") <- "America/Vancouver"

  return(eastern)
}

#' GetRLS Licees
#'
#' Gets licence records from NRLS
#'
#' @param db_conn Database connection to NRLS
#' @param lic_year Licence year to retrieve
#'
#' @return A data frame of licence records
#'
#' @importFrom glue glue
#' @importFrom DBI dbGetQuery
#' @importFrom lubridate as_date
#'
#
getNrlsLicences <- function(db_conn, lic_year) {
  sql <- glue::glue_sql(
    "
    SELECT
      lic_year,
      lic_no AS full_licence_id,
      survey_access_key,
      survey_definition_id,
      survey_start_dt,
      survey_end_dt,
      TO_CHAR(
        survey_emailed_dtt, 'YYYY-MM-DD HH24:MI:SS'
      ) AS survey_emailed_dtt,
      TO_CHAR(
        purchase_dtt, 'YYYY-MM-DD HH24:MI:SS'
      ) AS purchase_dtt,
      TO_CHAR(
        stamp_purchase_dtt, 'YYYY-MM-DD HH24:MI:SS'
      ) AS stamp_purchase_dtt,
      start_dt,
      expiry_dt,
      lic_type_id,
      lic_type_cat_code,
      paper_yn,
      age_grp_id,
      fisher_id
    FROM NRLS.irec_survey_vw
    WHERE lic_year = {lic_year}
    ",
    .con = db_conn
  )

  DBI::dbGetQuery(db_conn, sql) |>
    dplyr::as_tibble() |>
    dplyr::rename_with(tolower) |>
    dplyr::mutate(
      # Standardize integer fields
      dplyr::across(
        c(lic_year, survey_definition_id),
        as.integer
      ),

      # Convert NRLS timestamps from Eastern to Pacific time
      dplyr::across(
        c(
          survey_emailed_dtt,
          purchase_dtt,
          stamp_purchase_dtt
        ),
        convertNrlsToPacific
      ),

      # Extract Pacific calendar dates
      dplyr::across(
        c(purchase_dtt, stamp_purchase_dtt),
        ~ as.Date(.x, tz = "America/Vancouver")
      ),

      # Standardize calendar dates without time zone conversion
      dplyr::across(
        c(
          start_dt,
          expiry_dt,
          survey_start_dt,
          survey_end_dt
        ),
        lubridate::as_date
      )
    )
}

#' Refresh NRLS licence file
#'
#' Connect with NRLS database and retrieve the latest licence records
#'
#' @param lic_year Licence year to refresh licence records for
#' @param config Licence year configuration list
#' @param irec_dir_root Root directory that contains iRec Analysis
#' @param password The password used to connect with the NRLS database
#' @param progress Optional callback function for reporting progress
#'
#' @return File name that was refreshed
#'
#' @importFrom fs file_exists
#' @importFrom DBI dbDisconnect
#'
#' @export
#'
refreshNrlsLicenceFile <- function(
  lic_year,
  config = NULL,
  irec_dir_root = getiRecAnalysisDir(),
  password = NULL,
  progress = function(value, detail) NULL
) {
  # Progress: 5%
  progress(0.05, "Loading configuration...")

  if (is.null(config)) {
    config <-
      loadAnalysisYearConfig(lic_year, irec_dir_root = irec_dir_root)
  }

  if (
    is.null(config$nrls_user_name) |
      is.null(config$nrls_db_conn)
  ) {
    stop(
      "To refresh the NRLS licence file the nrls_user_name and nrls_db_conn must be set in the year_config.yml"
    )
  }

  if (is.null(config$licence_filename)) {
    stop(
      "To refresh the NRLS licence file the licence_filename must be set in the year_config.yml"
    )
  }

  # Progress: 10%
  progress(0.10, "Connecting to NRLS database...")

  print("Connecting to NRLS Database")
  db_conn <-
    setupNrlsConn(config$nrls_user_name, config$nrls_db_conn, password)

  # Progress: 20%
  progress(0.20, "Retrieving licence records...")

  print(glue("Retrieving NRLS Licence records for {lic_year}"))
  lic_df <- getNrlsLicences(db_conn, lic_year)

  # Progress: 70%
  progress(
    0.70,
    glue(
      "{format(nrow(lic_df), big.mark = ',')} records retrieved. Validating..."
    )
  )

  if (file_exists(config$licence_filename)) {
    # Check for missing licence IDs compared against the previous file
    missing_lic_id <-
      loadNrlsLicenceFile(
        config$licence_filename,
        config$annual_date_range[1],
        config$annual_date_range[2]
      ) %>%
      pull(full_licence_id) %>%
      setdiff(pull(lic_df, full_licence_id))

    if (length(missing_lic_id)) {
      error_msg <-
        glue(
          "{length(missing_lic_id)} licence ids are missing:",
          getTruncText(missing_lic_id),
          "To fix this issue you need to remove the previous licence file.",
          .sep = "\n"
        )
      stop(error_msg)
    }
  }

  print(glue(
    "Writing {nrow(lic_df)} licence records to: {config$licence_filename}"
  ))

  # Progress: 85%
  progress(0.85, "Saving licence CSV...")

  # Save licence data in CSV format
  writeProtectedCsv(lic_df, config$licence_filename)

  # Progress: 95%
  progress(0.95, "Saving licence RDS...")

  # Save licence data in RDS format
  saveRDS(
    lic_df,
    file = sub("\\.csv$", ".rds", config$licence_filename, ignore.case = TRUE)
  )

  dbDisconnect(db_conn)

  # Progress: 100%
  progress(
    1,
    glue(
      "{format(nrow(lic_df), big.mark = ',')} licence records successfully saved!"
    )
  )

  return(config$licence_filename)
}
#' Load NRLS Licence File
#'
#' The main method used to load the licence data from NRLS system. This function selects the
#' appropriate version of the file format to load based on the survey year
#' (starting April 1st)
#'
#' @param licence_filename File name that licence records are saved in CSV format
#' @param lic_start_date Licence start date
#' @param lic_end_date Licence end date
#'
#' @return A data frame with the licence records
#'
#' @importFrom dplyr select_all select mutate mutate_at tally pull case_when count
#' @importFrom magrittr %<>%
#' @importFrom readr read_csv
#' @importFrom lubridate dmy year
#' @importFrom purrr map_chr
#' @importFrom stringr str_sub
#'
loadNrlsLicenceFile <- function(
  licence_filename,
  lic_start_date,
  lic_end_date
) {
  # Determine corresponding RDS filename
  rds_filename <- sub(
    "\\.csv$",
    ".rds",
    licence_filename,
    ignore.case = TRUE
  )

  # Prefer RDS when available
  if (file.exists(rds_filename)) {
    message("Reading licence data from RDS")
    lic_data <- readRDS(rds_filename)

    addLogMessages(
      "NRLS input file: {basename(rds_filename)} (RDS)",
      section = "Licence preparation",
      level = "INFO"
    )
  } else {
    message("Reading licence data from CSV")
    lic_data <- readr::read_csv(
      licence_filename,
      show_col_types = FALSE
    )

    addLogMessages(
      "NRLS input file: {basename(licence_filename)} (CSV)",
      section = "Licence preparation",
      level = "INFO"
    )
  }

  original_licence_total <- nrow(lic_data)

  addLogMessages(
    "Original NRLS records: {original_licence_total}",
    section = "Licence preparation",
    level = "INFO"
  )

  lic_data <-
    lic_data %>%
    select_all(tolower) %>%
    mutate_at(c("lic_year", "survey_definition_id"), as.integer) %>%
    select(
      full_licence_id,
      start_date = start_dt,
      expiry_date = expiry_dt,
      purchase_date = purchase_dtt,
      stamp_purchase_date = stamp_purchase_dtt,
      lic_type_cat_code,
      survey_access_key,
      survey_definition_id,
      lic_year,
      fisher_id
    ) |>
    mutate(
      dplyr::across(
        c(
          start_date,
          expiry_date,
          purchase_date,
          stamp_purchase_date
        ),
        lubridate::as_date
      ),
      term_length = if_else(
        grepl("[0-9]", substr(lic_type_cat_code, 2, 2)),
        substr(lic_type_cat_code, 2, 2),
        NA_character_
      ),
      term_length = as.integer(term_length)
    )

  #fix licence records that have bad start dates.  This seems to only be
  # is term licences, so back calculate from expiry date.

  # Preserve original dates for diagnostic comparisons only.
  original_licence_dates <- lic_data |>
    select(full_licence_id, start_date, expiry_date)

  original_missing_purchase <- sum(is.na(lic_data$purchase_date))
  original_missing_start <- sum(is.na(lic_data$start_date))
  original_missing_expiry <- sum(is.na(lic_data$expiry_date))

  addLogMessages(
    "Originally missing purchase dates: {original_missing_purchase}",
    section = "Licence dates",
    level = if (original_missing_purchase > 0) "WARNING" else "INFO"
  )

  addLogMessages(
    "Originally missing start dates: {original_missing_start}",
    section = "Licence dates",
    level = "INFO"
  )

  addLogMessages(
    "Originally missing expiry dates: {original_missing_expiry}",
    section = "Licence dates",
    level = "INFO"
  )

  bad_start_year_df <-
    lic_data |>
    filter(lubridate::year(start_date) < lic_year)

  # Identify records targeted by historical start date reconstruction.
  unfixed_start_year_df <-
    bad_start_year_df |>
    filter(is.na(term_length))

  historical_term_count <-
    nrow(bad_start_year_df) - nrow(unfixed_start_year_df)

  addLogMessages(
    "Term licence records with start year before licence year: {historical_term_count}",
    section = "Licence dates",
    level = if (historical_term_count > 0) "WARNING" else "INFO"
  )

  addLogMessages(
    "Nonterm licence records with start year before licence year: {nrow(unfixed_start_year_df)}",
    section = "Licence dates",
    level = if (nrow(unfixed_start_year_df) > 0) "ERROR" else "INFO"
  )

  lic_data <-
    lic_data |>
    mutate(
      start_date = if_else(
        lubridate::year(start_date) >= lic_year,
        lubridate::as_date(start_date),
        expiry_date - coalesce(term_length, 0) + 1
      ),
      term_length = NULL,
      expiry_date = NULL
    )

  #Parse the partial licence ID, because some historic survey results use it
  lic_split_char <- "-"
  lic_data <-
    lic_data %>%
    mutate(
      licence_id = map_chr(
        strsplit(full_licence_id, lic_split_char),
        function(x) {
          if (length(x) >= 4) {
            return(as.character(as.integer(x[4])))
          } else {
            return(paste(x, collapse = lic_split_char))
          }
        }
      )
    )

  #The Licence pre start date is one month before licence start date because licences
  #can be purchased typically up to a month before the licence start date
  lic_pre_start_date <- lic_start_date - months(1)

  purchase_dates_outside_range <- sum(
    lic_data$purchase_date < lic_pre_start_date |
      lic_data$purchase_date > lic_end_date,
    na.rm = TRUE
  )

  addLogMessages(
    "Purchase dates outside permitted range: {purchase_dates_outside_range}",
    section = "Licence dates",
    level = if (purchase_dates_outside_range > 0) "WARNING" else "INFO"
  )

  #Licences on sale at most 1 month before licence year: lic_start_date - months(1)
  #If the licence purchase date is invalid (not in licence year), then set to NA and use the start date
  lic_data %<>%
    mutate(
      purchase_date = if_else(
        purchase_date < lic_pre_start_date |
          purchase_date > lic_end_date,
        as_date(NA),
        purchase_date
      )
    )

  invalid_purchase_dates <-
    lic_data %>%
    tally(is.na(purchase_date)) %>%
    pull()

  addLogMessages(
    "Missing purchase dates after range validation: {invalid_purchase_dates}",
    section = "Licence dates",
    level = "INFO"
  )

  invalid_stamp_dates <-
    lic_data %>%
    tally(
      !is.na(stamp_purchase_date) &
        (stamp_purchase_date < lic_pre_start_date |
          stamp_purchase_date > lic_end_date)
    ) %>%
    pull()

  addLogMessages(
    "Salmon stamp purchase dates outside permitted range: {invalid_stamp_dates}",
    section = "Licence dates",
    level = if (invalid_stamp_dates > 0) "WARNING" else "INFO"
  )

  if (invalid_stamp_dates > 0) {
    addLogMessages(
      "Out of range salmon stamp purchase dates are replaced using the licence start date.",
      section = "Licence dates",
      level = "INFO"
    )

    lic_data %<>%
      mutate(
        stamp_purchase_date = case_when(
          is.na(stamp_purchase_date) ~ as_date(NA),
          stamp_purchase_date < lic_pre_start_date |
            stamp_purchase_date > lic_end_date ~ start_date,
          TRUE ~ stamp_purchase_date
        )
      )
  }

  all_lic_total <- nrow(lic_data)

  unsold_licence_count <- sum(lic_data$fisher_id == 1, na.rm = TRUE)
  missing_fisher_count <- sum(is.na(lic_data$fisher_id))

  lic_data %<>%
    filter(fisher_id != 1)

  fisher_filter_removed <- all_lic_total - nrow(lic_data)

  addLogMessages(
    "Unsold licence records removed: {unsold_licence_count}",
    section = "Licence preparation",
    level = "INFO"
  )

  addLogMessages(
    "Records removed with missing fisher IDs: {missing_fisher_count}",
    section = "Licence preparation",
    level = if (missing_fisher_count > 0) "WARNING" else "INFO"
  )

  lic_data %<>%
    mutate(start_date = pmax(start_date, purchase_date, na.rm = TRUE))

  blank_lic_lines <-
    count(
      lic_data,
      wt = is.na(lic_type_cat_code) |
        lic_type_cat_code == ""
    )

  addLogMessages(
    "Records with missing or empty licence category codes before date filtering: {pull(blank_lic_lines)}",
    section = "Licence preparation",
    level = if (pull(blank_lic_lines) > 0) "WARNING" else "INFO"
  )

  full_lic_total <- nrow(lic_data)

  missing_effective_start <- sum(is.na(lic_data$start_date))

  start_outside_licence_year <- sum(
    lic_data$start_date < lic_start_date |
      lic_data$start_date > lic_end_date,
    na.rm = TRUE
  )

  lic_data <-
    filter(lic_data, lic_start_date <= start_date, start_date <= lic_end_date)

  drop_lic_total <- full_lic_total - nrow(lic_data)

  addLogMessages(
    "Records removed with missing effective start dates: {missing_effective_start}",
    section = "Licence preparation",
    level = if (missing_effective_start > 0) "WARNING" else "INFO"
  )

  addLogMessages(
    "Records removed with effective start dates outside licence year: {start_outside_licence_year}",
    section = "Licence preparation",
    level = if (start_outside_licence_year > 0) "WARNING" else "INFO"
  )

  addLogMessages(
    "Total records removed by licence year date filter: {drop_lic_total}",
    section = "Licence preparation",
    level = "INFO"
  )

  before_category_filter <- nrow(lic_data)

  lic_data <-
    filter(lic_data, !is.na(lic_type_cat_code) & lic_type_cat_code != "")

  category_filter_removed <- before_category_filter - nrow(lic_data)

  addLogMessages(
    "Records removed with missing or empty licence category codes: {category_filter_removed}",
    section = "Licence preparation",
    level = if (category_filter_removed > 0) "WARNING" else "INFO"
  )

  lic_data <-
    lic_data %>%
    mutate(
      res_status_chr = str_sub(lic_type_cat_code, end = 1),
      age_status_chr = str_sub(lic_type_cat_code, start = 3, end = 3)
    )

  family_lic_total <-
    lic_data %>%
    count(wt = res_status_chr == "F") %>%
    pull()

  before_family_filter <- nrow(lic_data)

  if (family_lic_total > 0) {
    lic_data <-
      filter(lic_data, res_status_chr != "F")
  }

  family_filter_removed <- before_family_filter - nrow(lic_data)

  addLogMessages(
    "Family licence records removed: {family_filter_removed}",
    section = "Licence preparation",
    level = "INFO"
  )

  lic_data <-
    lic_data %>%
    mutate(
      resident_status = case_when(
        res_status_chr == "N" ~ ResStatusNon,
        res_status_chr == "R" ~ ResStatusRes
      ),
      age_category = case_when(
        age_status_chr == "A" ~ AgeCatAdult,
        age_status_chr == "S" ~ AgeCatSenior,
        age_status_chr == "" ~ AgeCatAdultSenior
      ),
      annual_flag = coalesce(substr(lic_type_cat_code, 2, 2) == "A", FALSE)
    )

  invalidStatus <-
    lic_data %>%
    filter(is.na(resident_status)) %>%
    distinct(res_status_chr) %>%
    pull()

  if (length(invalidStatus) > 0) {
    stop(
      glue(
        "Invalid resident status codes in licence category codes: {str_c(invalidStatus, collapse=\", \")}"
      )
    )
  }

  invalidAge <-
    lic_data %>%
    filter(is.na(age_category)) %>%
    distinct(age_status_chr) %>%
    pull()

  if (length(invalidAge) > 0) {
    stop(
      glue(
        "Invalid age codes in licence category codes: {str_c(invalidAge, collapse=\", \")}"
      )
    )
  }

  lic_data <-
    lic_data %>%
    mutate(
      res_status_chr = NULL,
      age_status_chr = NULL,
      lic_type_chr = str_sub(lic_type_cat_code, 2, 2)
    ) %>%
    mutate(
      licence_type = case_when(
        lic_type_chr == "A" ~ LicTypeAnnual,
        lic_type_chr == "5" ~ LicType5Day,
        lic_type_chr == "3" ~ LicType3Day,
        lic_type_chr == "1" ~ LicType1Day
      )
    ) %>%
    mutate(
      end_date = case_when(
        licence_type == LicTypeAnnual ~ lic_end_date,
        licence_type == LicType5Day ~ start_date + 4,
        licence_type == LicType3Day ~ start_date + 2,
        licence_type == LicType1Day ~ start_date
      )
    )

  invalidLicType <-
    lic_data %>%
    filter(is.na(licence_type)) %>%
    distinct(lic_type_chr) %>%
    pull()

  if (length(invalidLicType) > 0) {
    stop(
      glue(
        "Invalid licence type codes in licence category codes: {str_c(invalidLicType, collapse=\", \")}"
      )
    )
  }

  lic_data <-
    select(lic_data, -lic_type_chr)

  # Reconcile record removals across all licence cleaning stages.

  final_licence_total <- nrow(lic_data)

  total_licences_removed <- original_licence_total - final_licence_total

  accounted_removals <- fisher_filter_removed +
    drop_lic_total +
    category_filter_removed +
    family_filter_removed

  removal_difference <- total_licences_removed - accounted_removals

  addLogMessages(
    "Total NRLS licence records removed: {total_licences_removed}",
    section = "Licence preparation",
    level = "INFO"
  )

  addLogMessages(
    "Final processed NRLS licence records: {final_licence_total}",
    section = "Licence preparation",
    level = "INFO"
  )

  addLogMessages(
    "Licence record reconciliation difference: {removal_difference}",
    section = "Licence preparation",
    level = if (removal_difference != 0) "ERROR" else "INFO"
  )

  # Check final processed licence data quality.

  final_licence_diagnostics <- c(
    "Missing licence IDs" = sum(is.na(lic_data$licence_id)),

    "Additional records with duplicate licence IDs" = sum(
      duplicated(lic_data$licence_id) & !is.na(lic_data$licence_id)
    ),

    "Missing effective start dates" = sum(is.na(lic_data$start_date)),

    "Missing effective expiry dates" = sum(is.na(lic_data$end_date)),

    "Start dates after expiry" = sum(
      lic_data$start_date > lic_data$end_date, na.rm = TRUE
    ),

    "Purchase dates after effective start" = sum(
      lic_data$purchase_date > lic_data$start_date, na.rm = TRUE
    )
  )

  addLogMessages(
    "Unique nonmissing licence IDs: {dplyr::n_distinct(lic_data$licence_id, na.rm = TRUE)}",
    section = "Licence quality",
    level = "INFO"
  )

  addLogMessages(
    "Missing purchase dates in retained licences: {sum(is.na(lic_data$purchase_date))}",
    section = "Licence quality",
    level = "INFO"
  )

  for (diagnostic_name in names(final_licence_diagnostics)) {

    diagnostic_count <- final_licence_diagnostics[[diagnostic_name]]

    addLogMessages(
      "{diagnostic_name}: {diagnostic_count}",
      section = "Licence quality",
      level = if (diagnostic_count > 0) "WARNING" else "INFO"
    )
  }

  # Compare original and final dates for retained licences.
  # These diagnostics do not modify the processed licence data.

  if (anyNA(original_licence_dates$full_licence_id) ||
      anyNA(lic_data$full_licence_id) ||
      anyDuplicated(original_licence_dates$full_licence_id) > 0L ||
      anyDuplicated(lic_data$full_licence_id) > 0L) {

    addLogMessages(
      "Original date comparison skipped because licence identifiers are missing or duplicated.",
      section = "Licence dates",
      level = "WARNING"
    )

  } else {

    original_index <- match(
      lic_data$full_licence_id,
      original_licence_dates$full_licence_id
    )

    if (anyNA(original_index)) {

      addLogMessages(
        "Original date comparison skipped because some retained licences could not be matched.",
        section = "Licence dates",
        level = "WARNING"
      )

    } else {

      original_start <- original_licence_dates$start_date[original_index]
      original_expiry <- original_licence_dates$expiry_date[original_index]

      start_difference <- as.integer(lic_data$start_date - original_start)
      expiry_difference <- as.integer(lic_data$end_date - original_expiry)

      annual_records <- lic_data$licence_type == LicTypeAnnual
      term_records <- lic_data$licence_type %in% LicTypeTerm

      expected_duration <- case_when(
        lic_data$licence_type == "1 Day" ~ 1L,
        lic_data$licence_type == "3 Days" ~ 3L,
        lic_data$licence_type == "5 Days" ~ 5L,
        TRUE ~ NA_integer_
      )

      original_duration <- as.integer(original_expiry - original_start) + 1L
      processed_duration <- as.integer(lic_data$end_date - lic_data$start_date) + 1L

      annual_start_changed <- sum(
        annual_records & start_difference != 0, na.rm = TRUE
      )

      term_start_changed <- sum(
        term_records & start_difference != 0, na.rm = TRUE
      )

      term_expiry_changed <- sum(
        term_records & expiry_difference != 0, na.rm = TRUE
      )

      term_duration_original_invalid <- sum(
        term_records & original_duration != expected_duration, na.rm = TRUE
      )

      term_duration_final_invalid <- sum(
        term_records & processed_duration != expected_duration, na.rm = TRUE
      )

      term_extreme_changes <- sum(
        term_records & abs(start_difference) > 365, na.rm = TRUE
      )

      addLogMessages(
        "Retained annual licence start dates adjusted: {annual_start_changed}",
        section = "Licence dates",
        level = "INFO"
      )

      addLogMessages(
        "Retained term licence start dates adjusted: {term_start_changed}",
        section = "Licence dates",
        level = if (term_start_changed > 0) "WARNING" else "INFO"
      )

      addLogMessages(
        "Retained term licence start dates adjusted by more than 365 days: {term_extreme_changes}",
        section = "Licence dates",
        level = if (term_extreme_changes > 0) "WARNING" else "INFO"
      )

      addLogMessages(
        "Retained term licences with inconsistent original durations: {term_duration_original_invalid}",
        section = "Licence dates",
        level = if (term_duration_original_invalid > 0) "WARNING" else "INFO"
      )

      addLogMessages(
        "Retained term licence expiry dates adjusted: {term_expiry_changed}",
        section = "Licence dates",
        level = "INFO"
      )

      addLogMessages(
        "Remaining inconsistent term licence durations: {term_duration_final_invalid}",
        section = "Licence dates",
        level = if (term_duration_final_invalid > 0) "WARNING" else "INFO"
      )

    }
  }

  return(lic_data)
}
