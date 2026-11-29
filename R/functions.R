download_zip_data <- function(
  url = "https://github.com/eribul/cs/raw/refs/heads/main/data.zip",
  dest_path = file.path(tempdir(), "ecs4_data.zip")
) {
  fs::dir_create(fs::path_dir(dest_path))

  utils::download.file(
    url = url,
    destfile = dest_path,
    mode = "wb",
    quiet = TRUE
  )

  if (!fs::file_exists(dest_path) || fs::file_size(dest_path) == 0) {
    stop("Failed to download a non-empty zip file from: ", url)
  }

  return(dest_path)
}

prepare_parquet_data <- function(zip_path, out_dir = "data-parquet") {
  stopifnot(fs::file_exists(zip_path))

  extract_dir <- tempfile("unzipped_")
  fs::dir_create(extract_dir)
  on.exit(fs::dir_delete(extract_dir), add = TRUE)

  zip::unzip(zip_path, exdir = extract_dir)
  csv_files <- fs::dir_ls(extract_dir, recurse = TRUE, glob = "*.csv")

  if (length(csv_files) == 0L) {
    stop("No CSV files found inside ", zip_path)
  }

  fs::dir_create(out_dir)

  purrr::walk(csv_files, function(csv_path) {
    base_name <- fs::path_ext_remove(fs::path_file(csv_path))
    out_file <- fs::path(out_dir, paste0(base_name, ".parquet"))

    duckplyr::read_csv_duckdb(csv_path) |>
      duckplyr::compute_parquet(out_file)
  })

  return(out_dir)
}


clean_patients <- function(parquet_dir = "data-parquet") {
  path <- fs::path(parquet_dir, "patients.parquet")
  stopifnot(fs::file_exists(path))

  dt <- duckplyr::read_parquet_duckdb(path) |>
    dplyr::select(
      id,
      birthdate,
      deathdate,
      gender,
      race,
      ethnicity,
      state,
      county,
      income,
      healthcare_expenses,
      healthcare_coverage
    ) |>
    dplyr::collect() |>
    data.table::as.data.table()

  dt[, `:=`(
    patient_id = as.character(id),
    birthdate = as.Date(birthdate),
    deathdate = as.Date(deathdate),
    birth_year = data.table::year(as.Date(birthdate)),
    is_deceased = !is.na(as.Date(deathdate))
  )]

  dt[, id := NULL]
  dt[]
}

clean_conditions <- function(parquet_dir = "data-parquet", min_year = 1975L) {
  path <- fs::path(parquet_dir, "conditions.parquet")
  stopifnot(fs::file_exists(path))

  dt <- duckplyr::read_parquet_duckdb(path) |>
    dplyr::select(
      patient,
      encounter,
      code,
      description,
      start,
      stop
    ) |>
    dplyr::collect() |>
    data.table::as.data.table()

  dt[, `:=`(
    patient_id = as.character(patient),
    encounter_id = as.character(encounter),
    start_date = as.Date(start),
    stop_date = as.Date(stop)
  )]
  dt[, start_year := data.table::year(start_date)]

  dt <- dt[!is.na(start_date) & start_year >= min_year, .(
    patient_id,
    encounter_id,
    code,
    description,
    start_date,
    stop_date,
    start_year
  )]

  dt[]
}

clean_encounters <- function(parquet_dir = "data-parquet", min_year = 1975L) {
  path <- fs::path(parquet_dir, "encounters.parquet")
  stopifnot(fs::file_exists(path))

  dt <- duckplyr::read_parquet_duckdb(path) |>
    dplyr::select(
      id,
      patient,
      encounterclass,
      code,
      description,
      reasoncode_icd10,
      reasondescription,
      start,
      stop,
      base_encounter_cost,
      total_claim_cost,
      payer_coverage
    ) |>
    dplyr::collect() |>
    data.table::as.data.table()

  dt[, `:=`(
    encounter_id = as.character(id),
    patient_id = as.character(patient),
    start_dt = as.POSIXct(start),
    stop_dt = as.POSIXct(stop),
    start_date = as.Date(start),
    stop_date = as.Date(stop)
  )]
  dt[, start_year := data.table::year(start_date)]

  dt <- dt[!is.na(start_date) & start_year >= min_year, .(
    encounter_id,
    patient_id,
    encounterclass,
    code,
    description,
    reasoncode_icd10,
    reasondescription,
    start_dt,
    stop_dt,
    start_date,
    stop_date,
    start_year,
    base_encounter_cost,
    total_claim_cost,
    payer_coverage
  )]

  dt[]
}


build_linked_cohort <- function(patients_dt, conditions_dt, encounters_dt) {
  cond_with_demo <- merge(
    conditions_dt,
    patients_dt[, .(patient_id, birthdate, deathdate, is_deceased, gender, race, income)],
    by = "patient_id",
    all.x = TRUE
  )

  cond_with_demo[, `:=`(
    age_at_dx = as.numeric(difftime(start_date, birthdate, units = "days")) / 365.25,
    age_group = data.table::fcase(
      is.na(birthdate), "Unknown",
      as.numeric(difftime(start_date, birthdate, units = "days")) / 365.25 < 18, "Youth (<18)",
      as.numeric(difftime(start_date, birthdate, units = "days")) / 365.25 < 65, "Adult (18-64)",
      default = "Senior (65+)"
    )
  )]

  enc_by_patient <- encounters_dt[, .(
    n_encounters = .N,
    total_claim_cost_sum = sum(total_claim_cost, na.rm = TRUE),
    median_claim_cost = as.numeric(stats::median(total_claim_cost, na.rm = TRUE)),
    first_enc_date = min(start_date, na.rm = TRUE),
    last_enc_date = max(start_date, na.rm = TRUE)
  ), by = patient_id]

  linked <- merge(
    cond_with_demo,
    enc_by_patient,
    by = "patient_id",
    all.x = TRUE
  )

  obs_end_date <- max(
    c(encounters_dt$start_date, patients_dt$deathdate),
    na.rm = TRUE
  )

  linked[, `:=`(
    event_end_date = data.table::fifelse(!is.na(deathdate), deathdate, obs_end_date),
    is_censored = is.na(deathdate),
    follow_up_days_from_dx = as.numeric(
      difftime(
        data.table::fifelse(!is.na(deathdate), deathdate, obs_end_date),
        start_date,
        units = "days"
      )
    )
  )]

  linked[]
}



classify_and_enrich_conditions <- function(conditions_dt, patients_dt) {
  dt <- data.table::copy(conditions_dt)

  desc_lower <- tolower(dt$description)

  is_admin <- grepl("medication review due|encounter for", desc_lower)
  is_sdoh <- grepl(
    "employment|unemployed|not in labor force|social isolation|limited social contact|stress|violence|abuse|housing|education|food insecurity",
    desc_lower
  )
  is_chronic_clinical <- !is_admin & !is_sdoh & grepl(
    "hypertension|diabetes|prediabetes|asthma|copd|bronchitis|heart|coronary|myocardial|stroke|kidney|renal|depression|anxiety|arthritis|cancer|malignant|obesity",
    desc_lower
  )

  dt[, `:=`(
    record_category = data.table::fcase(
      is_admin, "Administrative / Routine",
      is_sdoh, "Social / SDOH",
      default = "Clinical / Health Condition"
    ),
    is_chronic_focus = is_chronic_clinical
  )]

  demo_sub <- patients_dt[, .(patient_id, birthdate, deathdate, gender, race, income)]
  dt <- merge(dt, demo_sub, by = "patient_id", all.x = TRUE)

  age_yrs <- as.numeric(difftime(dt$start_date, dt$birthdate, units = "days")) / 365.25
  dt[, `:=`(
    age_at_dx = age_yrs,
    age_group = factor(
      data.table::fcase(
        is.na(age_yrs), "Unknown",
        age_yrs < 18, "Youth (<18)",
        age_yrs < 65, "Adult (18-64)",
        default = "Senior (65+)"
      ),
      levels = c("Youth (<18)", "Adult (18-64)", "Senior (65+)", "Unknown")
    )
  )]

  dt[]
}

build_patient_summary <- function(patients_dt, conditions_enriched_dt, encounters_dt) {
  obs_end_date <- max(
    c(encounters_dt$start_date, patients_dt$deathdate),
    na.rm = TRUE
  )

  enc_sum <- encounters_dt[, .(
    n_encounters_1975plus = .N,
    total_claim_cost_1975plus = sum(total_claim_cost, na.rm = TRUE),
    median_encounter_cost_1975plus = as.numeric(stats::median(total_claim_cost, na.rm = TRUE)),
    n_inpatient_1975plus = sum(encounterclass == "inpatient", na.rm = TRUE)
  ), by = patient_id]

  cond_sum <- conditions_enriched_dt[, .(
    n_cond_records_1975plus = .N,
    n_chronic_records_1975plus = sum(is_chronic_focus, na.rm = TRUE),
    n_sdoh_records_1975plus = sum(record_category == "Social / SDOH", na.rm = TRUE),
    first_dx_date_1975plus = min(start_date, na.rm = TRUE)
  ), by = patient_id]

  out <- merge(patients_dt, enc_sum, by = "patient_id", all.x = TRUE)
  out <- merge(out, cond_sum, by = "patient_id", all.x = TRUE)

  out[, `:=`(
    n_encounters_1975plus = data.table::fcoalesce(n_encounters_1975plus, 0L),
    total_claim_cost_1975plus = data.table::fcoalesce(total_claim_cost_1975plus, 0),
    n_inpatient_1975plus = data.table::fcoalesce(n_inpatient_1975plus, 0L),
    n_cond_records_1975plus = data.table::fcoalesce(n_cond_records_1975plus, 0L),
    n_chronic_records_1975plus = data.table::fcoalesce(n_chronic_records_1975plus, 0L),
    n_sdoh_records_1975plus = data.table::fcoalesce(n_sdoh_records_1975plus, 0L),
    end_date_obs = data.table::fifelse(!is.na(deathdate), deathdate, obs_end_date),
    is_censored = is.na(deathdate)
  )]

  anchor_date <- data.table::fifelse(
    !is.na(out$first_dx_date_1975plus),
    out$first_dx_date_1975plus,
    as.Date("1975-01-01")
  )

  out[, `:=`(
    obs_years_from_anchor = pmax(
      0,
      as.numeric(difftime(end_date_obs, anchor_date, units = "days")) / 365.25
    ),
    status_group = data.table::fcase(
      is.na(deathdate), "Alive / Censored",
      default = "Deceased"
    )
  )]

  out[]
}

make_cohort_summary_table <- function(patient_summary_dt) {
  tbl_dt <- patient_summary_dt[, .(
    n_patients = .N,
    pct_female = round(100 * mean(gender == "F", na.rm = TRUE), 1),
    median_income = round(stats::median(income, na.rm = TRUE), 0),
    iqr_income = round(stats::IQR(income, na.rm = TRUE), 0),
    median_claim_cost = round(stats::median(total_claim_cost_1975plus, na.rm = TRUE), 0),
    iqr_claim_cost = round(stats::IQR(total_claim_cost_1975plus, na.rm = TRUE), 0),
    median_obs_years = round(stats::median(obs_years_from_anchor, na.rm = TRUE), 1),
    iqr_obs_years = round(stats::IQR(obs_years_from_anchor, na.rm = TRUE), 1),
    pct_with_chronic = round(100 * mean(n_chronic_records_1975plus > 0, na.rm = TRUE), 1)
  ), by = status_group]

  gt::gt(tbl_dt) |>
    gt::cols_label(
      status_group = "Vital Status",
      n_patients = "Patients (n)",
      pct_female = "Female (%)",
      median_income = "Median Income",
      iqr_income = "IQR Income",
      median_claim_cost = "Median Claim Cost (1975+)",
      iqr_claim_cost = "IQR Claim Cost",
      median_obs_years = "Median Follow-Up (yrs)",
      iqr_obs_years = "IQR Follow-Up (yrs)",
      pct_with_chronic = "Any Chronic Record (%)"
    ) |>
    gt::fmt_number(
      columns = c(n_patients, median_income, iqr_income, median_claim_cost, iqr_claim_cost),
      decimals = 0,
      use_seps = TRUE
    )
}

plot_annual_category_trends <- function(conditions_enriched_dt) {
  annual_dt <- conditions_enriched_dt[
    !is.na(start_year) & start_year >= 1975 & start_year <= 2025,
    .(n_records = .N),
    by = .(start_year, record_category)
  ]

  ggplot2::ggplot(
    annual_dt,
    ggplot2::aes(x = start_year, y = n_records, color = record_category)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_x_continuous(breaks = seq(1975, 2025, by = 10)) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::labs(
      title = "Annual Condition & Event Records by Category (1975-2025)",
      x = "Year of Record Start",
      y = "Number of Records",
      color = "Record Category"
    ) +
    ggplot2::theme_minimal(base_size = 12)
}

plot_followup_duration_by_age <- function(conditions_enriched_dt, cohort_linked_dt) {
  dx_sub <- conditions_enriched_dt[
    age_group %in% c("Youth (<18)", "Adult (18-64)", "Senior (65+)"),
    .(patient_id, start_date, age_group, record_category)
  ]

  pat_end <- unique(cohort_linked_dt[, .(patient_id, event_end_date, is_censored)])
  pat_end <- pat_end[!is.na(patient_id)][!duplicated(patient_id)]

  merged <- merge(dx_sub, pat_end, by = "patient_id", all.x = FALSE)
  merged[, follow_up_years := pmax(
    0,
    as.numeric(difftime(event_end_date, start_date, units = "days")) / 365.25
  )]

  ggplot2::ggplot(
    merged,
    ggplot2::aes(x = age_group, y = follow_up_years, fill = age_group)
  ) +
    ggplot2::geom_boxplot(outlier.alpha = 0.15, show.legend = FALSE) +
    ggplot2::scale_y_continuous(labels = scales::comma) +
    ggplot2::labs(
      title = "Follow-Up Duration After Record Start by Age Group",
      x = "Age Group at Record Start",
      y = "Follow-Up Duration (Years)"
    ) +
    ggplot2::theme_minimal(base_size = 12)
}