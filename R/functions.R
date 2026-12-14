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
    c(as.Date(encounters_dt$start_date), as.Date(patients_dt$deathdate)),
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
    first_dx_date_1975plus = min(as.Date(start_date), na.rm = TRUE)
  ), by = patient_id]

  out <- merge(patients_dt, enc_sum, by = "patient_id", all.x = TRUE)
  out <- merge(out, cond_sum, by = "patient_id", all.x = TRUE)

  out[, `:=`(
    deathdate = as.Date(deathdate),
    first_dx_date_1975plus = as.Date(first_dx_date_1975plus)
  )]

  end_date_vec <- as.Date(
    ifelse(!is.na(out$deathdate), as.numeric(out$deathdate), as.numeric(obs_end_date)),
    origin = "1970-01-01"
  )

  anchor_vec <- as.Date(
    ifelse(!is.na(out$first_dx_date_1975plus), as.numeric(out$first_dx_date_1975plus), as.numeric(as.Date("1975-01-01"))),
    origin = "1970-01-01"
  )

  out[, `:=`(
    n_encounters_1975plus = data.table::fcoalesce(n_encounters_1975plus, 0L),
    total_claim_cost_1975plus = data.table::fcoalesce(total_claim_cost_1975plus, 0),
    n_inpatient_1975plus = data.table::fcoalesce(n_inpatient_1975plus, 0L),
    n_cond_records_1975plus = data.table::fcoalesce(n_cond_records_1975plus, 0L),
    n_chronic_records_1975plus = data.table::fcoalesce(n_chronic_records_1975plus, 0L),
    n_sdoh_records_1975plus = data.table::fcoalesce(n_sdoh_records_1975plus, 0L),
    end_date_obs = end_date_vec,
    is_censored = is.na(deathdate),
    obs_years_from_anchor = pmax(
      0,
      as.numeric(difftime(end_date_vec, anchor_vec, units = "days")) / 365.25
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
      median_income = "Median Income (USD)",
      iqr_income = "IQR Income (USD)",
      median_claim_cost = "Median Claim Cost, 1975+ (USD)",
      iqr_claim_cost = "IQR Claim Cost (USD)",
      median_obs_years = "Median Follow-Up (yrs)",
      iqr_obs_years = "IQR Follow-Up (yrs)",
      pct_with_chronic = "Keyword Chronic Record (%)"
    ) |>
    gt::fmt_number(
      columns = c(n_patients, median_income, iqr_income, median_claim_cost, iqr_claim_cost),
      decimals = 0,
      use_seps = TRUE
    ) |>
    gt::tab_source_note(
      gt::md(
        "Note: IQR = Q3 - Q1. Follow-up is measured from first 1975+ record (or 1975-01-01 if none) to deathdate or observation end (right-censored if alive). Keyword Chronic Record (%) reflects patients with >=1 record matching chronic-focus keywords."
      )
    )
}

plot_annual_category_trends <- function(conditions_enriched_dt) {
  annual_dt <- conditions_enriched_dt[
    !is.na(start_year) & start_year >= 1975 & start_year <= 2024,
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
      title = "Annual Condition & Event Records by Category (1975-2024)",
      x = "Year of Record Start",
      y = "Number of Records",
      color = "Record Category"
    ) +
    ggplot2::theme_minimal(base_size = 12)
}

make_top_clinical_table <- function(conditions_enriched_dt, cohort_linked_dt, top_n = 8L) {
  clin_dt <- conditions_enriched_dt[record_category == "Clinical / Health Condition"]

  end_lookup <- unique(cohort_linked_dt[, .(patient_id, event_end_date, is_censored)])
  end_lookup <- end_lookup[!is.na(patient_id)][!duplicated(patient_id)]
  end_lookup[, `:=`(
    event_end_date = as.Date(event_end_date),
    is_censored = as.logical(is_censored)
  )]

  merged <- merge(clin_dt, end_lookup, by = "patient_id", all.x = TRUE)
  merged[, `:=`(
    start_date = as.Date(start_date),
    fu_years = pmax(
      0,
      as.numeric(difftime(as.Date(event_end_date), as.Date(start_date), units = "days")) / 365.25
    )
  )]

  top_desc <- merged[, .(n_records = .N), by = description][order(-n_records)][seq_len(min(top_n, .N))]$description

  tbl_dt <- merged[description %in% top_desc, .(
    n_records = .N,
    n_patients = data.table::uniqueN(patient_id),
    median_age_dx = round(stats::median(age_at_dx, na.rm = TRUE), 1),
    median_fu_yrs = round(stats::median(fu_years, na.rm = TRUE), 1),
    iqr_fu_yrs = round(stats::IQR(fu_years, na.rm = TRUE), 1),
    pct_censored = round(100 * mean(is_censored, na.rm = TRUE), 1)
  ), by = description][order(-n_records)]

  gt::gt(tbl_dt) |>
    gt::cols_label(
      description = "Clinical Condition / Finding",
      n_records = "Records (n)",
      n_patients = "Patients (n)",
      median_age_dx = "Median Age at Start",
      median_fu_yrs = "Median Follow-Up (yrs)",
      iqr_fu_yrs = "IQR Follow-Up (yrs)",
      pct_censored = "Censored (%)"
    ) |>
    gt::fmt_number(columns = c(n_records, n_patients), decimals = 0, use_seps = TRUE) |>
    gt::tab_source_note(
      gt::md(
        "Note: Restricted to records classified as Clinical / Health Condition (1975+). Follow-up is measured from record start to deathdate or observation end; IQR = Q3 - Q1."
      )
    )
}

plot_cost_by_encounter_class <- function(encounters_dt) {
  top_classes <- c("ambulatory", "wellness", "outpatient", "emergency", "urgentcare", "inpatient", "snf")

  sub_dt <- encounters_dt[
    encounterclass %in% top_classes & !is.na(total_claim_cost) & total_claim_cost > 0
  ]

  cls_order <- sub_dt[, .(med_cost = stats::median(total_claim_cost)), by = encounterclass][
    order(med_cost)
  ]$encounterclass

  sub_dt[, encounter_class_f := factor(encounterclass, levels = cls_order)]

  ggplot2::ggplot(
    sub_dt,
    ggplot2::aes(x = encounter_class_f, y = total_claim_cost, fill = encounter_class_f)
  ) +
    ggplot2::geom_boxplot(outlier.alpha = 0.12, show.legend = FALSE) +
    ggplot2::scale_y_log10(labels = scales::dollar) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = "Encounter Claim Cost Distribution by Care Setting (1975+)",
      x = "Encounter Class",
      y = "Total Claim Cost (Log Scale, USD)"
    ) +
    ggplot2::theme_minimal(base_size = 12)
}

plot_km_follow_up <- function(conditions_enriched_dt, patient_summary_dt) {
  obs_end_date <- max(
    as.Date(patient_summary_dt$deathdate),
    as.Date(conditions_enriched_dt$start_date),
    na.rm = TRUE
  )

  first_clin <- as.data.frame(conditions_enriched_dt) |>
    dplyr::filter(
      record_category == "Clinical / Health Condition",
      !is.na(patient_id),
      !is.na(start_date)
    ) |>
    dplyr::mutate(start_date = as.Date(start_date)) |>
    dplyr::group_by(patient_id) |>
    dplyr::summarise(
      first_clin_date = min(start_date, na.rm = TRUE),
      .groups = "drop"
    )

  surv_df <- as.data.frame(patient_summary_dt) |>
    dplyr::inner_join(first_clin, by = "patient_id") |>
    dplyr::mutate(
      deathdate = as.Date(deathdate),
      end_dt = dplyr::if_else(!is.na(deathdate), deathdate, obs_end_date),
      time_yrs = pmax(0, as.numeric(difftime(end_dt, first_clin_date, units = "days")) / 365.25),
      status = as.integer(!is.na(deathdate))
    ) |>
    dplyr::filter(!is.na(time_yrs), !is.na(status))

  fit <- survival::survfit(
    survival::Surv(time = time_yrs, event = status) ~ 1,
    data = surv_df
  )

  ggsurvfit::ggsurvfit(fit, linewidth = 0.9) +
    ggsurvfit::add_confidence_interval() +
    ggsurvfit::add_risktable() +
    ggplot2::scale_x_continuous(breaks = seq(0, 50, by = 10)) +
    ggplot2::labs(
      title = "Follow-Up After First 1975+ Clinical Record",
      x = "Years Since First Clinical Record",
      y = "Observed Survival Probability"
    ) +
    ggplot2::theme_minimal(base_size = 11)
}
