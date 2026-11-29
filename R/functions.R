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