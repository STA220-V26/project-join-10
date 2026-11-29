library(targets)

tar_option_set(packages = c("tidyverse", "data.table", "janitor", "curl", "fs", "pointblank", "duckplyr", "decoder", "ggplot2", "gt", "scales"))

tar_source("R/functions.R")

data_url <- "https://github.com/eribul/cs/raw/refs/heads/main/data.zip"

list(
  tar_target(
    raw_zip_file,
    download_zip_data(
      url = data_url,
      dest_path = file.path(tempdir(), "ecs4_data.zip")
    ),
    format = "file"
  ),
  tar_target(
    parquet_dir,
    prepare_parquet_data(
      zip_path = raw_zip_file,
      out_dir = "data-parquet"
    ),
    format = "file"
  ),

  tar_target(
    patients_clean,
    clean_patients(parquet_dir)
  ),
  tar_target(
    conditions_clean,
    clean_conditions(parquet_dir, min_year = 1975L)
  ),
  tar_target(
    encounters_clean,
    clean_encounters(parquet_dir, min_year = 1975L)
  ),
  tar_target(
    cohort_linked,
    build_linked_cohort(patients_clean, conditions_clean, encounters_clean)
  ),

  tar_target(
    conditions_enriched,
    classify_and_enrich_conditions(conditions_clean, patients_clean)
  ),
  tar_target(
    patient_summary,
    build_patient_summary(patients_clean, conditions_enriched, encounters_clean)
  ),
  tar_target(
    tbl_cohort_summary,
    make_cohort_summary_table(patient_summary)
  ),
  tar_target(
    fig_annual_trends,
    plot_annual_category_trends(conditions_enriched)
  ),
  tar_target(
    fig_followup_age,
    plot_followup_duration_by_age(conditions_enriched, cohort_linked)
  )
)