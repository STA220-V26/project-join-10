library(targets)

tar_option_set(packages = c("tidyverse", "data.table", "janitor", "curl", "fs", "pointblank", "duckplyr", "decoder", "ggplot2", "gt"))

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
  )
)