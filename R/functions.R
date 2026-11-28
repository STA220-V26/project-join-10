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