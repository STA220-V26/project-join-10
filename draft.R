
library(duckplyr)
library(dplyr)

patients_raw <- read_parquet_duckdb("data-parquet/patients.parquet")
conditions_raw <- read_parquet_duckdb("data-parquet/conditions.parquet")
encounters_raw <- read_parquet_duckdb("data-parquet/encounters.parquet")

glimpse(patients_raw)
glimpse(conditions_raw)
glimpse(encounters_raw)


x <- targets::tar_read(cohort_linked)
dim(x)
summary(x[, .(age_at_dx, total_claim_cost_sum, follow_up_days_from_dx)])


library(duckplyr)
library(dplyr)
library(data.table)
library(targets)

# 1. Before cleaning (raw parquet)
pat_raw <- as.data.table(collect(read_parquet_duckdb("data-parquet/patients.parquet")))
cond_raw <- as.data.table(collect(read_parquet_duckdb("data-parquet/conditions.parquet")))
enc_raw <- as.data.table(collect(read_parquet_duckdb("data-parquet/encounters.parquet")))

# 2. After cleaning (targets outputs)
pat_cln <- tar_read(patients_clean)
cond_cln <- tar_read(conditions_clean)
enc_cln <- tar_read(encounters_clean)
lnk_cln <- tar_read(cohort_linked)

# 3. Row counts & unique patients before vs. after
cat("Patients: raw =", nrow(pat_raw), "| clean =", nrow(pat_cln), "\n")
cat(
  "Conditions: raw =", nrow(cond_raw),
  "| clean (>=1975) =", nrow(cond_cln),
  "| unique patients raw/clean =", uniqueN(cond_raw$patient), "/", uniqueN(cond_cln$patient_id), "\n"
)
cat(
  "Encounters: raw =", nrow(enc_raw),
  "| clean (>=1975) =", nrow(enc_cln),
  "| unique patients raw/clean =", uniqueN(enc_raw$patient), "/", uniqueN(enc_cln$patient_id), "\n"
)

# 4. Date ranges before vs. after
print(summary(as.Date(cond_raw$start)))
print(summary(cond_cln$start_date))
print(summary(as.Date(enc_raw$start)))
print(summary(enc_cln$start_date))

# 5. Sanity checks on derived variables in cohort_linked
print(summary(lnk_cln[, .(age_at_dx, follow_up_days_from_dx, total_claim_cost_sum)]))
cat("Negative age_at_dx count:", lnk_cln[age_at_dx < 0, .N], "\n")
cat("Negative follow_up_days_from_dx count:", lnk_cln[follow_up_days_from_dx < 0, .N], "\n")
cat("Missing n_encounters after merge:", lnk_cln[is.na(n_encounters), .N], "\n")