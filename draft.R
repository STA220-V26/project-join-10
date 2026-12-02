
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


library(targets)
library(data.table)

pat_cln <- tar_read(patients_clean)
cond_cln <- tar_read(conditions_clean)
enc_cln <- tar_read(encounters_clean)
lnk_cln <- tar_read(cohort_linked)

# 1. Top 20 condition descriptions (>= 1975)
top_cond <- cond_cln[, .(
  n_records = .N,
  n_patients = uniqueN(patient_id),
  pct_records = round(100 * .N / nrow(cond_cln), 2)
), by = description][order(-n_records)][1:20]
print(top_cond)

# 2. Missingness & key distributions in patients_clean
print(pat_cln[, .(
  n = .N,
  na_deathdate = sum(is.na(deathdate)),
  na_income = sum(is.na(income)),
  min_income = min(income, na.rm = TRUE),
  median_income = median(income, na.rm = TRUE),
  max_income = max(income, na.rm = TRUE),
  median_expenses = median(healthcare_expenses, na.rm = TRUE),
  max_expenses = max(healthcare_expenses, na.rm = TRUE)
)])
print(pat_cln[, .N, by = gender])
print(pat_cln[, .N, by = age_group <- fcase(
  is.na(deathdate), "Alive/Censored",
  !is.na(deathdate), "Deceased"
)])

# 3. Encounter class & claim cost summary (>= 1975)
print(enc_cln[, .(
  n_enc = .N,
  n_patients = uniqueN(patient_id),
  median_cost = median(total_claim_cost, na.rm = TRUE),
  iqr_cost = IQR(total_claim_cost, na.rm = TRUE),
  max_cost = max(total_claim_cost, na.rm = TRUE)
), by = encounterclass][order(-n_enc)])

# 4. Age group & censoring breakdown in cohort_linked
print(lnk_cln[, .(
  n_rows = .N,
  n_patients = uniqueN(patient_id),
  median_age_dx = round(median(age_at_dx, na.rm = TRUE), 1),
  median_fu_years = round(median(follow_up_days_from_dx, na.rm = TRUE) / 365.25, 1),
  pct_censored = round(100 * mean(is_censored, na.rm = TRUE), 1)
), by = age_group])



targets::tar_read(tbl_cohort_summary)
print(targets::tar_read(fig_annual_trends))
targets::tar_read(tbl_top_clinical)
print(targets::tar_read(fig_km_survival))
print(targets::tar_read(fig_cost_by_class))

targets::tar_read(tbl_cohort_summary)
print(targets::tar_read(fig_annual_trends))
targets::tar_read(tbl_top_clinical)
print(targets::tar_read(fig_cost_by_class))
print(targets::tar_read(fig_km_survival))