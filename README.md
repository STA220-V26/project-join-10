# STA220 — ECS4 Health Data Project

In this exploratory data analysis of a 1975+ synthetic electronic health record (EHR) cohort, we examined longitudinal record trends by category, encounter claim costs across care settings, and follow-up patterns after patients' first clinical record.

## Project Structure

```text
.
├── _targets.R          # {targets} pipeline definition (ingestion, cleaning, tables, figures)
├── R/
│   └── functions.R     # Helper functions for data preparation, linkage, and visualization
├── report.qmd          # Quarto report source (rendered via Typst)
├── report.pdf          # Rendered final PDF report
├── report.html         # Rendered HTML output
└── README.md           # Project overview and reproduction instructions
├── .gitignore          # Git ignore rules
├── draft.R             # Personal exploratory script
```

## Prerequisites

* **R** with the following packages installed:
  * Pipeline & data wrangling: `targets`, `data.table`, `tidyverse`, `duckplyr`, `janitor`, `fs`, `curl`, `zip`
  * Tables & plotting: `gt`, `ggplot2`, `scales`, `survival`, `ggsurvfit`
* **Quarto** (for rendering `report.pdf`)

## How to Reproduce

Run the `{targets}` pipeline from the project root in R to download the raw Synthea archive, convert tables to Parquet, build the analytic datasets, and cache all five tables/figures:
```r
targets::tar_make()
```

## Pipeline Outputs

* `tbl_cohort_summary`: Baseline summary table
* `fig_annual_trends`: Annual record counts across Clinical / Health Condition, Social / SDOH, and Administrative / Routine categories
* `tbl_top_clinical`: Top eight most frequent records in Clinical / Health Condition
* `fig_cost_by_class`: Distribution of per-encounter claim costs by care setting
* `fig_km_survival`: Kaplan–Meier curve of observed survival following each patient's first clinical record
