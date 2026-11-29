rm(list = ls())
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
COHORT_ROOT <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")

library(readr)
library(dplyr)
library(stringr)

# Centralize file paths used by this script.
source("tasks/helpers/drug_metadata.R")
PATH_DRUG_INFO_RAW <- Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
PATH_DRUG_DATES_RAW <- Sys.getenv("COHORT_ELIGIBLE_PATH", file.path(COHORT_ROOT, "main_2y/eligible_drugs.csv"))
stopifnot(all(read.csv(PATH_DRUG_DATES_RAW)$analysis_ready))
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
PATH_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_USD <- file.path(OUTCOME_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")
PATH_DALY_MAIN <- "data/raw/cancer_daly_20260217/cancer_daly.csv"
PATH_DALY_SUPP <- "data/raw/cancer_daly_20260217/cancer_daly_supplementary.csv"
PATH_DALY_SUPP2 <- "data/raw/cancer_daly_20260217/cancer_daly_supplementary_2.csv"
COVARIATE_OUT_DIR <- Sys.getenv("COHORT_DALY_OUTPUT_DIR", file.path(FINAL_DATA_ROOT, "covariate_construction"))
PATH_OUT_DISEASE <- file.path(COVARIATE_OUT_DIR,"drug_disease_category.csv")
PATH_OUT_LOG_DALY <- file.path(COVARIATE_OUT_DIR,"drug_country_year_log_daly.csv")

# Normalize text to comparable uppercase keys.
normalize_text <- function(x) {
  x %>%
    str_to_upper() %>%
    str_replace_all("[\r\n\t]+", " ") %>%
    str_replace_all("[‐–—-]", " ") %>%
    str_replace_all("[^A-Z0-9 ]", " ") %>%
    str_squish()
}

# Normalize country aliases to DALY location keys.
normalize_country <- function(x) {
  x_key <- normalize_text(x)
  case_when(
    x_key %in% c("US", "U S", "USA", "U S A", "UNITED STATES") ~ "UNITED STATES OF AMERICA",
    x_key %in% c("UK", "U K", "GREAT BRITAIN", "BRITAIN") ~ "UNITED KINGDOM",
    x_key %in% c("KOREA", "SOUTH KOREA") ~ "REPUBLIC OF KOREA",
    x_key %in% c("UAE", "U A E") ~ "UNITED ARAB EMIRATES",
    x_key %in% c("CZECH REPUBLIC") ~ "CZECHIA",
    x_key %in% c("RUSSIA") ~ "RUSSIAN FEDERATION",
    x_key %in% c("TURKEY") ~ "TURKIYE",
    x_key %in% c("VIETNAM") ~ "VIET NAM",
    x_key %in% c("BOSNIA") ~ "BOSNIA AND HERZEGOVINA",
    x_key %in% c("TAIWAN PROVINCE OF CHINA") ~ "TAIWAN",
    TRUE ~ x_key
  )
}

# Load and prepare drug-level baseline table from raw source.
drug_base <- read_drug_metadata(PATH_DRUG_INFO_RAW) %>%
  mutate(molecule_std = normalize_text(drug_std))
cohort_keys <- normalize_text(read_csv(PATH_DRUG_DATES_RAW, show_col_types = FALSE)$drug_std)
if (!setequal(drug_base$molecule_std, cohort_keys)) {
  stop("Rebuilt metadata and eligible cohort differ; regenerate/verify the cohort before covariates.")
}

if (nrow(drug_base) == 0) {
  stop("No target drugs found in raw drug info.")
}

# Build and save disease-category output.
disease_category_df <- drug_base %>%
  transmute(
    molecule_std,
    disease_category = analysis_disease_category,
    tumor_grouping = analysis_tumour_group
  ) %>%
  mutate(
    tumor_group_binary = case_when(
      tumor_grouping == "Hematologic tumor" ~ 0L,
      tumor_grouping == "Solid tumor" ~ 1L,
      TRUE ~ NA_integer_
    )
  ) %>%
  distinct() %>%
  arrange(molecule_std)

# Reuse the outcome population and index timing; do not reconstruct MIDAS matches.
read_outcome_keys <- function(path) {
  x <- read_csv(path, show_col_types = FALSE) %>%
    transmute(
      molecule_std = normalize_text(drug),
      country = normalize_country(country),
      first_approval_quarter,
      first_approval_year = as.integer(first_approval_year)
    )
  if (anyNA(x) || anyDuplicated(x[c("molecule_std", "country")])) {
    stop("Missing keys/timing or duplicate drug-country pairs in: ", path)
  }
  if (any(!str_detect(x$first_approval_quarter, "^[0-9]{4}\\.Q[1-4]$")) ||
      any(as.integer(substr(x$first_approval_quarter, 1, 4)) != x$first_approval_year)) {
    stop("Invalid or inconsistent index year/quarter in: ", path)
  }
  x
}

drug_country_approval <- bind_rows(read_outcome_keys(PATH_SU), read_outcome_keys(PATH_USD)) %>%
  distinct()
if (anyDuplicated(drug_country_approval[c("molecule_std", "country")])) {
  stop("Consumption and expenditure outcomes disagree on index timing.")
}
if (!setequal(drug_country_approval$molecule_std, cohort_keys)) {
  stop("Outcome drugs differ from the eligible cohort; rebuild outcomes first.")
}
drug_country_approval <- drug_country_approval %>%
  mutate(country_key = normalize_country(country))

# Use the audited disease mapping, not inferred indication text.
drug_cause_map <- drug_base %>%
  transmute(
    molecule_std,
    tumour_subtype,
    daly_cause_name_target = analysis_daly_cause,
    daly_cause_key = normalize_text(analysis_daly_cause)
  )

# Load DALY raw files and prepare unique Rate reference.
country_daly <- bind_rows(
  read.csv(PATH_DALY_MAIN, check.names = FALSE, stringsAsFactors = FALSE),
  read.csv(PATH_DALY_SUPP, check.names = FALSE, stringsAsFactors = FALSE),
  read.csv(PATH_DALY_SUPP2, check.names = FALSE, stringsAsFactors = FALSE)
) %>%
  distinct()

if (anyNA(country_daly[c("measure_name", "sex_name", "age_name")]) ||
    any(country_daly$measure_name != "DALYs (Disability-Adjusted Life Years)") ||
    any(country_daly$sex_name != "Both") || any(country_daly$age_name != "All ages")) {
  stop("DALY inputs must contain DALYs for both sexes and all ages only.")
}

daly_ref <- country_daly %>%
  transmute(
    country_key = normalize_country(location_name),
    year = suppressWarnings(as.integer(year)),
    cause_key = normalize_text(cause_name),
    metric_name,
    daly_val = suppressWarnings(as.numeric(val))
  ) %>%
  filter(metric_name == "Rate")
if (!nrow(daly_ref) || anyDuplicated(daly_ref[c("country_key", "year", "cause_key")])) {
  stop("DALY rate reference must be nonempty and unique by country, year and cause.")
}

# Join DALY rate and compute log(DALY) for positive rates.
log_daly_df <- drug_country_approval %>%
  left_join(drug_cause_map, by = "molecule_std") %>%
  left_join(
    daly_ref,
    by = c(
      "country_key" = "country_key",
      "first_approval_year" = "year",
      "daly_cause_key" = "cause_key"
    )
  ) %>%
  transmute(
    molecule_std,
    country,
    tumour_subtype,
    daly_cause_name_target,
    first_approval_quarter,
    first_approval_year,
    log_daly = if_else(!is.na(daly_val) & daly_val > 0, log(daly_val), NA_real_)
  ) %>%
  distinct() %>%
  arrange(molecule_std, country)

# Export final disease outputs.
dir.create(dirname(PATH_OUT_DISEASE), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(PATH_OUT_LOG_DALY), recursive = TRUE, showWarnings = FALSE)

write.csv(
  disease_category_df,
  PATH_OUT_DISEASE,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

write.csv(
  log_daly_df,
  PATH_OUT_LOG_DALY,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

