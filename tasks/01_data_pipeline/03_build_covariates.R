rm(list = ls())
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
COHORT_ROOT <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
  library(tidyr)
})

source("tasks/helpers/drug_metadata.R")
PATH_DRUG_INFO <- Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
PATH_COUNTRY_ISO <- "data/raw/country_metrics/country_iso3_map.csv"
PATH_WB_GN <- "data/raw/country_metrics/wb_gn_2014_2024.csv"
PATH_CHE_GDP_RAW <- "data/raw/health_expenditure/Current_health_expenditure_%_of_GDP.csv"
OUT_DIR <- Sys.getenv("COHORT_COVARIATE_OUTPUT_DIR", file.path(FINAL_DATA_ROOT, "covariate_construction"))
OUT_ESMO <- file.path(OUT_DIR, "drug_updated_score.csv")
OUT_ORPHAN <- file.path(OUT_DIR, "drug_orphan_designation.csv")
OUT_DISEASE <- file.path(OUT_DIR, "drug_disease_category.csv")
OUT_DALY <- file.path(OUT_DIR, "drug_country_year_log_daly.csv")
OUT_GNI <- file.path(OUT_DIR, "drug_country_log_gni.csv")
OUT_CHEX <- file.path(OUT_DIR, "drug_country_current_health_expenditure_gdp.csv")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

normalize_drug <- function(x) {
  x %>%
    iconv(from = "", to = "ASCII//TRANSLIT") %>%
    str_to_upper() %>%
    str_replace_all("\\(.*?\\)", " ") %>%
    str_replace_all("[-+/,]", " ") %>%
    str_replace_all("[^A-Z0-9 ]", " ") %>%
    str_squish()
}

normalize_country <- function(x) {
  x_key <- x %>%
    str_to_upper() %>%
    str_replace_all("[\r\n\t]+", " ") %>%
    str_squish()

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

fill_missing_by_nearest_year <- function(wide_df, year_cols) {
  year_int <- suppressWarnings(as.integer(year_cols))

  fill_one_row <- function(v) {
    v <- suppressWarnings(as.numeric(v))
    if (all(is.na(v))) return(v)
    known_idx <- which(!is.na(v))
    miss_idx <- which(is.na(v))
    if (length(miss_idx) == 0) return(v)
    for (i in miss_idx) {
      dist <- abs(year_int[known_idx] - year_int[i])
      best <- known_idx[order(dist, year_int[known_idx])[1]]
      v[i] <- v[best]
    }
    v
  }

  filled <- wide_df
  filled_vals <- t(apply(filled[, year_cols, drop = FALSE], 1, fill_one_row))
  filled[, year_cols] <- filled_vals
  filled
}

read_wb_raw_wide <- function(path, year_cols) {
  wb <- read.csv(path, skip = 4, check.names = FALSE, stringsAsFactors = FALSE)
  nm <- names(wb)
  bad <- is.na(nm) | nm == ""
  if (any(bad)) {
    nm[bad] <- paste0("unnamed_", which(bad))
    names(wb) <- make.unique(nm)
  }
  wb %>%
    transmute(
      iso3c = `Country Code`,
      across(all_of(year_cols))
    )
}

drug_info <- read_drug_metadata(PATH_DRUG_INFO) %>%
  mutate(molecule_std = normalize_drug(drug_std))

# Retain the audited classification, including 4A/5A notation.
esmo_out <- drug_info %>%
  transmute(molecule_std, score = esmo_mcbs_score, ESMO_benefit = scb_category)

write.csv(esmo_out, OUT_ESMO, row.names = FALSE, na = "", fileEncoding = "UTF-8")

# 3.2 and 3.4 Disease category / DALY
disease_daly_status <- system2(
  "Rscript",
  c("tasks/01_data_pipeline/03a_build_disease_daly_covariates.R"),
  env = paste0("COHORT_DALY_OUTPUT_DIR=", shQuote(OUT_DIR))
)

if (disease_daly_status != 0L) {
  stop("03a_build_disease_daly_covariates.R failed with status ", disease_daly_status)
}

missing_disease_daly_outputs <- c(OUT_DISEASE, OUT_DALY)[
  !file.exists(c(OUT_DISEASE, OUT_DALY))
]

if (length(missing_disease_daly_outputs) > 0L) {
  stop(
    "03a_build_disease_daly_covariates.R did not create: ",
    paste(missing_disease_daly_outputs, collapse = ", ")
  )
}

# 3.3 Orphan status
orphan_out <- drug_info %>%
  transmute(
    drug_molecule_name = drug_std,
    orphan_drug_designation = as.integer(orphan_designation)
  )

write.csv(orphan_out, OUT_ORPHAN, row.names = FALSE, na = "", fileEncoding = "UTF-8")

# 3.5 Economic covariates
base_panel <- read.csv(OUT_DALY, check.names = FALSE, stringsAsFactors = FALSE) %>%
  transmute(
    molecule_std,
    country,
    first_approval_year = suppressWarnings(as.integer(first_approval_year)),
    country_key = normalize_country(country)
  ) %>%
  distinct()

iso_map <- read.csv(PATH_COUNTRY_ISO, check.names = FALSE, stringsAsFactors = FALSE) %>%
  transmute(country_key = normalize_country(country_std), iso3c) %>%
  distinct()

panel_iso <- base_panel %>%
  left_join(iso_map, by = "country_key")

gn_wide <- read.csv(PATH_WB_GN, check.names = FALSE, stringsAsFactors = FALSE)
gn_year_cols <- names(gn_wide)[str_detect(names(gn_wide), "^[0-9]{4}$")]
gn_long <- gn_wide %>%
  fill_missing_by_nearest_year(gn_year_cols) %>%
  pivot_longer(
    cols = all_of(gn_year_cols),
    names_to = "year",
    values_to = "gn_value"
  ) %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    gn_value = suppressWarnings(as.numeric(gn_value))
  )

gni_out <- panel_iso %>%
  left_join(gn_long, by = c("iso3c", "first_approval_year" = "year")) %>%
  transmute(
    molecule_std,
    country,
    first_approval_year,
    log_gni = if_else(!is.na(gn_value) & gn_value > 0, log(gn_value), NA_real_)
  ) %>%
  distinct() %>%
  arrange(molecule_std, country)

write.csv(gni_out, OUT_GNI, row.names = FALSE, na = "", fileEncoding = "UTF-8")

YEAR_COLS <- as.character(2014:2024)
che_wide <- read_wb_raw_wide(PATH_CHE_GDP_RAW, YEAR_COLS)
che_long <- che_wide %>%
  fill_missing_by_nearest_year(YEAR_COLS) %>%
  pivot_longer(
    cols = all_of(YEAR_COLS),
    names_to = "year",
    values_to = "current_health_expenditure_gdp"
  ) %>%
  mutate(
    year = suppressWarnings(as.integer(year)),
    current_health_expenditure_gdp = suppressWarnings(as.numeric(current_health_expenditure_gdp))
  )

che_out <- panel_iso %>%
  left_join(che_long, by = c("iso3c", "first_approval_year" = "year")) %>%
  transmute(
    molecule_std,
    country,
    first_approval_year,
    current_health_expenditure_gdp
  ) %>%
  distinct() %>%
  arrange(molecule_std, country)

write.csv(che_out, OUT_CHEX, row.names = FALSE, na = "", fileEncoding = "UTF-8")

cat("Saved:\n")
cat("-", OUT_ESMO, "\n")
cat("-", OUT_ORPHAN, "\n")
cat("-", OUT_DISEASE, "\n")
cat("-", OUT_DALY, "\n")
cat("-", OUT_GNI, "\n")
cat("-", OUT_CHEX, "\n")
