rm(list = ls())
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
COHORT_ROOT <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

# Section 1 rebuild:
# - use the generated two-year cohort as the master included-medicine list
# - match included medicines to MIDAS using harmonised names and explicit alias rules
# - aggregate to drug-country quarterly panels
# - write the protocol-level MIDAS targets under data/final/

PATH_DRUG_INFO <- "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv"
PATH_MIDAS <- "data/raw/MIDAS_cancer_raw/MIDAS_CANCER_FINAL.csv"
PATH_MIDAS_EXTRA <- "data/raw/MIDAS_cancer_raw/MIDAS-CANCER.csv"

OUT_DIR <- Sys.getenv("COHORT_MIDAS_OUTPUT_DIR", file.path(FINAL_DATA_ROOT, "midas_process"))
OUT_SU <- file.path(OUT_DIR,"midas_target_standard_units.csv")
OUT_USD <- file.path(OUT_DIR,"midas_target_usd_mnf.csv")
normalize_drug_name <- function(x) {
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

to_numeric_metric <- function(x) {
  x_chr <- as.character(x)
  is_paren_neg <- grepl("^[[:space:]]*\\(.*\\)[[:space:]]*$", x_chr)
  clean_x <- gsub("[^0-9.\\-]", "", x_chr)
  num <- suppressWarnings(as.numeric(clean_x))
  num[is_paren_neg & !is.na(num)] <- -abs(num[is_paren_neg & !is.na(num)])
  num
}

ordered_metric_cols <- function(df, metric_suffix) {
  metric_cols <- names(df)[str_detect(names(df), paste0("^Q[1-4]\\.[0-9]{4}_", metric_suffix, "$"))]
  parts <- str_match(metric_cols, "^Q([1-4])\\.([0-9]{4})_(.+)$")
  tibble(
    col = metric_cols,
    quarter = as.integer(parts[, 2]),
    year = as.integer(parts[, 3])
  ) %>%
    arrange(year, quarter) %>%
    pull(col)
}

aggregate_metric_df <- function(df) {
  metric_cols <- names(df)[str_detect(names(df), "^Q[1-4]\\.[0-9]{4}$")]

  df %>%
    mutate(across(all_of(metric_cols), to_numeric_metric)) %>%
    group_by(drug, country) %>%
    summarise(across(all_of(metric_cols), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
}

zero_to_na <- function(df) {
  metric_cols <- names(df)[str_detect(names(df), "^Q[1-4]\\.[0-9]{4}$")]
  df %>%
    mutate(across(all_of(metric_cols), ~ ifelse(.x == 0, NA_real_, .x)))
}

cohort <- read_csv(Sys.getenv("COHORT_ELIGIBLE_PATH", file.path(COHORT_ROOT, "main_2y/eligible_drugs.csv")), show_col_types=FALSE)
stopifnot(all(cohort$analysis_ready), !anyDuplicated(cohort$drug_std))
targets <- cohort %>% transmute(target_drug=normalize_drug_name(drug_std)) %>% distinct()
EXPECTED_COHORT_SIZE <- nrow(cohort)

if (nrow(targets) != EXPECTED_COHORT_SIZE) {
  stop(
    "Expected ", EXPECTED_COHORT_SIZE,
    " drugs in the final cohort file, but found ", nrow(targets), "."
  )
}

read_midas_file <- function(path) {
  midas_df <- read.csv(
    file = path,
    check.names = FALSE,
    fileEncoding = "UTF-8",
    stringsAsFactors = FALSE
  )

  if (any(names(midas_df) == "")) {
    names(midas_df)[names(midas_df) == ""] <- "col_001"
  }

  midas_df %>%
    mutate(
      MOLECULE_STD = str_squish(str_to_upper(Molecule.List)),
      PRODUCT_STD = str_squish(str_to_upper(International.Product))
    )
}

midas <- read_midas_file(PATH_MIDAS)
midas_extra <- read_midas_file(PATH_MIDAS_EXTRA)

special_targets <- c(
  "BELANTAMAB MAFODOTIN",
  "PLUVICTO",
  "NANOLIPOSOMAL IRINOTECAN",
  "DINUTUXIMAB BETA",
  "DAUNORUBICIN CYTARABINE",
  "LUTETIUM LU 177 DOTATATE",
  "NIVOLUMAB RELATLIMAB OPDUALAG",
  "TRIFLURIDINE TIPIRACIL"
)

general_targets <- setdiff(targets$target_drug, special_targets)

general_matches <- midas %>%
  filter(MOLECULE_STD %in% general_targets) %>%
  mutate(target_drug = MOLECULE_STD)

special_matches <- bind_rows(
  midas %>%
    filter(PRODUCT_STD == "PLUVICTO" | str_detect(MOLECULE_STD, fixed("VIPIVOTIDE"))) %>%
    mutate(target_drug = "PLUVICTO"),
  midas %>%
    filter(PRODUCT_STD == "ONIVYDE") %>%
    mutate(target_drug = "NANOLIPOSOMAL IRINOTECAN"),
  midas %>%
    filter(MOLECULE_STD %in% c("DINUTUXIMAB", "DINUTUXIMAB BETA")) %>%
    mutate(target_drug = "DINUTUXIMAB BETA"),
  midas %>%
    filter(str_detect(MOLECULE_STD, fixed("DAUNORUBICIN")) & str_detect(MOLECULE_STD, fixed("CYTARABINE"))) %>%
    mutate(target_drug = "DAUNORUBICIN CYTARABINE"),
  midas %>%
    filter(str_detect(MOLECULE_STD, fixed("DOTATATE"))) %>%
    mutate(target_drug = "LUTETIUM LU 177 DOTATATE"),
  midas %>%
    filter(
      (str_detect(MOLECULE_STD, fixed("NIVOLUMAB")) & str_detect(MOLECULE_STD, fixed("RELATLIMAB"))) |
        PRODUCT_STD == "OPDUALAG"
    ) %>%
    mutate(target_drug = "NIVOLUMAB RELATLIMAB OPDUALAG"),
  midas %>%
    filter(str_detect(MOLECULE_STD, fixed("TRIFLURIDINE")) & str_detect(MOLECULE_STD, fixed("TIPIRACIL"))) %>%
    mutate(target_drug = "TRIFLURIDINE TIPIRACIL")
)

# Belantamab mafodotin is absent from MIDAS_CANCER_FINAL.csv but present in the
# broader raw MIDAS-CANCER.csv extract, so retrieve it explicitly from there.
belantamab_matches <- midas_extra %>%
  filter(MOLECULE_STD == "BELANTAMAB MAFODOTIN" | PRODUCT_STD == "BLENREP") %>%
  mutate(target_drug = "BELANTAMAB MAFODOTIN")

midas_target_records <- bind_rows(
  general_matches %>% mutate(across(everything(), as.character)),
  special_matches %>% mutate(across(everything(), as.character)),
  belantamab_matches %>% mutate(across(everything(), as.character))
) %>%
  filter(target_drug %in% targets$target_drug) %>%
  distinct()

matched_targets <- midas_target_records %>%
  distinct(target_drug) %>%
  pull(target_drug)
missing_targets <- setdiff(targets$target_drug, matched_targets)

if (length(missing_targets) > 0) {
  stop("No MIDAS records found for cohort drug(s): ", paste(missing_targets, collapse = ", "))
}

usd_cols <- ordered_metric_cols(midas_target_records, "USD\\.MNF")
su_cols <- ordered_metric_cols(midas_target_records, "Standard\\.Units")

usd_mnf_df <- midas_target_records %>%
  transmute(
    drug = target_drug,
    country = normalize_country(Country),
    across(all_of(usd_cols))
  ) %>%
  rename_with(~ str_replace(.x, "_USD\\.MNF$", ""), .cols = all_of(usd_cols)) %>%
  aggregate_metric_df() %>%
  zero_to_na()

standard_units_df <- midas_target_records %>%
  transmute(
    drug = target_drug,
    country = normalize_country(Country),
    across(all_of(su_cols))
  ) %>%
  rename_with(~ str_replace(.x, "_Standard\\.Units$", ""), .cols = all_of(su_cols)) %>%
  aggregate_metric_df() %>%
  zero_to_na()

if (n_distinct(standard_units_df$drug) != EXPECTED_COHORT_SIZE ||
    n_distinct(usd_mnf_df$drug) != EXPECTED_COHORT_SIZE) {
  stop("The constructed MIDAS target panels do not match the eligible cohort.")
}

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

write.csv(
  usd_mnf_df,
  file = OUT_USD,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

write.csv(
  standard_units_df,
  file = OUT_SU,
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

cat("Saved:\n")
cat("-", OUT_SU, "\n")
cat("-", OUT_USD, "\n")
