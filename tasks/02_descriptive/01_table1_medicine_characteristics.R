rm(list = ls())
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
source("tasks/02_descriptive/helpers/country_scope.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
})

# Section 4.1 rebuild:
# Medicine and sample characteristics table under data/final/description

# Medicine characteristics have one source; study scope comes from outcomes.
source("tasks/helpers/drug_metadata.R")
PATH_RAW_INFO <- Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
PATH_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_USD <- file.path(OUTCOME_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")

OUT_DIR <- Sys.getenv("COHORT_TABLE1_OUTPUT_DIR", file.path(FINAL_DATA_ROOT, "description/tables/describe_medication_characteristics"))
OUT_FILE <- file.path(OUT_DIR, "table_1_describe_medication_characteristics.csv")

required_paths <- c(PATH_SU, PATH_USD, PATH_RAW_INFO)
missing_paths <- required_paths[!file.exists(required_paths)]
if (length(missing_paths) > 0) {
  stop(paste("Missing required file(s):", paste(missing_paths, collapse = "; ")))
}

fmt_n_pct <- function(n_without, n_total) {
  ifelse(n_total > 0, sprintf("%d (%.1f)", n_without, 100 * n_without / n_total), "0 (NA)")
}

header_row <- function(x) {
  data.frame(
    characteristics = x,
    value = NA_character_,
    `N (%) of medications without ESMO-MCBS benefit` = NA_character_,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

summarize_group <- function(df, label) {
  n_med <- n_distinct(df$drug_key)
  n_without <- sum(df$no_esmo2_benefit == 1L, na.rm = TRUE)
  data.frame(
    characteristics = label,
    value = as.character(n_med),
    `N (%) of medications without ESMO-MCBS benefit` = fmt_n_pct(n_without, n_med),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

extract_year <- function(x) {
  suppressWarnings(as.integer(str_extract(str_squish(as.character(x)), "(19|20)\\d{2}")))
}

fmt_median_iqr <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  q <- stats::quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE)
  sprintf("%.0f (%.0f–%.0f)", q[2], q[1], q[3])
}

summarize_binary_yes <- function(df, var, label_yes) {
  df %>%
    filter(.data[[var]] == 1L) %>%
    summarize_group(label_yes)
}

# One record per medicine, using the audited metadata without rematching names.
raw_info <- read_drug_metadata(PATH_RAW_INFO)
med_base <- raw_info %>%
  transmute(
    drug_key = drug_std,
    tumor_stage = confirmed_stage_or_disease_status,
    treatment_setting = confirmed_treatment_line_or_setting,
    tumor_category = analysis_disease_category,
    tumor_group = analysis_tumour_group,
    fda_approved_date = fda_initial_approval_date,
    ema_approved_date = ema_initial_approval_date,
    no_esmo2_benefit = if_else(scb_category == "without benefit", 1L, 0L),
    across(all_of(REGULATORY_FIELDS), as.integer)
  )
for (date_field in c("fda_approved_date", "ema_approved_date")) {
  dates <- as.Date(med_base[[date_field]], format = "%Y-%m-%d")
  if (anyNA(dates)) stop("Missing or invalid metadata date: ", date_field)
}
n_meds_total <- nrow(med_base)
n_without_total <- sum(med_base$no_esmo2_benefit)

# Count unique analytical pairs, including zero and negative outcomes.
read_scope_pairs <- function(path) {
  x <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE) %>%
    transmute(drug_key = drug, country)
  if (anyNA(x) || any(x$drug_key == "") || any(x$country == "") || anyDuplicated(x)) {
    stop("Missing or duplicate drug-country keys in: ", path)
  }
  x
}
scope_pairs <- bind_rows(read_scope_pairs(PATH_SU), read_scope_pairs(PATH_USD)) %>%
  distinct() %>%
  filter(!country %in% c("WEST AFRICA", "CENTRAL AMERICA"),
         !is_excluded_other_country(country))
if (!setequal(scope_pairs$drug_key, med_base$drug_key)) {
  stop("Table 1 metadata and outcome medicine lists differ; rebuild/verify inputs.")
}
n_countries <- n_distinct(scope_pairs$country)
n_observations <- nrow(scope_pairs)

block_a <- bind_rows(
  header_row("Study scope"),
  data.frame(
    characteristics = c(
      "Medicines included, n",
      "Countries included, n",
      "Country-medication observations, n",
      "FDA approval year, median (Q1–Q3)",
      "EMA approval year, median (Q1–Q3)"
    ),
    value = c(
      as.character(n_meds_total),
      as.character(n_countries),
      as.character(n_observations),
      fmt_median_iqr(extract_year(med_base$fda_approved_date)),
      fmt_median_iqr(extract_year(med_base$ema_approved_date))
    ),
    `N (%) of medications without ESMO-MCBS benefit` = c(
      fmt_n_pct(n_without_total, n_meds_total),
      NA_character_, NA_character_, NA_character_, NA_character_
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
)

block_b <- bind_rows(
  header_row("Tumor category"),
  summarize_group(filter(med_base, tumor_group == "Solid tumor"), "Solid tumors"),
  summarize_group(filter(med_base, tumor_category == "Lung"), "  Lung"),
  summarize_group(filter(med_base, tumor_category == "Skin"), "  Skin"),
  summarize_group(filter(med_base, tumor_category == "Genitourinary system"), "  Genitourinary system"),
  summarize_group(filter(med_base, tumor_category == "Gastrointestinal system"), "  Gastrointestinal system"),
  summarize_group(filter(med_base, tumor_category == "Breast"), "  Breast"),
  summarize_group(filter(med_base, tumor_category == "Tumour Agnostic"), "  Tumour agnostic"),
  summarize_group(filter(med_base, tumor_category == "Solid tumor-others"), "  Other solid tumors"),
  summarize_group(filter(med_base, tumor_group == "Hematologic tumor"), "Hematologic tumors"),
  summarize_group(filter(med_base, tumor_category == "Leukemia"), "  Leukemia"),
  summarize_group(filter(med_base, tumor_category == "Lymphoma"), "  Lymphoma"),
  summarize_group(filter(med_base, tumor_category == "Multiple myeloma"), "  Multiple myeloma"),
  summarize_group(filter(med_base, tumor_category == "Hematologic tumors-others"), "  Other hematologic tumors")
)

# Aggregate confirmed classifications, retaining detailed source fields unchanged.
classify_stage_group <- function(stage, setting) {
  if (length(stage) != length(setting) || anyNA(stage) || anyNA(setting) ||
      any(trimws(stage) == "") || any(trimws(setting) == ""))
    stop("Missing confirmed stage or treatment setting")
  stage <- str_to_lower(stage)
  setting <- str_to_lower(setting)
  advanced <- "Metastatic/advanced/relapsed or refractory/previously treated"
  early <- "First line/newly diagnosed/non-metastatic/early-stage"
  case_when(
    stage == "other" ~ "Other", # Explicit author classification takes precedence.
    str_detect(stage, "non-metastatic|early-stage") ~ early,
    str_detect(stage, "metastatic|advanced|relapsed|refractory|recurrent") ~ advanced,
    setting %in% c("first-line", "newly diagnosed") ~ early,
    str_detect(setting, "^at least [0-9]+ prior|^[0-9]+[–-][0-9]+ prior|^previously treated") ~ advanced,
    TRUE ~ "Other"
  )
}

med_with_stage <- med_base %>%
  mutate(stage_group = classify_stage_group(tumor_stage, treatment_setting))
stage_groups <- c("Metastatic/advanced/relapsed or refractory/previously treated",
                  "First line/newly diagnosed/non-metastatic/early-stage", "Other")
block_c <- bind_rows(
  header_row("Tumor stage"),
  bind_rows(lapply(stage_groups, function(category)
    summarize_group(filter(med_with_stage, stage_group == category), category)))
)
stopifnot(sum(as.integer(block_c$value), na.rm=TRUE) == nrow(med_base))

block_d <- bind_rows(
  header_row("Regulatory characteristics"),
  summarize_binary_yes(med_base, "breakthrough", "Breakthrough therapy designation: Yes"),
  summarize_binary_yes(med_base, "fasttrack", "Fast track: Yes"),
  summarize_binary_yes(med_base, "priority_review", "Priority review: Yes"),
  summarize_binary_yes(med_base, "orphan_designation", "Orphan drug designation")
)

block_e <- bind_rows(
  header_row("Approval pathway"),
  summarize_binary_yes(med_base, "accelerated_approval", "Accelerated approval: Yes")
)

table_1 <- bind_rows(block_a, block_b, block_c, block_d, block_e)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write.csv(table_1, OUT_FILE, row.names = FALSE, na = "")

cat("Saved:", OUT_FILE, "\n")
cat("Rows:", nrow(table_1), "\n")
