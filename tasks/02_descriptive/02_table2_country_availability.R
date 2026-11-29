rm(list = ls())
source("tasks/02_descriptive/helpers/country_scope.R")
source("tasks/helpers/drug_metadata.R")
suppressPackageStartupMessages({library(dplyr); library(readr); library(stringr)})

DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(DATA_ROOT, "outcome_construction"))
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"
PATH_OTHER_REF <- "data/raw/country_name/other_country_name_list.csv"
PATH_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_METADATA <- Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
PATH_INCOME <- Sys.getenv("COUNTRY_INCOME_PATH", "data/raw/population_2024/country_income.csv")
OUT_DIR <- Sys.getenv("COHORT_AVAILABILITY_OUTPUT_DIR", file.path(DATA_ROOT, "description/tables/country_availability_summary"))
SUMMARY_DIR <- Sys.getenv("COHORT_AVAILABILITY_SUMMARY_DIR", file.path(DATA_ROOT, "description/tables/describe_country_availability_summary"))
EXCLUDED_COUNTRIES <- c("WEST AFRICA", "CENTRAL AMERICA", "MIDDLE AMERICA")

normalize_country <- function(x) {
  x <- str_to_upper(x)
  x <- str_replace_all(x, "[[:space:]]+", " ")
  x <- str_trim(x)
  case_when(
    x %in% c("UNITED STATES", "UNITED STATES OF AMERICA", "US", "USA") ~ "US",
    x %in% c("UNITED KINGDOM", "U.K.", "GB", "GREAT BRITAIN", "UK") ~ "UK",
    x == "CZECHIA" ~ "CZECH REPUBLIC",
    x %in% c("RUSSIAN FEDERATION", "RUSSIA") ~ "RUSSIAN FEDERATION",
    x %in% c("SOUTH KOREA", "KOREA, REP.", "KOREA REPUBLIC OF", "REPUBLIC OF KOREA") ~ "REPUBLIC OF KOREA",
    x %in% c("HONG KONG SAR, CHINA", "HONG KONG, CHINA", "HONG KONG SAR CHINA") ~ "HONG KONG",
    x %in% c("TAIWAN, CHINA", "CHINESE TAIPEI") ~ "TAIWAN",
    x %in% c("SLOVAK REPUBLIC") ~ "SLOVAKIA",
    x %in% c("IRAN, ISLAMIC REP.", "IRAN ISLAMIC REPUBLIC OF") ~ "IRAN",
    x %in% c("TURKIYE", "TÜRKIYE", "TURKEY") ~ "TURKIYE",
    x %in% c("EGYPT, ARAB REP.") ~ "EGYPT",
    x %in% c("PUERTO RICO (US)") ~ "PUERTO RICO",
    x %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UNITED ARAB EMIRATES",
    TRUE ~ x
  )
}

# Use reference countries consistently, including countries with no recorded pairs.
read_countries <- function(path) {
  read_csv(path, show_col_types = FALSE) %>%
    transmute(country_name = normalize_country(country_name)) %>%
    filter(!is.na(country_name), country_name != "",
           !country_name %in% EXCLUDED_COUNTRIES,
           !is_excluded_other_country(country_name)) %>% distinct()
}
eu_us_ref <- read_countries(PATH_EU_US_REF)
other_ref <- read_countries(PATH_OTHER_REF)
if (length(intersect(eu_us_ref$country_name, other_ref$country_name)))
  stop("US/European and other-country reference lists overlap.")

# Availability denotes a recorded pair, not positive two-year consumption.
pairs <- read_csv(PATH_SU, show_col_types = FALSE) %>%
  transmute(country_name = normalize_country(country), drug = drug) %>%
  filter(!country_name %in% EXCLUDED_COUNTRIES, !is_excluded_other_country(country_name))
if (anyNA(pairs) || any(pairs$drug == "") || any(pairs$country_name == "") || anyDuplicated(pairs))
  stop("Missing or duplicate outcome drug-country keys.")
benefit <- read_drug_metadata(PATH_METADATA) %>%
  transmute(drug = drug_std, scb = scb_category)
if (!setequal(pairs$drug, benefit$drug))
  stop("Outcome and metadata medicine lists differ; rebuild/verify inputs.")
if (length(setdiff(pairs$country_name, c(eu_us_ref$country_name, other_ref$country_name))))
  stop("Outcome countries are missing from country reference lists.")

counts <- pairs %>% left_join(benefit, by = "drug") %>%
  group_by(country_name) %>% summarise(
    available = n_distinct(drug),
    without_scb = n_distinct(drug[scb == "without benefit"]), .groups = "drop")

income <- read_csv(PATH_INCOME, show_col_types = FALSE) %>%
  transmute(country_name = normalize_country(TableName), group = case_when(
    IncomeGroup == "High income" ~ "High-income",
    IncomeGroup %in% c("Upper middle income", "Lower middle income") ~ "Middle-income",
    IncomeGroup == "Low income" ~ "Low-income", TRUE ~ NA_character_)) %>%
  filter(country_name %in% other_ref$country_name) %>%
  mutate(group = if_else(country_name == "TAIWAN", "High-income", group)) %>% distinct()
if (anyDuplicated(income$country_name)) stop("Conflicting country income classifications.")
other_groups <- other_ref %>% left_join(income, by = "country_name") %>%
  mutate(group = if_else(country_name == "TAIWAN", "High-income", group))
if (anyNA(other_groups$group))
  stop("Missing income classification for: ", paste(other_groups$country_name[is.na(other_groups$group)], collapse = ", "))

# Keep numeric values through aggregation; format only the exported tables.
availability <- bind_rows(
  eu_us_ref %>% mutate(group = if_else(country_name == "US", "US", "EU")),
  other_groups
) %>% left_join(counts, by = "country_name") %>% mutate(
  available = coalesce(available, 0L), without_scb = coalesce(without_scb, 0L),
  percentage = if_else(available > 0, 100 * without_scb / available, NA_real_))
format_country_table <- function(x) {
  x %>% mutate(
    `N of available medications` = available,
    `n (percentage) without ESMO-MCBS 2 clinical benefit` = if_else(
      is.na(percentage), paste0(without_scb, " (NA)"), sprintf("%d (%.1f)", without_scb, round(percentage, 1)))
  ) %>% arrange(desc(available), country_name)
}
table_eu_us <- availability %>% filter(group %in% c("US", "EU")) %>%
  format_country_table() %>% select(country_name, `N of available medications`, `n (percentage) without ESMO-MCBS 2 clinical benefit`)
table_other <- availability %>% filter(!group %in% c("US", "EU")) %>%
  format_country_table() %>% select(country_name, income_level_group = group, `N of available medications`, `n (percentage) without ESMO-MCBS 2 clinical benefit`)
format_availability <- function(x) {
  if (all(is.na(x))) return(NA_character_)
  q <- quantile(x, c(.5, .25, .75), na.rm = TRUE, names = FALSE)
  sprintf("%.1f (%.1f-%.1f)", q[1], q[2], q[3])
}
availability_summary <- availability %>% group_by(group) %>% summarise(
  n_countries = n(),
  `N of available medications, median (Q1-Q3)` = format_availability(available),
  `N without ESMO-MCBS-2 benefit, median (Q1-Q3)` = format_availability(without_scb),
  `Percentage without ESMO-MCBS-2 benefit, median (Q1-Q3)` = format_availability(percentage),
  .groups = "drop"
) %>% arrange(match(group, c("US", "EU", "High-income", "Middle-income", "Low-income")))

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SUMMARY_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(table_eu_us, file.path(OUT_DIR, "country_summary_eu_us_esmo2.csv"))
write_csv(table_other, file.path(OUT_DIR, "country_summary_other_esmo2_income_group.csv"))
write_csv(availability_summary, file.path(SUMMARY_DIR, "table_2_country_medication_distribution_summary_4groups.csv"))
cat("Saved availability tables for", nrow(availability), "countries/regions.\n")
