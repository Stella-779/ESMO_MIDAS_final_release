rm(list = ls())

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readr)
})
source("tasks/helpers/utilisation_inputs.R")

# Section 2 rebuild:
# - construct SU and USD outcomes from MIDAS target panels
# - use the global index-date rule:
#   US -> FDA first approval date
#   European sample -> EMA first approval date
#   others -> earlier of FDA and EMA first approval date
# - match population by index year
# - use quarters index + 1 through index + 8

DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
COHORT_DIR <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")
PATH_SU <- file.path(DATA_ROOT, "midas_process/midas_target_standard_units.csv")
PATH_USD <- file.path(DATA_ROOT,"midas_process/midas_target_usd_mnf.csv")
PATH_DATES <- file.path(COHORT_DIR,"main_2y/eligible_drugs.csv")
stopifnot(all(read.csv(PATH_DATES)$analysis_ready))
PATH_POP <- "data/raw/country_metrics/wb_pop_2014_2024.csv"
PATH_POP_TAIWAN_UN <- "data/raw/country_metrics/unpopulation_dataportal_20260305122759.csv"
PATH_COUNTRY_ISO <- "data/raw/country_metrics/country_iso3_map.csv"
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"
PATH_INFLATION <- "data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv"

OUT_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(DATA_ROOT,"outcome_construction"))
OUT_SU <- file.path(OUT_DIR, "drug_country_su_per_10k_8q.csv")
OUT_USD <- file.path(OUT_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")
EXPECTED_COHORT_SIZE <- nrow(read.csv(PATH_DATES))

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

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

normalize_drug <- function(x) {
  x %>%
    iconv(from = "", to = "ASCII//TRANSLIT") %>%
    str_to_upper() %>%
    str_replace_all("\\(.*?\\)", " ") %>%
    str_replace_all("[-+/,]", " ") %>%
    str_replace_all("[^A-Z0-9 ]", " ") %>%
    str_squish()
}

quarter_label_to_index <- function(x) {
  x_chr <- str_squish(as.character(x))
  m_yq <- str_match(x_chr, "^(\\d{4})\\.Q([1-4])$")
  m_qy <- str_match(x_chr, "^Q([1-4])\\.(\\d{4})$")

  year_val <- if_else(!is.na(m_yq[, 1]), as.integer(m_yq[, 2]), as.integer(m_qy[, 3]))
  q_val <- if_else(!is.na(m_yq[, 1]), as.integer(m_yq[, 3]), as.integer(m_qy[, 2]))

  if_else(!is.na(year_val) & !is.na(q_val), year_val * 4L + q_val, NA_integer_)
}

parse_approval_date <- function(x) {
  x_chr <- str_squish(as.character(x))
  x_chr[x_chr == "" | str_to_upper(x_chr) == "NA"] <- NA_character_
  x_chr <- str_replace_all(x_chr, "[/.]", "-")
  x_chr <- case_when(
    str_detect(x_chr, "^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$") ~ x_chr,
    str_detect(x_chr, "^[0-9]{4}-[0-9]{1,2}$") ~ paste0(x_chr, "-01"),
    str_detect(x_chr, "^[0-9]{4}$") ~ paste0(x_chr, "-01-01"),
    TRUE ~ NA_character_
  )
  suppressWarnings(as.Date(x_chr))
}

date_to_quarter_label <- function(x) {
  x_date <- as.Date(x)
  year_val <- as.integer(format(x_date, "%Y"))
  month_val <- as.integer(format(x_date, "%m"))
  q_val <- ((month_val - 1L) %/% 3L) + 1L
  ifelse(!is.na(x_date), paste0(year_val, ".Q", q_val), NA_character_)
}

parse_usd <- function(x) {
  x <- as.character(x)
  x <- str_trim(x)
  x <- na_if(x, "")
  neg_paren <- str_detect(x, "^\\(.*\\)$")
  cleaned <- x %>%
    str_replace_all("[\\$,]", "") %>%
    str_replace_all("^\\((.*)\\)$", "\\1")
  out <- suppressWarnings(as.numeric(cleaned))
  if_else(neg_paren & !is.na(out), -out, out)
}

earlier_date <- function(a, b) {
  case_when(
    !is.na(a) & !is.na(b) ~ pmin(a, b),
    !is.na(a) & is.na(b) ~ a,
    is.na(a) & !is.na(b) ~ b,
    TRUE ~ as.Date(NA)
  )
}

eu_sample <- read_csv(PATH_EU_US_REF, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "") %>%
  distinct() %>%
  pull(country)
eu_sample <- setdiff(eu_sample, "UNITED STATES OF AMERICA")

country_iso <- read_csv(PATH_COUNTRY_ISO, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_std), iso3c) %>%
  distinct()

pop_long <- read_csv(PATH_POP, show_col_types = FALSE) %>%
  pivot_longer(
    cols = matches("^[0-9]{4}$"),
    names_to = "year",
    values_to = "population"
  ) %>%
  transmute(
    iso3c,
    year = suppressWarnings(as.integer(year)),
    population = suppressWarnings(as.numeric(population))
  ) %>%
  distinct()

pop_taiwan_un <- read_csv(PATH_POP_TAIWAN_UN, show_col_types = FALSE) %>%
  filter(IndicatorId == 49, Iso3 == "TWN") %>%
  transmute(
    iso3c = "TWN",
    year = suppressWarnings(as.integer(Time)),
    population = suppressWarnings(as.numeric(Value))
  ) %>%
  distinct()

pop_long <- bind_rows(pop_long, pop_taiwan_un) %>%
  arrange(iso3c, year) %>%
  group_by(iso3c, year) %>%
  summarise(population = first(population[!is.na(population)]), .groups = "drop")

dates_df <- read.csv(PATH_DATES, check.names = FALSE, stringsAsFactors = FALSE) %>%
  transmute(
    drug = normalize_drug(drug_std),
    fda_first_date = parse_approval_date(FDA_first_indication_approval_date),
    ema_first_date = parse_approval_date(EMA_first_indication_approval_date)
  ) %>%
  distinct()

if (n_distinct(dates_df$drug) != EXPECTED_COHORT_SIZE) {
  stop("Unexpected number of approval-date records: ", n_distinct(dates_df$drug), ".")
}
if (any(is.na(dates_df$fda_first_date)) || any(is.na(dates_df$ema_first_date))) {
  bad_dates <- dates_df %>%
    filter(is.na(fda_first_date) | is.na(ema_first_date)) %>%
    pull(drug)
  stop("Unparseable FDA or EMA approval date for: ", paste(bad_dates, collapse = ", "))
}

all_pairs <- bind_rows(
  read.csv(PATH_SU, check.names = FALSE, stringsAsFactors = FALSE) %>%
    transmute(drug = normalize_drug(drug), country = normalize_country(country)),
  read.csv(PATH_USD, check.names = FALSE, stringsAsFactors = FALSE) %>%
    transmute(drug = normalize_drug(drug), country = normalize_country(country))
) %>%
  filter(!country %in% c("CENTRAL AMERICA", "WEST AFRICA")) %>%
  distinct()

approval_panel <- all_pairs %>%
  left_join(dates_df, by = "drug") %>%
  mutate(
    index_date = case_when(
      country == "UNITED STATES OF AMERICA" ~ fda_first_date,
      country %in% eu_sample ~ ema_first_date,
      TRUE ~ earlier_date(fda_first_date, ema_first_date)
    ),
    first_approval_year = suppressWarnings(as.integer(format(index_date, "%Y"))),
    first_approval_quarter = date_to_quarter_label(index_date),
    first_approval_q_index = quarter_label_to_index(first_approval_quarter)
  ) %>%
  left_join(country_iso, by = "country") %>%
  left_join(pop_long, by = c("iso3c", "first_approval_year" = "year")) %>%
  select(drug, country, index_date, first_approval_quarter, first_approval_year, first_approval_q_index, population) %>%
  distinct()

if (any(is.na(approval_panel$population) | approval_panel$population <= 0)) {
  stop("Missing or non-positive population for a retained drug-country pair.")
}

su_long <- read.csv(PATH_SU, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  pivot_longer(
    cols = matches("^Q[1-4]\\.[0-9]{4}$"),
    names_to = "quarter_label",
    values_to = "su_raw"
  ) %>%
  transmute(
    drug = normalize_drug(drug),
    country = normalize_country(country),
    quarter_label,
    quarter_index = quarter_label_to_index(quarter_label),
    su_raw = suppressWarnings(as.numeric(su_raw)),
    su_raw = if_else(is.na(su_raw), 0, su_raw)
  ) %>%
  left_join(approval_panel, by = c("drug", "country")) %>%
  filter(
    !is.na(first_approval_q_index),
    !is.na(quarter_index),
    quarter_index >= (first_approval_q_index + 1L),
    quarter_index <= (first_approval_q_index + 8L)
  )

su_out <- su_long %>%
  group_by(drug, country, first_approval_quarter, first_approval_year, population) %>%
  summarise(
    su_sum_8q = sum(su_raw, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    y_su_per_10k_8q = if_else(!is.na(population) & population > 0, su_sum_8q / population * 10000, NA_real_)
  ) %>%
  arrange(drug, country)

quarterly_discount <- price_adjustment_to_2024q4(PATH_INFLATION)

usd_long <- read.csv(PATH_USD, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  pivot_longer(
    cols = matches("^Q[1-4]\\.[0-9]{4}$"),
    names_to = "quarter_label",
    values_to = "usd_raw"
  ) %>%
  transmute(
    drug = normalize_drug(drug),
    country = normalize_country(country),
    quarter_label,
    quarter_index = quarter_label_to_index(quarter_label),
    usd_value = parse_usd(usd_raw),
    usd_value = if_else(is.na(usd_value), 0, usd_value)
  ) %>%
  left_join(quarterly_discount, by = "quarter_label") %>%
  left_join(approval_panel, by = c("drug", "country")) %>%
  filter(
    !is.na(first_approval_q_index),
    !is.na(quarter_index),
    quarter_index >= (first_approval_q_index + 1L),
    quarter_index <= (first_approval_q_index + 8L)
  ) %>%
  mutate(
    usd_per_10k_raw = if_else(!is.na(population) & population > 0, usd_value / population * 10000, NA_real_),
    usd_per_10k_2024q4 = usd_per_10k_raw * discount_to_2024q4
  )

usd_out <- usd_long %>%
  group_by(drug, country, first_approval_quarter, first_approval_year) %>%
  summarise(
    usd_per_10k_8q_2024q4_sum = sum(usd_per_10k_2024q4, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    usd_per_10k_8q_2024q4_sum = if_else(is.nan(usd_per_10k_8q_2024q4_sum), NA_real_, usd_per_10k_8q_2024q4_sum)
  ) %>%
  arrange(drug, country)

if (n_distinct(su_out$drug) != EXPECTED_COHORT_SIZE ||
    n_distinct(usd_out$drug) != EXPECTED_COHORT_SIZE) {
  stop("The constructed outcomes do not contain every eligible drug.")
}

write.csv(su_out, OUT_SU, row.names = FALSE, na = "", fileEncoding = "UTF-8")
write.csv(usd_out, OUT_USD, row.names = FALSE, na = "", fileEncoding = "UTF-8")

cat("Saved:\n")
cat("-", OUT_SU, "\n")
cat("-", OUT_USD, "\n")
