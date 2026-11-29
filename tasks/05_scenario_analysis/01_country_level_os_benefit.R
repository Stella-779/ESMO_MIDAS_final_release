rm(list = ls())
# Publication-only replay uses saved final totals; never runs analysis/table writes.
figure4_args <- commandArgs(trailingOnly = TRUE)
FIGURE4_ONLY <- length(figure4_args) > 0L && figure4_args[[1]] == "--figure4-only"
if (FIGURE4_ONLY && length(figure4_args) != 2L)
  stop("Usage: Rscript tasks/05_scenario_analysis/01_country_level_os_benefit.R [--figure4-only OUTPUT.pdf]")
source("tasks/02_descriptive/helpers/country_scope.R")

# Preserve exact boundaries while distinguishing non-zero and near-100 shares.
format_share_label <- function(x) {
  # Ignore only machine-precision noise around an exact 100% ratio.
  x[!is.na(x) & abs(x - 100) <= 8 * .Machine$double.eps * 100] <- 100
  rounded <- round(x)
  label <- as.character(rounded)
  label[!is.na(x) & x > 0 & rounded == 0] <- "<1"
  label[!is.na(x) & x < 0 & rounded == 0] <- ">-1"
  label[!is.na(x) & x < 100 & rounded == 100] <- ">99"
  label[!is.na(x) & x > 100 & rounded == 100] <- "<101"
  label
}

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(DATA_ROOT, "outcome_construction"))
source("tasks/helpers/drug_metadata.R")
source("tasks/helpers/figure_collection_style.R", local = TRUE)
PATH_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_USD <- file.path(OUTCOME_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")
PATH_METADATA <- Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
PATH_INCOME <- "data/raw/population_2024/country_income.csv"
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"
PATH_OTHER_REF <- "data/raw/country_name/other_country_name_list.csv"

OUT_ROOT <- Sys.getenv("OS_ANALYSIS_OUT_ROOT", file.path(DATA_ROOT, "scenerio_analysis"))
OUT_TABLE_DIR <- file.path(OUT_ROOT, "tables")
OUT_FIG_DIR <- file.path(OUT_ROOT, "figures")
OUT_COUNTRY_BENEFIT_TABLE <- file.path(OUT_TABLE_DIR, "country_os_benefit_su_usd_summary.csv")
OUT_COUNTRY_SHARE_GT50_TABLE <- file.path(OUT_TABLE_DIR, "country_without_os_benefit_share_gt50_summary.csv")
OUT_DROPPED_RECORDS_TABLE <- file.path(OUT_TABLE_DIR, "dropped_records_summary.csv")
OUT_MERGE_CHECK_TABLE <- file.path(OUT_TABLE_DIR, "os_benefit_drug_merge_check.csv")
OUT_PDF_EU_US <- file.path(OUT_FIG_DIR, "su_usd_country_stacked_by_os_benefit_eu_us.pdf")
OUT_PDF_OTHER <- file.path(OUT_FIG_DIR, "su_usd_country_stacked_by_os_benefit_other.pdf")

OUT_BASE <- file.path(OUT_TABLE_DIR, "country_level_su_usd_with_pct_os_benefit.csv")
OUT_T1 <- file.path(OUT_TABLE_DIR, "table1_eu_us_groups_su_usd_os_benefit.csv")
OUT_T2 <- file.path(OUT_TABLE_DIR, "table2_other_groups_su_usd_os_benefit.csv")
OUT_FINAL <- file.path(OUT_TABLE_DIR, "final_table_os_benefit.csv")

if (!FIGURE4_ONLY) {
  dir.create(OUT_TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
  dir.create(OUT_FIG_DIR, recursive = TRUE, showWarnings = FALSE)
}

normalize_country <- function(x) {
  x <- str_to_upper(x)
  x <- str_replace_all(x, "[[:space:]]+", " ")
  x <- str_trim(x)

  case_when(
    x %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
    x %in% c("UK", "UNITED KINGDOM", "U.K.", "GB", "GREAT BRITAIN") ~ "UK",
    x == "CZECHIA" ~ "CZECH REPUBLIC",
    x == "SLOVAK REPUBLIC" ~ "SLOVAKIA",
    x %in% c("KOREA", "KOREA, REP.", "SOUTH KOREA", "REPUBLIC OF KOREA") ~ "REPUBLIC OF KOREA",
    x %in% c("RUSSIAN FEDERATION", "RUSSIA") ~ "RUSSIAN FEDERATION",
    x %in% c("BOSNIA AND HERZEGOVINA", "BOSNIA") ~ "BOSNIA",
    x %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
    x %in% c("TURKEY", "TÜRKIYE", "TURKIYE") ~ "TURKIYE",
    x == "EGYPT, ARAB REP." ~ "EGYPT",
    x == "PUERTO RICO (US)" ~ "PUERTO RICO",
    x %in% c("HONG KONG SAR, CHINA", "HONG KONG, CHINA", "HONG KONG SAR CHINA") ~ "HONG KONG",
    x %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UNITED ARAB EMIRATES",
    x %in% c("TAIWAN PROVINCE OF CHINA", "TAIWAN, CHINA", "CHINESE TAIPEI", "TAIWAN") ~ "TAIWAN",
    TRUE ~ x
  )
}

display_country <- function(x) {
  case_when(
    x == "US" ~ "US",
    x == "UK" ~ "UK",
    TRUE ~ str_to_title(str_to_lower(x))
  )
}

# Apply the established boundary-label convention to table values as well.
format_table_value <- function(x, digits = 2, percentage = FALSE) {
  if (percentage) x[!is.na(x) & abs(x - 100) <= 8 * .Machine$double.eps * 100] <- 100
  rounded <- round(x, digits)
  unit <- 10^(-digits)
  label <- sprintf(paste0("%.", digits, "f"), rounded)
  label[is.na(x)] <- NA_character_
  small_positive <- !is.na(x) & x > 0 & rounded == 0
  small_negative <- !is.na(x) & x < 0 & rounded == 0
  label[small_positive] <- paste0("<", sprintf(paste0("%.", digits, "f"), unit))
  label[small_negative] <- paste0(">-", sprintf(paste0("%.", digits, "f"), unit))
  if (percentage) {
    label[!is.na(x) & x < 100 & rounded == 100] <- paste0(">", sprintf(paste0("%.", digits, "f"), 100 - unit))
    label[!is.na(x) & x > 100 & rounded == 100] <- paste0("<", sprintf(paste0("%.", digits, "f"), 100 + unit))
  }
  label
}
fmt_median_iqr <- function(x, digits = 2, percentage = FALSE) {
  if (all(is.na(x))) return(NA_character_)
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE)
  labels <- format_table_value(q, digits, percentage)
  paste0(labels[2], " (", labels[1], "-", labels[3], ")")
}
fmt_point_or_median_iqr <- function(x, digits = 2, percentage = FALSE) {
  x_nonmiss <- x[!is.na(x)]
  if (length(x_nonmiss) == 1) return(format_table_value(x_nonmiss, digits, percentage))
  fmt_median_iqr(x, digits, percentage)
}

if (FIGURE4_ONLY) {
  source("tasks/05_scenario_analysis/figure4_publication_style.R")
  country_benefit_summary <- figure4_final_totals(OUT_COUNTRY_BENEFIT_TABLE)
  valid_countries <- distinct(country_benefit_summary, group, country)
  country_benefit_summary_all <- country_benefit_summary %>%
    complete(nesting(group, country), benefit = c("with OS benefit", "without OS benefit"),
             fill = list(has_record = FALSE))
  country_order_key <- country_benefit_summary %>% group_by(group, country) %>%
    summarise(su_country_total = sum(su_total), .groups = "drop")
  group_levels <- c("US", "European sample", "Other high income", "Other middle income")
} else {
eu_us_set <- read_csv(PATH_EU_US_REF, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "") %>%
  distinct() %>%
  pull(country)
european_sample_set <- setdiff(eu_us_set, "US")

other_country_set <- read_csv(PATH_OTHER_REF, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "", !is_excluded_other_country(country)) %>%
  distinct() %>%
  pull(country)

income_map <- read_csv(PATH_INCOME, show_col_types = FALSE) %>%
  transmute(
    country = normalize_country(TableName),
    income_group_raw = IncomeGroup
  ) %>%
  mutate(
    income_group = case_when(
      income_group_raw == "High income" ~ "high",
      income_group_raw %in% c("Upper middle income", "Lower middle income") ~ "middle",
      income_group_raw == "Low income" ~ "low",
      TRUE ~ NA_character_
    )
  ) %>%
  select(country, income_group) %>%
  distinct()

income_map <- bind_rows(
  filter(income_map, country != "TAIWAN"),
  tibble(country = "TAIWAN", income_group = "high")
) %>%
  distinct()
if (anyDuplicated(income_map$country)) stop("Conflicting country-income mappings.")

assign_group <- function(country, income_group) {
  case_when(
    country == "US" ~ "US",
    country %in% european_sample_set ~ "European sample",
    income_group == "high" ~ "Other high income",
    income_group == "middle" ~ "Other middle income",
    TRUE ~ NA_character_
  )
}

expected_country_groups <- tibble(country = c(eu_us_set, other_country_set)) %>%
  distinct(country) %>%
  left_join(income_map, by = "country") %>%
  mutate(group = assign_group(country, income_group))
if (anyNA(expected_country_groups$group)) stop("Unmapped country in reference lists.")

su_df <- read_csv(PATH_SU, show_col_types = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    su_total = as.numeric(y_su_per_10k_8q)
  )

usd_df <- read_csv(PATH_USD, show_col_types = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    usd_total = as.numeric(usd_per_10k_8q_2024q4_sum)
  )

os_benefit_df <- read_drug_metadata(PATH_METADATA) %>%
  transmute(drug = drug_std,
            benefit = if_else(demonstrated_os_benefit == "1", "with OS benefit", "without OS benefit"))

validate_outcomes <- function(x, value, label) {
  if (!nrow(x) || anyNA(x$drug) || anyNA(x$country) ||
      any(x$drug == "" | x$country == "") || anyDuplicated(x[c("drug", "country")]))
    stop(label, ": drug-country keys must be nonempty and unique.")
  included <- !x$country %in% c("CENTRAL AMERICA", "WEST AFRICA", "MIDDLE AMERICA") &
    !is_excluded_other_country(x$country)
  if (any(!is.finite(x[[value]][included]))) stop(label, ": non-finite included outcomes.")
}
validate_outcomes(su_df, "su_total", "Consumption")
validate_outcomes(usd_df, "usd_total", "Expenditure")
if (nrow(anti_join(su_df, usd_df, by = c("drug", "country"))) ||
    nrow(anti_join(usd_df, su_df, by = c("drug", "country"))))
  stop("Consumption and expenditure drug-country keys differ.")

unique_outcome_drugs <- full_join(
  su_df %>% distinct(drug),
  usd_df %>% distinct(drug),
  by = "drug"
) %>%
  distinct(drug)

merge_check <- bind_rows(
  unique_outcome_drugs %>%
    anti_join(os_benefit_df %>% distinct(drug), by = "drug") %>%
    mutate(check_type = "outcome_drug_missing_os_benefit", .before = 1),
  os_benefit_df %>%
    distinct(drug) %>%
    anti_join(unique_outcome_drugs, by = "drug") %>%
    mutate(check_type = "os_benefit_drug_not_in_outcome", .before = 1)
) %>%
  arrange(check_type, drug)

write_csv(merge_check, OUT_MERGE_CHECK_TABLE)
if (nrow(merge_check)) stop("Outcome drugs and current metadata cohort differ; see merge check.")

drug_country_metrics <- full_join(
  su_df,
  usd_df,
  by = c("drug", "country")
) %>%
  left_join(os_benefit_df, by = "drug") %>%
  left_join(income_map, by = "country") %>%
  mutate(group = assign_group(country, income_group))

# These aggregate regions and Puerto Rico are deliberately outside study scope.
excluded_countries <- c("CENTRAL AMERICA", "WEST AFRICA", "MIDDLE AMERICA")
dropped_records_summary <- drug_country_metrics %>%
  filter(country %in% excluded_countries | is_excluded_other_country(country)) %>%
  transmute(drop_reason = "excluded_geography", country, drug)
write_csv(dropped_records_summary, OUT_DROPPED_RECORDS_TABLE)
drug_country_metrics <- drug_country_metrics %>%
  filter(!country %in% excluded_countries, !is_excluded_other_country(country))
if (anyNA(drug_country_metrics$group) || anyNA(drug_country_metrics$benefit) ||
    any(!drug_country_metrics$country %in% expected_country_groups$country))
  stop("Unexpected missing classification or country outside reference scope.")

country_benefit_summary_raw <- drug_country_metrics %>%
  group_by(group, country, benefit) %>%
  summarise(
    su_total = sum(su_total, na.rm = TRUE),
    usd_total = sum(usd_total, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    has_record = TRUE
  )

# For group-median tables, keep the predefined countries/regions but distinguish
# missing country-classification records from observed zero values. Missing
# classification records remain NA; observed zero records remain 0.
country_benefit_summary_all <- expected_country_groups %>%
  crossing(benefit = c("with OS benefit", "without OS benefit")) %>%
  left_join(country_benefit_summary_raw, by = c("group", "country", "benefit")) %>%
  mutate(has_record = replace_na(has_record, FALSE))

# For stacked-bar plots and country-share counts, exclude countries with no
# observed consumption and no observed expenditure to avoid empty bars.
valid_countries <- country_benefit_summary_raw %>%
  group_by(group, country) %>%
  summarise(
    su_country_total = sum(su_total, na.rm = TRUE),
    usd_country_total = sum(usd_total, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!(su_country_total == 0 & usd_country_total == 0)) %>%
  select(group, country)

country_benefit_summary <- country_benefit_summary_raw %>%
  semi_join(valid_countries, by = c("group", "country"))

country_share_summary <- country_benefit_summary_all %>%
  semi_join(valid_countries, by = c("group", "country")) %>%
  group_by(group, country) %>%
  summarise(
    has_with_record = any(benefit == "with OS benefit" & has_record),
    has_without_record = any(benefit == "without OS benefit" & has_record),
    su_total_country = sum(su_total, na.rm = TRUE),
    su_without_country = sum(su_total[benefit == "without OS benefit"], na.rm = TRUE),
    usd_total_country = sum(usd_total, na.rm = TRUE),
    usd_without_country = sum(usd_total[benefit == "without OS benefit"], na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    su_without_share = if_else(has_with_record & has_without_record & su_total_country > 0, su_without_country / su_total_country, NA_real_),
    usd_without_share = if_else(has_with_record & has_without_record & usd_total_country > 0, usd_without_country / usd_total_country, NA_real_)
  )

country_share_gt50_summary <- bind_rows(
  country_share_summary %>%
    group_by(group) %>%
    summarise(
      countries_n = n(),
      su_without_os_benefit_share_gt50_n = sum(su_without_share > 0.5, na.rm = TRUE),
      usd_without_os_benefit_share_gt50_n = sum(usd_without_share > 0.5, na.rm = TRUE),
      .groups = "drop"
    ),
  country_share_summary %>%
    summarise(
      group = "Overall",
      countries_n = n(),
      su_without_os_benefit_share_gt50_n = sum(su_without_share > 0.5, na.rm = TRUE),
      usd_without_os_benefit_share_gt50_n = sum(usd_without_share > 0.5, na.rm = TRUE)
    )
)

write_csv(country_share_gt50_summary, OUT_COUNTRY_SHARE_GT50_TABLE)

country_order_key <- country_benefit_summary %>%
  group_by(group, country) %>%
  summarise(su_country_total = sum(su_total, na.rm = TRUE), .groups = "drop")

group_levels <- c("US", "European sample", "Other high income", "Other middle income")
country_order <- country_order_key %>%
  mutate(group = factor(group, levels = group_levels)) %>%
  arrange(group, desc(su_country_total), country) %>%
  pull(country)

country_benefit_summary <- country_benefit_summary %>%
  mutate(country = factor(country, levels = country_order))

write_csv(country_benefit_summary %>% arrange(country, benefit), OUT_COUNTRY_BENEFIT_TABLE)

}

build_and_save_plot <- function(groups_keep, out_pdf, width_in = 14, height_in = 8.5) {
  country_order_sub <- country_order_key %>%
    filter(group %in% groups_keep) %>%
    mutate(group = factor(group, levels = group_levels)) %>%
    arrange(group, desc(su_country_total), country) %>%
    pull(country)

  plot_df <- country_benefit_summary %>%
    filter(group %in% groups_keep) %>%
    mutate(country = factor(country, levels = country_order_sub)) %>%
    pivot_longer(
      cols = c(su_total, usd_total),
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(metric = recode(metric, su_total = "Consumption", usd_total = "Expenditure"))

  label_df <- country_benefit_summary_all %>%
    semi_join(valid_countries, by = c("group", "country")) %>%
    filter(group %in% groups_keep) %>%
    mutate(country = factor(country, levels = country_order_sub)) %>%
    pivot_longer(cols = c(su_total, usd_total), names_to = "metric", values_to = "value") %>%
    mutate(metric = recode(metric, su_total = "Consumption", usd_total = "Expenditure")) %>%
    group_by(metric, country) %>%
    summarise(
      has_with_record = any(benefit == "with OS benefit" & has_record),
      has_without_record = any(benefit == "without OS benefit" & has_record),
      total_value = sum(value, na.rm = TRUE),
      without_value = sum(value[benefit == "without OS benefit"], na.rm = TRUE),
      pct_without = if_else(has_with_record & has_without_record & total_value > 0, 100 * without_value / total_value, NA_real_),
      .groups = "drop"
    ) %>%
    group_by(metric) %>%
    mutate(offset = if_else(max(total_value, na.rm = TRUE) > 0, max(total_value, na.rm = TRUE) * 0.04, 0)) %>%
    ungroup() %>%
    mutate(label = format_share_label(pct_without), y_label = total_value + offset)

  separator_pos <- NULL
  if (all(c("US", "European sample") %in% groups_keep) && length(country_order_sub) > 1) {
    separator_pos <- sum(country_order_key$group == "US") + 0.5
  } else if (all(c("Other high income", "Other middle income") %in% groups_keep) && length(country_order_sub) > 1) {
    n_high <- country_order_key %>% filter(group == "Other high income") %>% nrow()
    if (n_high > 0 && n_high < length(country_order_sub)) separator_pos <- n_high + 0.5
  }

  build_single_plot <- function(metric_name, show_legend = FALSE, show_x_labels = TRUE) {
    plot_metric <- plot_df %>% filter(metric == metric_name)
    label_metric <- label_df %>% filter(metric == metric_name)

    p_single <- ggplot(plot_metric, aes(x = country, y = value, fill = benefit)) +
      geom_col(width = 0.90, color = "black", linewidth = 0.15) +
      geom_text(
        data = label_metric,
        aes(x = country, y = y_label, label = label),
        inherit.aes = FALSE,
        vjust = -0.25,
        size = 4.6,
        na.rm = TRUE
      ) +
      scale_fill_manual(
        values = c("with OS benefit" = "#2166AC", "without OS benefit" = "#B2182B"),
        labels = c(
          "with OS benefit" = "Demonstrated OS benefit",
          "without OS benefit" = "No demonstrated OS benefit"
        )
      ) +
      labs(x = NULL, y = NULL, fill = NULL) +
      ggtitle(metric_name) +
      theme_classic(base_size = 14) +
      theme(
        legend.position = if (show_legend) "bottom" else "none",
        axis.text.x = if (show_x_labels) element_text(size = 12.7, angle = 90, hjust = 1, vjust = 0.5) else element_blank(),
        axis.text.y = element_text(size = 12.7),
        legend.text = element_text(size = 12.5),
        plot.title = element_text(face = "bold", hjust = 0, size = 13.6),
        plot.margin = margin(t = 12, r = 24, b = 12, l = 18)
      ) +
      scale_x_discrete(labels = function(x) display_country(x)) +
      scale_y_continuous(labels = label_comma(accuracy = 1), expand = expansion(mult = c(0.02, 0.12))) +
      coord_cartesian(clip = "off")

    if (!is.null(separator_pos)) {
      p_single <- p_single + geom_vline(xintercept = separator_pos, linewidth = 0.35, colour = "grey60", linetype = "dashed")
    }
    p_single
  }

  combined_plot <- build_single_plot("Consumption", show_legend = TRUE, show_x_labels = FALSE) /
    build_single_plot("Expenditure", show_legend = FALSE, show_x_labels = TRUE) +
    plot_layout(guides = "collect", heights = c(1, 1)) +
    plot_annotation(tag_levels = list(c("A", "B"))) &
    theme(plot.tag = element_text(face = "bold", size = 16, hjust = 0), plot.tag.position = c(0.01, 0.98), legend.position = "bottom")

  axis_titles <- figure_collection_country_axis_titles()
  combined_plot <- figure_collection_set_pair_axis_titles(
    combined_plot, axis_titles$consumption, axis_titles$expenditure
  )
  combined_plot <- figure_collection_style_country_pair(combined_plot, "Appendix OS-benefit figure")
  if (all(c("Other high income", "Other middle income") %in% groups_keep))
    combined_plot[[2]] <- combined_plot[[2]] + labs(x = "")
  if (FIGURE4_ONLY) {
    combined_plot <- figure4_publication_style(combined_plot)
    ggsave(out_pdf, combined_plot, width = 180, height = 126, units = "mm",
           device = grDevices::cairo_pdf, family = "Helvetica", bg = "white")
  } else {
    ggsave(out_pdf, combined_plot, width = width_in, height = height_in, units = "in")
  }
}

if (FIGURE4_ONLY) {
  build_and_save_plot(c("US", "European sample"), figure4_args[[2]])
  quit(save = "no")
}

build_and_save_plot(c("US", "European sample"), OUT_PDF_EU_US, width_in = 10.5, height_in = 5.65)
build_and_save_plot(c("Other high income", "Other middle income"), OUT_PDF_OTHER, width_in = 10.5, height_in = 5.65)

# Integrated grouped-median outputs.
country_metric <- bind_rows(
  country_benefit_summary_all %>% transmute(country, benefit, income_group, has_record, metric = "SU", value = su_total),
  country_benefit_summary_all %>% transmute(country, benefit, income_group, has_record, metric = "USD", value = usd_total)
) %>%
  group_by(country, benefit, income_group, metric) %>%
  summarise(
    value = if_else(any(has_record), sum(value, na.rm = TRUE), NA_real_),
    has_record = any(has_record),
    .groups = "drop"
  ) %>%
  group_by(country, metric) %>%
  mutate(
    has_with_record = any(benefit == "with OS benefit" & has_record),
    has_without_record = any(benefit == "without OS benefit" & has_record),
    metric_total_country = if_else(any(has_record), sum(value, na.rm = TRUE), NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    percentage = if_else(has_with_record & has_without_record & metric_total_country > 0, value / metric_total_country, NA_real_)
  )

write_csv(country_metric %>% select(country, benefit, income_group, metric, value, metric_total_country, percentage), OUT_BASE)

make_block <- function(data_in, group_name) {
  data_in %>%
    group_by(metric, benefit) %>%
    summarise(
      value = fmt_median_iqr(value, digits = 2),
      percentage = fmt_median_iqr(percentage * 100, digits = 2, percentage = TRUE),
      .groups = "drop"
    ) %>%
    mutate(group_name = group_name, .before = 1)
}

df_t1_base <- country_metric %>%
  mutate(region_group = case_when(
    country == "US" ~ "US",
    country %in% european_sample_set ~ "European sample",
    TRUE ~ NA_character_
  ))

t1_long <- bind_rows(
  df_t1_base %>% filter(region_group %in% c("US", "European sample")) %>% make_block("European sample + US"),
  df_t1_base %>% filter(region_group == "US") %>% make_block("US"),
  df_t1_base %>% filter(region_group == "European sample") %>% make_block("European sample")
)

t1 <- t1_long %>%
  mutate(row_label = paste0(metric, " - ", benefit)) %>%
  select(row_label, group_name, value, percentage) %>%
  pivot_wider(names_from = group_name, values_from = c(value, percentage), names_glue = "{group_name}_{.value}") %>%
  mutate(
    row_label = factor(row_label, levels = c("SU - without OS benefit", "SU - with OS benefit", "USD - without OS benefit", "USD - with OS benefit"))
  ) %>%
  arrange(row_label)

write_csv(t1, OUT_T1)

df_t2_base <- country_metric %>%
  mutate(region_group = case_when(
    country == "US" ~ "US",
    country %in% european_sample_set ~ "European sample",
    TRUE ~ "OTHER"
  )) %>%
  filter(region_group == "OTHER", income_group %in% c("high", "middle"))

n_other_all <- df_t2_base %>% distinct(country) %>% nrow()
n_other_high <- df_t2_base %>% filter(income_group == "high") %>% distinct(country) %>% nrow()
n_other_mid <- df_t2_base %>% filter(income_group == "middle") %>% distinct(country) %>% nrow()

t2_long <- bind_rows(
  df_t2_base %>% make_block("All other countries"),
  df_t2_base %>% filter(income_group == "high") %>% make_block("Other high income"),
  df_t2_base %>% filter(income_group == "middle") %>% make_block("Other middle income")
)

t2 <- t2_long %>%
  mutate(row_label = paste0(metric, " - ", benefit)) %>%
  select(row_label, group_name, value, percentage) %>%
  pivot_wider(names_from = group_name, values_from = c(value, percentage), names_glue = "{group_name}_{.value}")

write_csv(t2, OUT_T2)

country_metric_wide <- country_metric %>%
  mutate(
    benefit_short = case_when(
      benefit == "with OS benefit" ~ "with_benefit",
      benefit == "without OS benefit" ~ "without_benefit",
      TRUE ~ NA_character_
    )
  ) %>%
  select(country, income_group, metric, benefit_short, value, metric_total_country, percentage) %>%
  pivot_wider(names_from = benefit_short, values_from = c(value, percentage), names_sep = "_") %>%
  mutate(
    without_value = value_without_benefit,
    without_pct = percentage_without_benefit * 100,
    overall_value = metric_total_country
  ) %>%
  select(country, income_group, metric, overall_value, without_value, without_pct)

country_metric_grouped <- country_metric_wide %>%
  mutate(
    group_name = case_when(
      country == "US" ~ "US",
      country %in% european_sample_set ~ "European sample",
      TRUE ~ "OTHER"
    )
  )

summarise_group_block <- function(data_in, label) {
  data_in %>%
    group_by(metric) %>%
    summarise(
      overall = fmt_point_or_median_iqr(overall_value, digits = 2),
      without = fmt_point_or_median_iqr(without_value, digits = 2),
      without_pct = fmt_point_or_median_iqr(without_pct, digits = 1, percentage = TRUE),
      .groups = "drop"
    ) %>%
    mutate(country_group = label, .before = 1)
}

final_table <- bind_rows(
  country_metric_grouped %>% filter(group_name %in% c("US", "European sample")) %>% summarise_group_block("European sample + US"),
  country_metric_grouped %>% filter(group_name == "US") %>% summarise_group_block("US"),
  country_metric_grouped %>% filter(group_name == "European sample") %>% summarise_group_block("European sample"),
  country_metric_grouped %>% filter(group_name == "OTHER", income_group %in% c("high", "middle")) %>% summarise_group_block("All other countries"),
  country_metric_grouped %>% filter(group_name == "OTHER", income_group == "high") %>% summarise_group_block("Other high income"),
  country_metric_grouped %>% filter(group_name == "OTHER", income_group == "middle") %>% summarise_group_block("Other middle income")
) %>%
  mutate(metric = recode(metric, SU = "Consumption", USD = "Expenditure")) %>%
  pivot_wider(names_from = metric, values_from = c(overall, without, without_pct), names_glue = "{metric}_{.value}") %>%
  select(country_group, Consumption_overall, Consumption_without, Consumption_without_pct, Expenditure_overall, Expenditure_without, Expenditure_without_pct) %>%
  rename(
    `Country group` = country_group,
    `Overall consumption` = Consumption_overall,
    `Consumption without demonstrated OS benefit` = Consumption_without,
    `Without demonstrated OS benefit, % of consumption` = Consumption_without_pct,
    `Overall expenditure` = Expenditure_overall,
    `Expenditure without demonstrated OS benefit` = Expenditure_without,
    `Without demonstrated OS benefit, % of expenditure` = Expenditure_without_pct
  )

write_csv(final_table, OUT_FINAL)

cat("Saved:\n")
cat("- ", OUT_COUNTRY_BENEFIT_TABLE, "\n", sep = "")
cat("- ", OUT_COUNTRY_SHARE_GT50_TABLE, "\n", sep = "")
cat("- ", OUT_DROPPED_RECORDS_TABLE, "\n", sep = "")
cat("- ", OUT_MERGE_CHECK_TABLE, "\n", sep = "")
cat("- ", OUT_PDF_EU_US, "\n", sep = "")
cat("- ", OUT_PDF_OTHER, "\n", sep = "")
cat("- ", OUT_BASE, "\n", sep = "")
cat("- ", OUT_T1, "\n", sep = "")
cat("- ", OUT_T2, "\n", sep = "")
cat("- ", OUT_FINAL, "\n", sep = "")
cat("Country counts (other-country tables):\n")
cat("- All other countries (high+middle): ", n_other_all, "\n", sep = "")
cat("- Other high income: ", n_other_high, "\n", sep = "")
cat("- Other middle income: ", n_other_mid, "\n", sep = "")
cat("Merge-check rows: ", nrow(merge_check), "\n", sep = "")
cat("Dropped-record rows: ", nrow(dropped_records_summary), "\n", sep = "")
