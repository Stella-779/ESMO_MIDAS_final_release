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
  library(ggplot2)
  library(scales)
  library(grid)
  library(gtable)
})

source("tasks/helpers/drug_metadata.R")
source("tasks/helpers/utilisation_inputs.R")
source("tasks/helpers/figure_collection_style.R", local = TRUE)
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
PATH_SU <- file.path(FINAL_DATA_ROOT, "midas_process/midas_target_standard_units.csv")
PATH_USD <- file.path(FINAL_DATA_ROOT, "midas_process/midas_target_usd_mnf.csv")
PATH_OUTCOME_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_OUTCOME_USD <- file.path(OUTCOME_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")
PATH_INFLATION <- "data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv"
GROWTH_ROOT <- Sys.getenv("QUARTERLY_GROWTH_ROOT", file.path(FINAL_DATA_ROOT, "growth_rate"))
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"
COHORT_ROOT <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")
PATH_COHORT <- file.path(COHORT_ROOT, "main_2y/eligible_drugs.csv")
EXPECTED_QUARTERS_PER_DRUG <- 8L

OUT_BASE_DIR <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/distribution")
OUT_DATA_DIR <- file.path(OUT_BASE_DIR, "data")
OUT_TABLE_DIR <- file.path(OUT_BASE_DIR, "tables")
OUT_FIG_DIR <- file.path(OUT_BASE_DIR, "figures")
OUT_PANEL <- file.path(OUT_DATA_DIR, "drug_level_quarterly_panel_su_usd_per10k.csv")
OUT_SUMMARY <- file.path(OUT_TABLE_DIR, "drug_level_quarterly_distribution_summary.csv")
OUT_BOXPLOT_SU_PNG <- file.path(OUT_FIG_DIR, "boxplot_quarterly_su_per10k_by_esmo.png")
OUT_BOXPLOT_SU_PDF <- file.path(OUT_FIG_DIR, "boxplot_quarterly_su_per10k_by_esmo.pdf")
OUT_BOXPLOT_USD_PNG <- file.path(OUT_FIG_DIR, "boxplot_quarterly_usd_per10k_by_esmo.png")
OUT_BOXPLOT_USD_PDF <- file.path(OUT_FIG_DIR, "boxplot_quarterly_usd_per10k_by_esmo.pdf")
OUT_BOXPLOT_COMBINED_PNG <- file.path(OUT_FIG_DIR, "boxplot_quarterly_su_usd_per10k_by_esmo_combined.png")
OUT_BOXPLOT_COMBINED_PDF <- file.path(OUT_FIG_DIR, "boxplot_quarterly_su_usd_per10k_by_esmo_combined.pdf")

OUT_GROWTH_TREND_DIR <- file.path(GROWTH_ROOT, "descriptive_growth_trend")
OUT_GROWTH_TREND_DATA_DIR <- file.path(OUT_GROWTH_TREND_DIR, "data")
OUT_GROWTH_TREND_TABLE_DIR <- file.path(OUT_GROWTH_TREND_DIR, "tables")
OUT_GROWTH_TREND_FIG_DIR <- file.path(OUT_GROWTH_TREND_DIR, "figures")
OUT_GROWTH_FACTORS <- file.path(OUT_GROWTH_TREND_DATA_DIR, "medicine_level_growth_factors.csv")
OUT_GROWTH_SUMMARY <- file.path(OUT_GROWTH_TREND_TABLE_DIR, "growth_factor_summary_by_esmo.csv")
OUT_GROWTH_FIG_PNG <- file.path(OUT_GROWTH_TREND_FIG_DIR, "growth_factor_by_esmo_combined.png")
OUT_GROWTH_FIG_PDF <- file.path(OUT_GROWTH_TREND_FIG_DIR, "growth_factor_by_esmo_combined.pdf")


normalize_country <- function(x) {
  x_key <- x %>%
    str_to_upper() %>%
    str_replace_all("[\r\n\t]+", " ") %>%
    str_squish()

  case_when(
    x_key %in% c("US", "U S", "USA", "U S A", "UNITED STATES") ~ "UNITED STATES OF AMERICA",
    x_key %in% c("UK", "U K", "GREAT BRITAIN", "BRITAIN") ~ "UNITED KINGDOM",
    x_key %in% c("KOREA", "SOUTH KOREA", "KOREA, REP.") ~ "REPUBLIC OF KOREA",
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

validate_keys <- function(df, keys, label) {
  x <- df[, keys, drop = FALSE]
  if (anyNA(x) || any(vapply(x, function(v) any(as.character(v) == ""), logical(1))) || anyDuplicated(x))
    stop("Missing or duplicate keys in ", label)
}

quarter_label_to_index <- function(x) {
  x_chr <- str_squish(as.character(x))
  m_yq <- str_match(x_chr, "^(\\d{4})\\.Q([1-4])$")
  m_qy <- str_match(x_chr, "^Q([1-4])\\.(\\d{4})$")

  year_val <- if_else(!is.na(m_yq[, 1]), as.integer(m_yq[, 2]), as.integer(m_qy[, 3]))
  q_val <- if_else(!is.na(m_yq[, 1]), as.integer(m_yq[, 3]), as.integer(m_qy[, 2]))

  if_else(!is.na(year_val) & !is.na(q_val), year_val * 4L + q_val, NA_integer_)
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

build_summary <- function(df, value_col, metric_label) {
  df %>%
    group_by(esmo_group, post_q) %>%
    summarise(
      metric = metric_label,
      n_drugs = n(),
      n_zero = sum(.data[[value_col]] == 0, na.rm = TRUE),
      prop_zero = n_zero / n_drugs,
      mean = mean(.data[[value_col]], na.rm = TRUE),
      sd = sd(.data[[value_col]], na.rm = TRUE),
      median = median(.data[[value_col]], na.rm = TRUE),
      q1 = quantile(.data[[value_col]], 0.25, na.rm = TRUE),
      q3 = quantile(.data[[value_col]], 0.75, na.rm = TRUE),
      p90 = quantile(.data[[value_col]], 0.90, na.rm = TRUE),
      min = min(.data[[value_col]], na.rm = TRUE),
      max = max(.data[[value_col]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    relocate(metric, esmo_group, post_q)
}

build_boxplot <- function(df, value_col, y_label, panel_tag = NULL) {
  ggplot(df, aes(x = factor(post_q), y = .data[[value_col]], fill = esmo_group)) +
    geom_boxplot(outlier.alpha = 0.30, width = 0.70) +
    facet_wrap(~ esmo_group, nrow = 1) +
    scale_fill_manual(values = c("with benefit" = "#2166AC", "without benefit" = "#B2182B")) +
    labs(x = "Post-approval quarter", y = y_label, tag = panel_tag) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      strip.text = element_text(size = 11, face = "bold"),
      axis.text.x = element_text(size = 10),
      axis.text.y = element_text(size = 10),
      axis.title = element_text(size = 11),
      plot.tag = element_text(face = "bold", size = 14),
      plot.tag.position = c(0.005, 0.995),
      panel.grid.minor = element_blank(),
      plot.margin = margin(18, 12, 10, 18)
    )
}

save_boxplot <- function(plot_obj, out_png, out_pdf, width = 10.5, height = 5.4) {
  ggsave(out_png, plot_obj, width = width, height = height, dpi = 320)
  ggsave(out_pdf, plot_obj, width = width, height = height, device = cairo_pdf)
}

save_combined_boxplots <- function(plot_top, plot_bottom, out_png, out_pdf, width = 10.8, height = 11.2, panel_gap = 0.08) {
  # Construct grobs without opening the default file-backed Rplots.pdf device.
  grobs <- local({
    pdf(NULL)
    on.exit(dev.off())
    list(ggplotGrob(plot_top), ggplotGrob(plot_bottom))
  })
  top_grob <- grobs[[1]]
  bottom_grob <- grobs[[2]]

  draw_combined <- function() {
    grid.newpage()
    lay <- grid.layout(
      nrow = 3,
      ncol = 1,
      heights = unit.c(unit((1 - panel_gap) / 2, "npc"), unit(panel_gap, "npc"), unit((1 - panel_gap) / 2, "npc"))
    )
    pushViewport(viewport(layout = lay))

    pushViewport(viewport(layout.pos.row = 1, layout.pos.col = 1))
    grid.draw(top_grob)
    popViewport()

    pushViewport(viewport(layout.pos.row = 3, layout.pos.col = 1))
    grid.draw(bottom_grob)
    popViewport()

    popViewport()
  }

  png(out_png, width = width, height = height, units = "in", res = 320)
  draw_combined()
  dev.off()

  cairo_pdf(out_pdf, width = width, height = height)
  draw_combined()
  dev.off()
}

build_growth_factor_plot <- function(df, value_col, y_label, panel_tag = NULL) {
  ggplot(df, aes(x = esmo_group, y = .data[[value_col]], fill = esmo_group)) +
    geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.35, colour = "grey45") +
    geom_boxplot(outlier.alpha = 0.35, width = 0.62) +
    scale_fill_manual(values = c("with benefit" = "#2166AC", "without benefit" = "#B2182B")) +
    scale_x_discrete(
      labels = c(
        "with benefit" = "Substantial clinical benefit",
        "without benefit" = "Without substantial clinical benefit"
      )
    ) +
    labs(x = NULL, y = y_label, tag = panel_tag,
         subtitle = "Q1-to-Q8 growth with +1 offset; seven quarterly intervals") +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(size = 10),
      axis.text.y = element_text(size = 10),
      axis.title = element_text(size = 11),
      plot.tag = element_text(face = "bold", size = 14),
      plot.tag.position = c(0.005, 0.995),
      panel.grid.minor = element_blank(),
      plot.margin = margin(18, 12, 10, 18)
    )
}

analysis_countries <- read_csv(PATH_EU_US_REF, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "") %>%
  distinct() %>%
  pull(country)

# Reuse the two-year outcome construction's pair roster, approval timing and population.
outcome_su <- read_csv(PATH_OUTCOME_SU, show_col_types = FALSE) %>%
  mutate(country = normalize_country(country)) %>% filter(country %in% analysis_countries)
outcome_usd <- read_csv(PATH_OUTCOME_USD, show_col_types = FALSE) %>%
  mutate(country = normalize_country(country)) %>% filter(country %in% analysis_countries)
validate_keys(outcome_su, c("drug", "country"), "consumption outcomes")
validate_keys(outcome_usd, c("drug", "country"), "expenditure outcomes")
keys <- c("drug", "country", "first_approval_quarter", "first_approval_year")
if (nrow(anti_join(outcome_su, outcome_usd, by = keys)) ||
    nrow(anti_join(outcome_usd, outcome_su, by = keys)))
  stop("Consumption and expenditure outcome pairs/timing differ.")
approval_pop <- outcome_su %>%
  transmute(drug, country, first_approval_quarter,
            first_approval_q_index = quarter_label_to_index(first_approval_quarter), population)
if (anyNA(approval_pop$first_approval_q_index) ||
    any(!is.finite(approval_pop$population) | approval_pop$population <= 0))
  stop("Invalid approval timing or population in outcome construction inputs.")
esmo_df <- read_drug_metadata() %>% transmute(drug = drug_std, esmo_group = scb_category)
if (!setequal(approval_pop$drug, esmo_df$drug)) stop("Outcome medicines differ from current metadata.")

su_quarter <- read_csv(PATH_SU, show_col_types = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    across(matches("^Q[1-4]\\.[0-9]{4}$"), as.numeric)
  ) %>%
  pivot_longer(
    cols = matches("^Q[1-4]\\.[0-9]{4}$"),
    names_to = "quarter_label",
    values_to = "su_q"
  ) %>%
  mutate(
    su_q = if_else(is.na(su_q), 0, su_q),
    quarter_index = quarter_label_to_index(quarter_label)
  ) %>%
  inner_join(approval_pop, by = c("drug", "country")) %>%
  filter(
    country %in% analysis_countries,
    !is.na(first_approval_q_index),
    !is.na(quarter_index),
    quarter_index >= (first_approval_q_index + 1L),
    quarter_index <= (first_approval_q_index + 8L)
  ) %>%
  mutate(
    post_q = quarter_index - first_approval_q_index,
    su_per_10k_q = if_else(!is.na(population) & population > 0, su_q / population * 1e4, NA_real_)
  )

quarterly_discount <- price_adjustment_to_2024q4(PATH_INFLATION)

usd_quarter <- read_csv(PATH_USD, show_col_types = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    across(matches("^Q[1-4]\\.[0-9]{4}$"), as.character)
  ) %>%
  pivot_longer(
    cols = matches("^Q[1-4]\\.[0-9]{4}$"),
    names_to = "quarter_label",
    values_to = "usd_raw"
  ) %>%
  mutate(
    usd_value = parse_usd(usd_raw),
    usd_value = if_else(is.na(usd_value), 0, usd_value),
    quarter_index = quarter_label_to_index(quarter_label)
  ) %>%
  left_join(quarterly_discount, by = "quarter_label") %>%
  mutate(usd_value_2024q4 = usd_value * discount_to_2024q4) %>%
  inner_join(approval_pop, by = c("drug", "country")) %>%
  filter(
    country %in% analysis_countries,
    !is.na(first_approval_q_index),
    !is.na(quarter_index),
    quarter_index >= (first_approval_q_index + 1L),
    quarter_index <= (first_approval_q_index + 8L)
  ) %>%
  mutate(
    post_q = quarter_index - first_approval_q_index,
    usd_per_10k_q = if_else(!is.na(population) & population > 0, usd_value_2024q4 / population * 1e4, NA_real_)
  )

# Validate before aggregation: eight observations per eligible drug-country pair.
expected_pair_quarters <- approval_pop %>% select(drug, country) %>% crossing(post_q = 1:8)
for (metric in c("su", "usd")) {
  q <- if (metric == "su") su_quarter else usd_quarter
  validate_keys(q, c("drug", "country", "post_q"), paste(metric, "quarterly outcomes"))
  if (nrow(anti_join(expected_pair_quarters, q, by = c("drug", "country", "post_q"))) ||
      nrow(anti_join(q, expected_pair_quarters, by = c("drug", "country", "post_q"))))
    stop("Incomplete eight-quarter pair coverage: ", metric)
  value_col <- paste0(metric, "_per_10k_q")
  if (any(!is.finite(q[[value_col]]))) stop("Missing/non-finite quarterly values: ", metric)
  observed <- q %>% group_by(drug, country) %>% summarise(total = sum(.data[[value_col]]), .groups = "drop")
  target <- if (metric == "su") outcome_su %>% transmute(drug, country, expected = y_su_per_10k_8q) else
    outcome_usd %>% transmute(drug, country, expected = usd_per_10k_8q_2024q4_sum)
  check <- left_join(observed, target, by = c("drug", "country"))
  if (any(!is.finite(check$expected)) ||
      any(abs(check$total - check$expected) > 1e-8 * pmax(1, abs(check$expected))))
    stop("Quarterly values do not reconcile with two-year outcomes: ", metric)
}

drug_quarter_panel <- su_quarter %>%
  select(drug, country, post_q, su_per_10k_q) %>%
  full_join(
    usd_quarter %>% select(drug, country, post_q, usd_per_10k_q),
    by = c("drug", "country", "post_q")
  ) %>%
  group_by(drug, post_q) %>%
  summarise(
    su_per_10k_q_drug = sum(su_per_10k_q),
    usd_per_10k_q_drug = sum(usd_per_10k_q),
    n_countries = n_distinct(country),
    .groups = "drop"
  ) %>%
  left_join(esmo_df, by = "drug") %>%
  mutate(
    esmo_group = factor(esmo_group, levels = c("with benefit", "without benefit")),
    metric_quarter = paste0("index+", post_q)
  ) %>%
  filter(!is.na(esmo_group), post_q %in% 1:8)

cohort <- read_csv(PATH_COHORT, show_col_types = FALSE)
if (!nrow(cohort) || anyNA(cohort$analysis_ready) || !all(cohort$analysis_ready))
  stop("Cohort is not analysis-ready")
expected_drugs <- cohort$drug_std
quarter_counts <- drug_quarter_panel %>% count(drug, name = "n_quarters")
if (anyDuplicated(expected_drugs) || !setequal(quarter_counts$drug, expected_drugs) ||
    any(quarter_counts$n_quarters != EXPECTED_QUARTERS_PER_DRUG)) {
  stop(
    "Quarterly panel must match the current eligible cohort with eight observations each; found ",
    nrow(quarter_counts), " drugs and ", nrow(drug_quarter_panel), " rows."
  )
}

dir.create(OUT_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_FIG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_GROWTH_TREND_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_GROWTH_TREND_TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_GROWTH_TREND_FIG_DIR, recursive = TRUE, showWarnings = FALSE)

write_csv(drug_quarter_panel, OUT_PANEL)

summary_su <- build_summary(drug_quarter_panel, "su_per_10k_q_drug", "SU per 10k")
summary_usd <- build_summary(drug_quarter_panel, "usd_per_10k_q_drug", "USD per 10k")
summary_df <- bind_rows(summary_su, summary_usd)
write_csv(summary_df, OUT_SUMMARY)

p_box_su <- build_boxplot(
  drug_quarter_panel,
  value_col = "su_per_10k_q_drug",
  y_label = "Medicine-level country-summed SU per 10,000 population",
  panel_tag = "A"
)

p_box_usd <- build_boxplot(
  drug_quarter_panel,
  value_col = "usd_per_10k_q_drug",
  y_label = "Medicine-level country-summed USD per 10,000 population",
  panel_tag = "B"
)

p_box_su <- figure_collection_style_quarterly_boxplot(
  p_box_su,
  "Figure 5 consumption typography",
  "Medicine-level, country-summed\nstandard units\nper 10,000 population"
)
p_box_usd <- figure_collection_style_quarterly_boxplot(
  p_box_usd,
  "Figure 5 expenditure typography",
  "Medicine-level, country-summed\n2024 Q4 US dollars\nper 10,000 population"
)

save_boxplot(p_box_su, OUT_BOXPLOT_SU_PNG, OUT_BOXPLOT_SU_PDF, width = 10.5, height = 3.3)
save_boxplot(p_box_usd, OUT_BOXPLOT_USD_PNG, OUT_BOXPLOT_USD_PDF, width = 10.5, height = 3.3)
save_combined_boxplots(p_box_su, p_box_usd, OUT_BOXPLOT_COMBINED_PNG, OUT_BOXPLOT_COMBINED_PDF,
  width = 10.5, height = 6.8, panel_gap = 0.02)

if (any(drug_quarter_panel$su_per_10k_q_drug[drug_quarter_panel$post_q %in% c(1, 8)] <= -1) ||
    any(drug_quarter_panel$usd_per_10k_q_drug[drug_quarter_panel$post_q %in% c(1, 8)] <= -1))
  stop("Q1/Q8 totals must exceed -1 for the agreed offset growth calculation.")

medicine_growth <- drug_quarter_panel %>%
  filter(post_q %in% c(1L, 8L)) %>%
  select(drug, esmo_group, post_q, su_per_10k_q_drug, usd_per_10k_q_drug) %>%
  pivot_wider(
    names_from = post_q,
    values_from = c(su_per_10k_q_drug, usd_per_10k_q_drug),
    names_glue = "{.value}_q{post_q}"
  ) %>%
  transmute(
    drug,
    esmo_group = as.character(esmo_group),
    su_q1 = su_per_10k_q_drug_q1,
    su_q8 = su_per_10k_q_drug_q8,
    usd_q1 = usd_per_10k_q_drug_q1,
    usd_q8 = usd_per_10k_q_drug_q8,
    su_average_log_growth = log((su_q8 + 1) / (su_q1 + 1)) / 7,
    su_growth_factor = exp(su_average_log_growth),
    su_growth_percent = (su_growth_factor - 1) * 100,
    usd_average_log_growth = log((usd_q8 + 1) / (usd_q1 + 1)) / 7,
    usd_growth_factor = exp(usd_average_log_growth),
    usd_growth_percent = (usd_growth_factor - 1) * 100
  ) %>%
  arrange(esmo_group, drug)

write_csv(medicine_growth, OUT_GROWTH_FACTORS)

summarise_growth_factor <- function(df, value_col, percent_col, metric_label) {
  df %>%
    group_by(esmo_group) %>%
    summarise(
      metric = metric_label,
      n_medicines = sum(!is.na(.data[[value_col]])),
      median_growth_factor = median(.data[[value_col]], na.rm = TRUE),
      q1_growth_factor = quantile(.data[[value_col]], 0.25, na.rm = TRUE),
      q3_growth_factor = quantile(.data[[value_col]], 0.75, na.rm = TRUE),
      mean_growth_factor = mean(.data[[value_col]], na.rm = TRUE),
      sd_growth_factor = sd(.data[[value_col]], na.rm = TRUE),
      min_growth_factor = min(.data[[value_col]], na.rm = TRUE),
      max_growth_factor = max(.data[[value_col]], na.rm = TRUE),
      median_growth_percent = median(.data[[percent_col]], na.rm = TRUE),
      q1_growth_percent = quantile(.data[[percent_col]], 0.25, na.rm = TRUE),
      q3_growth_percent = quantile(.data[[percent_col]], 0.75, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    relocate(metric, esmo_group)
}

growth_summary <- bind_rows(
  summarise_growth_factor(medicine_growth, "su_growth_factor", "su_growth_percent", "SU per 10k"),
  summarise_growth_factor(medicine_growth, "usd_growth_factor", "usd_growth_percent", "USD per 10k")
)

write_csv(growth_summary, OUT_GROWTH_SUMMARY)

p_growth_su <- build_growth_factor_plot(
  medicine_growth,
  value_col = "su_growth_factor",
  y_label = "Average quarterly growth factor, consumption",
  panel_tag = "A"
)

p_growth_usd <- build_growth_factor_plot(
  medicine_growth,
  value_col = "usd_growth_factor",
  y_label = "Average quarterly growth factor, expenditure",
  panel_tag = "B"
)

save_combined_boxplots(p_growth_su, p_growth_usd, OUT_GROWTH_FIG_PNG, OUT_GROWTH_FIG_PDF)

cat("Saved quarterly drug-level distribution outputs in:", OUT_BASE_DIR, "\n")
cat("-", OUT_PANEL, "\n")
cat("-", OUT_SUMMARY, "\n")
cat("-", OUT_BOXPLOT_SU_PNG, "\n")
cat("-", OUT_BOXPLOT_SU_PDF, "\n")
cat("-", OUT_BOXPLOT_USD_PNG, "\n")
cat("-", OUT_BOXPLOT_USD_PDF, "\n")
cat("-", OUT_BOXPLOT_COMBINED_PNG, "\n")
cat("-", OUT_BOXPLOT_COMBINED_PDF, "\n")
cat("Saved descriptive growth trend outputs in:", OUT_GROWTH_TREND_DIR, "\n")
cat("-", OUT_GROWTH_FACTORS, "\n")
cat("-", OUT_GROWTH_SUMMARY, "\n")
cat("-", OUT_GROWTH_FIG_PNG, "\n")
cat("-", OUT_GROWTH_FIG_PDF, "\n")
