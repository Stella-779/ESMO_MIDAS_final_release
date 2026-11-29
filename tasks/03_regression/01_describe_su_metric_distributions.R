rm(list = ls())

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

library(dplyr)
library(stringr)
library(ggplot2)
library(patchwork)
source("tasks/helpers/figure_collection_style.R", local = TRUE)

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
COVARIATE_DIR <- file.path(FINAL_DATA_ROOT, "covariate_construction")
PATH_Y <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_DALY <- file.path(COVARIATE_DIR, "drug_country_year_log_daly.csv")
PATH_GNI <- file.path(COVARIATE_DIR, "drug_country_log_gni.csv")
PATH_CHEX <- file.path(COVARIATE_DIR, "drug_country_current_health_expenditure_gdp.csv")
PATH_OUT_DIR <- Sys.getenv("DISTRIBUTION_OUT_DIR", file.path(FINAL_DATA_ROOT, "regression/metric_distributions_su_eu_us"))
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"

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

# Build one analysis table with requested Y/X metrics.
y_df <- read.csv(PATH_Y, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    y_su_per_10k_8q = suppressWarnings(as.numeric(y_su_per_10k_8q))
  )

daly_df <- read.csv(PATH_DALY, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  transmute(
    drug = molecule_std,
    country = normalize_country(country),
    log_daly = suppressWarnings(as.numeric(log_daly))
  )

gni_df <- read.csv(PATH_GNI, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  transmute(
    drug = molecule_std,
    country = normalize_country(country),
    log_gni = suppressWarnings(as.numeric(log_gni))
  )

chex_df <- read.csv(PATH_CHEX, check.names = FALSE, na.strings = "", stringsAsFactors = FALSE) %>%
  transmute(
    drug = molecule_std,
    country = normalize_country(country),
    current_health_expenditure_gdp = suppressWarnings(as.numeric(current_health_expenditure_gdp))
  )

# Each join must preserve one row per drug-country pair.
for (input in list(y_df, daly_df, gni_df, chex_df)) {
  keys <- input[c("drug", "country")]
  if (anyNA(keys) || any(keys$drug == "") || any(keys$country == "") || anyDuplicated(keys))
    stop("Missing or duplicate drug-country keys in distribution inputs.")
}
metrics_df <- y_df %>%
  left_join(daly_df, by = c("drug", "country")) %>%
  left_join(gni_df, by = c("drug", "country")) %>%
  left_join(chex_df, by = c("drug", "country"))

eu_us_set <- read.csv(
  PATH_EU_US_REF,
  check.names = FALSE,
  stringsAsFactors = FALSE
) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "") %>%
  distinct() %>%
  pull(country)

eu_set <- setdiff(eu_us_set, "UNITED STATES OF AMERICA")

metrics_df <- metrics_df %>%
  mutate(
    region = case_when(
      country %in% eu_set ~ "EU",
      country == "UNITED STATES OF AMERICA" ~ "US",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(region))

metric_columns <- c("y_su_per_10k_8q", "log_daly", "log_gni", "current_health_expenditure_gdp")
if (!nrow(metrics_df) || !setequal(metrics_df$country, eu_us_set))
  stop("Outcome coverage differs from the US/European country reference.")
invalid_rows <- metrics_df %>%
  filter(if_any(all_of(metric_columns), ~ !is.finite(.x)))
if (nrow(invalid_rows))
  stop("Missing/non-finite metrics for US/European pairs: ",
       paste(head(paste(invalid_rows$drug, invalid_rows$country, sep = " / "), 10), collapse = ", "))

plot_hist_density <- function(data, var_name, x_label, panel_title) {
  d <- data %>%
    transmute(value = .data[[var_name]]) %>%
    filter(!is.na(value))

  ggplot(d, aes(x = value)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#9FC5E8", color = "white", alpha = 0.8) +
    geom_density(color = "#0B5394", linewidth = 1.1, na.rm = TRUE) +
    labs(
      title = panel_title,
      x = x_label,
      y = "Density"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 12.5, hjust = 0),
      axis.title = element_text(size = 11.5),
      axis.text = element_text(size = 10.5),
      panel.grid.minor = element_blank()
    )
}

p_a <- plot_hist_density(
  metrics_df,
  "y_su_per_10k_8q",
  "Two-year consumption (standard units per 10,000 population)",
  "Two-year consumption of medicine-country pair"
)

p_b <- plot_hist_density(
  metrics_df,
  "log_daly",
  "log(DALY)",
  "log(DALY)"
)

p_c <- plot_hist_density(
  metrics_df,
  "log_gni",
  "log(GNI)",
  "log(GNI)"
)
p_c <- p_c + labs(x = "log(GNI per capita, Atlas method\n(current US dollars))")

p_d <- plot_hist_density(
  metrics_df,
  "current_health_expenditure_gdp",
  "Current health expenditure (% of GDP)",
  "Current health expenditure (% of GDP)"
)

p_a <- figure_collection_style_appendix_plot(p_a, "Figure 6A typography")
p_b <- figure_collection_style_appendix_plot(p_b, "Figure 6B typography")
p_c <- figure_collection_style_appendix_plot(p_c, "Figure 6C typography")
p_d <- figure_collection_style_appendix_plot(p_d, "Figure 6D typography")
p_a <- figure_collection_set_compact_plot_margins(p_a, "Figure 6A layout")
p_b <- figure_collection_set_compact_plot_margins(p_b, "Figure 6B layout")
p_c <- figure_collection_set_compact_plot_margins(p_c, "Figure 6C layout")
p_d <- figure_collection_set_compact_plot_margins(p_d, "Figure 6D layout")

combined_plot <- (p_a + p_b) / (p_c + p_d) +
  plot_annotation(tag_levels = list(c("A", "B", "C", "D"))) &
  theme(
    plot.tag = element_text(face = "bold", size = 8.5),
    plot.tag.position = c(0.01, 0.99)
  )

dir.create(PATH_OUT_DIR, recursive = TRUE, showWarnings = FALSE)

ggsave(
  file.path(PATH_OUT_DIR, "metric_distributions_su_eu_us_combined.pdf"),
  combined_plot,
  width = 10.5,
  height = 6.8,
  device = cairo_pdf
)

ggsave(
  file.path(PATH_OUT_DIR, "metric_distributions_su_eu_us_combined.png"),
  combined_plot,
  width = 10.5,
  height = 6.8,
  dpi = 600
)

panel_dir <- file.path(PATH_OUT_DIR, "hist_density_metrics")
dir.create(panel_dir, recursive = TRUE, showWarnings = FALSE)
panel_exports <- c(
  file.path(panel_dir, "combined_hist_density_y_su_per_10k_8q.png"),
  file.path(panel_dir, "combined_hist_density_log_daly.png"),
  file.path(panel_dir, "combined_hist_density_log_gni.png"),
  file.path(panel_dir, "combined_hist_density_current_health_expenditure_gdp.png")
)
panel_plots <- list(p_a, p_b, p_c, p_d)
for (i in seq_along(panel_exports))
  ggsave(panel_exports[[i]], panel_plots[[i]], width = 5.25, height = 3.4, dpi = 600)

cat("Saved plots in:", PATH_OUT_DIR, "\n")
print(list.files(PATH_OUT_DIR, pattern = "\\.(png|pdf)$", full.names = TRUE))
