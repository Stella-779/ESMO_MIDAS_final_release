rm(list = ls())
if (dir.exists(".Rlibs")) .libPaths(c(normalizePath(".Rlibs"), .libPaths()))
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
})

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
GROWTH_ROOT <- Sys.getenv("QUARTERLY_GROWTH_ROOT", file.path(FINAL_DATA_ROOT, "growth_rate"))
BASE_DIR <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/distribution")
PATH_PANEL <- file.path(BASE_DIR, "data/drug_level_quarterly_panel_su_usd_per10k.csv")
OUT_DIR <- file.path(BASE_DIR, "figures")

panel_df <- read_csv(PATH_PANEL, show_col_types = FALSE)
required <- c("drug", "post_q", "esmo_group", "su_per_10k_q_drug", "usd_per_10k_q_drug")
if (!all(required %in% names(panel_df))) stop("Quarterly panel is missing required columns.")
panel_df <- select(panel_df, all_of(required))
if (!nrow(panel_df) || anyNA(panel_df) || any(panel_df$drug == "") ||
    anyDuplicated(panel_df[c("drug", "post_q")]) ||
    any(!panel_df$post_q %in% 1:8) ||
    any(!panel_df$esmo_group %in% c("with benefit", "without benefit")))
  stop("Invalid drug-quarter keys, quarter numbers or SCB labels.")
coverage <- panel_df %>% group_by(drug) %>%
  summarise(n_quarters = n(), n_classes = n_distinct(esmo_group), .groups = "drop")
if (any(coverage$n_quarters != 8L) || any(coverage$n_classes != 1L))
  stop("Each drug must have eight quarters and one consistent SCB classification.")
values <- panel_df[c("su_per_10k_q_drug", "usd_per_10k_q_drug")]
if (any(!vapply(values, function(x) is.numeric(x) && all(is.finite(x)) && all(x > -1), logical(1))))
  stop("Outcomes must be finite and greater than -1 for log1p; do not silently omit or recode them.")

plot_df <- bind_rows(
  panel_df %>% transmute(metric = "SU per 10k", value = su_per_10k_q_drug, esmo_group),
  panel_df %>% transmute(metric = "USD per 10k", value = usd_per_10k_q_drug, esmo_group)
) %>% mutate(
  esmo_group = factor(esmo_group, levels = c("with benefit", "without benefit"),
                      labels = c("Substantial clinical benefit", "Without substantial clinical benefit")),
  metric = factor(metric, levels = c("SU per 10k", "USD per 10k")),
  value_log1p = log1p(value))

build_distribution_plot <- function(value_column, x_label, title) {
  ggplot(plot_df, aes(x = .data[[value_column]], fill = esmo_group, color = esmo_group)) +
    geom_histogram(aes(y = after_stat(density)), bins = 30, alpha = 0.25, position = "identity") +
    geom_density(linewidth = 1.0, alpha = 0.95, adjust = 1.1) +
    facet_wrap(~ metric, scales = "free", ncol = 2) +
    scale_fill_manual(values = c("Substantial clinical benefit" = "#2166AC", "Without substantial clinical benefit" = "#B2182B")) +
    scale_color_manual(values = c("Substantial clinical benefit" = "#2166AC", "Without substantial clinical benefit" = "#B2182B")) +
    labs(x = x_label, y = "Density", fill = NULL, color = NULL, title = title,
         subtitle = "Country-summed standardised outcomes; drug-quarter observations pooled across Q1–Q8",
         caption = "Densities are normalised within each SCB group; smoothing may extend beyond observed values.") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top", panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"), plot.caption = element_text(hjust = 0))
}
p_raw <- build_distribution_plot("value", "Quarterly country-summed outcome per 10,000 population",
                                  "Distribution of quarterly medicine-level outcomes")
p_log <- build_distribution_plot("value_log1p", "log(1 + quarterly country-summed outcome per 10,000 population)",
                                  "Distribution of log-transformed quarterly medicine-level outcomes")

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
plots <- list(hist_density_quarterly_y_su_usd_per10k = p_raw,
              hist_density_quarterly_y_log1p_su_usd_per10k = p_log)
for (name in names(plots)) {
  ggsave(file.path(OUT_DIR, paste0(name, ".png")), plots[[name]], width = 12, height = 5.6, dpi = 320)
  ggsave(file.path(OUT_DIR, paste0(name, ".pdf")), plots[[name]], width = 12, height = 5.6, device = cairo_pdf)
}
cat("Saved distribution figures in:", OUT_DIR, "\n")
