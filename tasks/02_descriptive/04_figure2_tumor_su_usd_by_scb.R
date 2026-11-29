# Run from the repository root. Sum country-standardised outcomes, not pooled rates.
if (dir.exists(".Rlibs")) .libPaths(c(normalizePath(".Rlibs"), .libPaths()))
suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
})
source("tasks/helpers/drug_metadata.R")
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
OUT_TABLE_DIR <- Sys.getenv("TUMOUR_OUT_TABLE_DIR", file.path(FINAL_DATA_ROOT, "description/tables/describe_su_usd_by_tumor_esmo"))
OUT_FIG_DIR <- Sys.getenv("TUMOUR_OUT_FIG_DIR", file.path(FINAL_DATA_ROOT, "description/figures/describe_su_usd_by_tumor_esmo"))
read_input <- function(path) read_csv(path, show_col_types = FALSE)
normalise_country <- function(x) {
  recode(str_squish(toupper(x)), "CZECH REPUBLIC" = "CZECHIA",
         "US" = "UNITED STATES OF AMERICA", "USA" = "UNITED STATES OF AMERICA",
         "UNITED STATES" = "UNITED STATES OF AMERICA", "UK" = "UNITED KINGDOM")
}
su <- read_input(file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")) %>%
  transmute(drug, country = normalise_country(country), consumption = y_su_per_10k_8q)
usd <- read_input(file.path(OUTCOME_DIR, "drug_country_usd_per_10k_8q_2024q4.csv")) %>%
  transmute(drug, country = normalise_country(country), expenditure = usd_per_10k_8q_2024q4_sum)
metadata <- read_drug_metadata() %>%
  transmute(drug_name = drug, drug = drug_std, indication = fda_initial_indication,
            disease_category = analysis_disease_category,
            scb = recode(scb_category, "with benefit" = "SCB", "without benefit" = "Non-SCB"),
            tumour_group = recode(analysis_tumour_group, "Solid tumor" = "Solid tumours",
                                  "Hematologic tumor" = "Haematologic tumours"))
countries <- read_input("data/raw/country_name/eu_us_country_name_list.csv") %>%
  transmute(country = normalise_country(country_name)) %>% distinct()
if (anyNA(countries$country) || any(countries$country == "")) stop("Missing country reference keys.")
for (outcome in list(su, usd)) {
  keys <- outcome[c("drug", "country")]
  if (anyNA(keys) || any(keys$drug == "") || any(keys$country == "") || anyDuplicated(keys))
    stop("Missing or duplicate outcome drug-country keys.")
}
if (!setequal(union(su$drug, usd$drug), metadata$drug))
  stop("Outcome and metadata medicine lists differ; rebuild/verify inputs.")
pairs <- full_join(su, usd, by = c("drug", "country")) %>%
  semi_join(countries, by = "country") %>% left_join(metadata, by = "drug")
if (any(!is.finite(pairs$consumption)) || any(!is.finite(pairs$expenditure)))
  stop("Missing/non-finite outcomes in US/European pairs.")
if (!setequal(pairs$drug, metadata$drug) || !setequal(pairs$country, countries$country))
  stop("US/European outcome coverage differs from metadata or country references.")
# No positive-utilisation restriction; retain zeros and negatives unchanged.
summary <- pairs %>% group_by(tumour_group, scb) %>%
  summarise(n_drugs = n_distinct(drug), n_pairs = n(),
            consumption = sum(consumption), expenditure = sum(expenditure), .groups = "drop") %>%
  group_by(tumour_group) %>%
  mutate(total_drugs = sum(n_drugs), total_consumption = sum(consumption),
         total_expenditure = sum(expenditure),
         consumption_percent = if_else(total_consumption > 0, 100 * consumption / total_consumption, NA_real_),
         expenditure_percent = if_else(total_expenditure > 0, 100 * expenditure / total_expenditure, NA_real_)) %>% ungroup()
stopifnot(isTRUE(all.equal(sum(summary$consumption), sum(pairs$consumption))),
          isTRUE(all.equal(sum(summary$expenditure), sum(pairs$expenditure))),
          sum(summary$n_drugs) == n_distinct(pairs$drug))
dir.create(OUT_TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_FIG_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(pairs, file.path(OUT_TABLE_DIR, "tumour_group_drug_country.csv"))
write_csv(summary, file.path(OUT_TABLE_DIR, "tumour_group_summary.csv"))
country_summary <- pairs %>% group_by(country, tumour_group, scb) %>%
  summarise(consumption = sum(consumption), expenditure = sum(expenditure), .groups = "drop")
write_csv(country_summary, file.path(OUT_TABLE_DIR, "tumour_group_country_summary.csv"))
drug_summary <- pairs %>% group_by(drug, drug_name, indication, disease_category, tumour_group, scb) %>%
  summarise(su_per_10k_8q = sum(consumption), usd_per_10k_8q = sum(expenditure), .groups = "drop") %>%
  mutate(usd_per_su = if_else(su_per_10k_8q > 0, usd_per_10k_8q / su_per_10k_8q, NA_real_))
# usd_per_su is a ratio of summed standardised amounts, not an observed drug price.
write_csv(drug_summary, file.path(OUT_TABLE_DIR, "drug_level_su_usd_by_tumor_esmo.csv"))
tumor_group_summary_df <- summary %>%
  transmute(tumor_group = tumour_group, esmo_group = if_else(scb == "SCB", "with benefit", "without benefit"),
            overall_su_per_10k_8q = consumption, overall_usd_per_10k_8q = expenditure)
tumor_group_drug_count_df <- summary %>% group_by(tumour_group) %>%
  summarise(n_drugs_tumor_group = sum(n_drugs), n_drugs_without_benefit = sum(n_drugs[scb == "Non-SCB"]), .groups = "drop") %>%
  rename(tumor_group = tumour_group)
tumor_group_share_table_df <- tumor_group_summary_df %>%
  mutate(esmo_group_key = if_else(esmo_group == "with benefit", "with_benefit", "without_benefit")) %>%
  select(tumor_group, esmo_group_key, overall_su_per_10k_8q, overall_usd_per_10k_8q) %>%
  pivot_wider(
    names_from = esmo_group_key,
    values_from = c(overall_su_per_10k_8q, overall_usd_per_10k_8q),
    values_fill = 0
  ) %>%
  left_join(tumor_group_drug_count_df, by = "tumor_group") %>%
  transmute(
    `Tumour group` = tumor_group,
    `N of drugs for each tumour group` = n_drugs_tumor_group,
    `N of drugs without benefit` = n_drugs_without_benefit,
    `Consumption with benefit` = overall_su_per_10k_8q_with_benefit,
    `Consumption without benefit` = overall_su_per_10k_8q_without_benefit,
    `% consumption without benefit` = if_else(
      (`Consumption with benefit` + `Consumption without benefit`) > 0,
      `Consumption without benefit` / (`Consumption with benefit` + `Consumption without benefit`),
      NA_real_
    ),
    `Expenditure with benefit` = overall_usd_per_10k_8q_with_benefit,
    `Expenditure without benefit` = overall_usd_per_10k_8q_without_benefit,
    `% expenditure without benefit` = if_else(
      (`Expenditure with benefit` + `Expenditure without benefit`) > 0,
      `Expenditure without benefit` / (`Expenditure with benefit` + `Expenditure without benefit`),
      NA_real_
    )
  ) %>%
  arrange(`Tumour group`)

write_csv(tumor_group_share_table_df, file.path(OUT_TABLE_DIR, "share_su_usd_by_solid_hematologic_esmo.csv"))

# Keep genuine endpoints exact; do not display small positive shares as zero/100.
format_percent <- function(x) {
  label <- sprintf("%.1f%%", x)
  label[!is.na(x) & x > 0 & sprintf("%.1f", x) == "0.0"] <- "<0.1%"
  label[!is.na(x) & x < 100 & sprintf("%.1f", x) == "100.0"] <- ">99.9%"
  label[is.na(x)] <- ""
  label
}
plot_data <- summary %>% select(tumour_group, scb, consumption_percent, expenditure_percent) %>%
  pivot_longer(ends_with("_percent"), names_to = "outcome", values_to = "percent") %>%
  mutate(outcome = factor(outcome, levels = c("consumption_percent", "expenditure_percent"),
                          labels = c("A  Consumption", "B  Expenditure")),
         tumour_group = factor(tumour_group, levels = c("Haematologic tumours", "Solid tumours")),
         scb = factor(scb, levels = c("Non-SCB", "SCB")))
group_labels <- summary %>% distinct(tumour_group, total_drugs) %>%
  mutate(label = paste0(tumour_group, "\n(n = ", total_drugs, ")"))
group_labels <- setNames(group_labels$label, group_labels$tumour_group)
p <- ggplot(plot_data, aes(percent, tumour_group, fill = scb)) +
  geom_col(width = 0.65, colour = "black", linewidth = 0.15) +
  geom_text(aes(label = format_percent(percent)), position = position_stack(vjust = 0.5),
            colour = "white", size = 3.5) +
  facet_wrap(~outcome, ncol = 1) +
  scale_fill_manual(values = c("SCB" = "#2166AC", "Non-SCB" = "#B2182B"),
                    breaks = c("SCB", "Non-SCB"),
                    labels = c("Substantial clinical benefit", "Without substantial clinical benefit")) +
  scale_y_discrete(labels = group_labels) +
  coord_cartesian(xlim = c(0, 100)) +
  scale_x_continuous(breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%"), expand = expansion(mult = 0)) +
  labs(x = "Share of total (%)", y = NULL, fill = NULL) +
  theme_minimal(base_size = 11, base_family = "sans") +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0, size = 12),
        axis.text.y = element_text(colour = "black", size = 10, lineheight = 1.05),
        axis.ticks = element_blank(),
        legend.position = "bottom", legend.text = element_text(size = 9),
        plot.margin = margin(10, 12, 10, 10))
ggsave(file.path(OUT_FIG_DIR, "tumour_group_scb.pdf"), p, width = 7.2, height = 4.2, device = cairo_pdf)
ggsave(file.path(OUT_FIG_DIR, "tumour_group_scb.png"), p, width = 7.2, height = 4.2, dpi = 220)
caption <- paste(
  "Supplementary figure. Two-year consumption and expenditure by substantial clinical benefit (SCB),",
  "within solid and haematologic tumour groups in the US and European sample.",
  "Bars show SCB/non-SCB shares of consumption (A) and expenditure (B).",
  "Drug-country outcomes are standardised per 10,000 population before summing across drugs and countries,",
  "preserving the original Figure 2 aggregation. These sums are not pooled-population rates or country medians.",
  paste(paste0(summary$tumour_group, ", ", summary$scb, ": ", summary$n_drugs, " drugs"), collapse = "; "),
  "Zeros and negative observations are retained as in the original descriptive analysis.",
  "The broad-group summaries are descriptive and do not account for differences in treatment context.")
writeLines(caption, file.path(OUT_FIG_DIR, "tumour_group_scb_caption.txt"))
cat("Saved broad-group outputs to:", OUT_TABLE_DIR, "and", OUT_FIG_DIR, "\n")
cat("Drugs:", n_distinct(pairs$drug), "Countries:", n_distinct(pairs$country), "Pairs:", nrow(pairs), "\n")
cat("Zero consumption pairs:", sum(pairs$consumption == 0),
    "Negative consumption pairs:", sum(pairs$consumption < 0), "\n")
print(summary, width = Inf)
