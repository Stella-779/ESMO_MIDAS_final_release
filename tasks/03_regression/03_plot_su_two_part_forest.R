rm(list = ls())

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

library(dplyr)
library(stringr)
library(ggplot2)
library(patchwork)

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
RESULT_DIR <- file.path(Sys.getenv("TWO_PART_OUT_ROOT", file.path(FINAL_DATA_ROOT, "regression/two_part/results/results_su")), "main_full_sample")
OUT_DIR <- Sys.getenv("FOREST_OUT_DIR", file.path(FINAL_DATA_ROOT, "regression/two_part/forest_plot_su"))
OUT_PDF <- file.path(OUT_DIR, "figure3_two_part_model_forest_plot.pdf")
OUT_TIFF <- file.path(OUT_DIR, "two_part_model_forest_plot.tiff")
OUT_PLOT_DATA <- file.path(OUT_DIR, "two_part_model_forest_plot_data.csv")
OUT_METRICS <- file.path(OUT_DIR, "two_part_model_forest_header_metrics.csv")
PREDICTORS <- c("no_benefit_indicator", "log_daly", "log_gni", "current_health_expenditure_gdp")
MODEL_NAMES <- c("part1_logistic_PY_gt_0", "part2_gamma_EY_given_Y_gt_0")
SUBGROUPS <- c("overall", "solid", "hematologic", "orphan", "non_orphan")
read_result <- function(name) read.csv(file.path(RESULT_DIR, name), stringsAsFactors = FALSE)

label_term <- function(x) {
  dplyr::case_when(
    x == "no_benefit_indicator" ~ "Without substantial clinical benefit",
    x == "log_daly" ~ "log(DALY)",
    x == "log_gni" ~ "log(GNI)",
    x == "current_health_expenditure_gdp" ~ "Current health expenditure (% of GDP)",
    TRUE ~ x
  )
}

display_name <- function(subgroup_key) {
  dplyr::case_when(
    subgroup_key == "overall" ~ "Overall",
    subgroup_key == "solid" ~ "Solid tumour drugs",
    subgroup_key == "hematologic" ~ "Haematologic tumour drugs",
    subgroup_key == "orphan" ~ "Orphan drugs",
    subgroup_key == "non_orphan" ~ "Non-orphan drugs",
    TRUE ~ subgroup_key
  )
}

coef_all <- bind_rows(read_result("two_part_overall_model_coefficients.csv"),
                      read_result("two_part_stratified_model_coefficients.csv"))
analysis_data <- read_result("analysis_dataset_two_part.csv")
sample_counts <- bind_rows(read_result("two_part_overall_sample_counts.csv"),
                          read_result("two_part_stratified_sample_counts.csv"))
required_coef <- c("subgroup", "model", "term", "estimate", "std_error", "p_value",
                   "residual_df", "inference_distribution")
if (!all(required_coef %in% names(coef_all)))
  stop("Incomplete coefficient files; rerun 02_fit_su_two_part_model.R before plotting.")
if (anyNA(coef_all[required_coef]) ||
    any(!is.finite(as.matrix(coef_all[c("estimate", "std_error", "p_value", "residual_df")]))) ||
    any(coef_all$std_error <= 0) || any(coef_all$residual_df <= 0) ||
    any(coef_all$p_value < 0 | coef_all$p_value > 1))
  stop("Invalid coefficient estimates, standard errors, p-values or degrees of freedom.")
expected <- expand.grid(subgroup = SUBGROUPS, model = MODEL_NAMES,
                        term = c("(Intercept)", PREDICTORS), stringsAsFactors = FALSE)
keys <- c("subgroup", "model", "term")
if (anyDuplicated(coef_all[keys]) || nrow(anti_join(expected, coef_all, by = keys)) ||
    nrow(anti_join(coef_all, expected, by = keys)))
  stop("Missing, duplicate or unexpected model/subgroup/predictor coefficients.")
expected_distribution <- ifelse(coef_all$model == MODEL_NAMES[1], "normal", "t")
if (any(coef_all$inference_distribution != expected_distribution))
  stop("Unexpected model inference distribution.")
statistic <- coef_all$estimate / coef_all$std_error
expected_p <- ifelse(expected_distribution == "normal", 2 * pnorm(-abs(statistic)),
                     2 * pt(-abs(statistic), df = coef_all$residual_df))
if (any(abs(expected_p - coef_all$p_value) > 1e-10))
  stop("Coefficient p-values do not match the stated inference convention.")
if (anyDuplicated(analysis_data[c("drug", "country")]) ||
    anyNA(analysis_data[c("drug", "country", "tumor_group", "orphan_group")]) ||
    any(!is.finite(analysis_data$y_su_per_10k_8q)))
  stop("Invalid analysis dataset for forest sample counts.")
if (anyDuplicated(sample_counts$subgroup) || !setequal(sample_counts$subgroup, SUBGROUPS))
  stop("Missing or duplicate saved sample counts.")
metrics_df <- bind_rows(lapply(SUBGROUPS, function(sg) {
  d <- if (sg == "overall") analysis_data else if (sg %in% c("solid", "hematologic"))
    filter(analysis_data, tumor_group == sg) else filter(analysis_data, orphan_group == sg)
  saved <- filter(sample_counts, subgroup == sg)
  n1 <- nrow(d); n2 <- sum(d$y_su_per_10k_8q > 0)
  if (n1 != saved$n_rows_part1 || n2 != saved$n_positive_part2 ||
      n_distinct(d$drug) != saved$n_drugs || n_distinct(d$country) != saved$n_countries)
    stop("Saved sample counts disagree with analysis dataset: ", sg)
  for (i in seq_along(MODEL_NAMES)) {
    rows <- filter(coef_all, subgroup == sg, model == MODEL_NAMES[i])
    if (any(rows$residual_df != c(n1, n2)[i] - length(c("(Intercept)", PREDICTORS))))
      stop("Model degrees of freedom disagree with sample size: ", sg)
  }
  data.frame(subgroup = sg, subgroup_display = display_name(sg), n_part1 = n1, n_part2 = n2)
})) %>% mutate(subgroup_header = paste0(str_wrap(subgroup_display, width = 24),
                                      "\nPart 1: N=", n_part1, "\nPart 2: N=", n_part2))

term_order <- c("no_benefit_indicator", "log_daly", "log_gni", "current_health_expenditure_gdp")
subgroup_order <- c("overall", "solid", "hematologic", "orphan", "non_orphan")

plot_df <- coef_all %>%
  filter(subgroup %in% subgroup_order, term %in% term_order) %>%
  mutate(
    part = case_when(
      str_detect(model, "^part1") ~ "Part 1",
      str_detect(model, "^part2") ~ "Part 2",
      TRUE ~ NA_character_
    ),
    critical_value = if_else(inference_distribution == "normal", qnorm(0.975), qt(0.975, residual_df)),
    ci_low = exp(estimate - critical_value * std_error),
    ci_high = exp(estimate + critical_value * std_error),
    effect = exp(estimate),
    term_label = str_wrap(label_term(term), width = 34),
    term_label = factor(term_label, levels = rev(str_wrap(label_term(term_order), width = 34))),
    significant = if_else(p_value < 0.05, "Yes", "No")
  ) %>%
  filter(!is.na(part)) %>%
  left_join(metrics_df %>% select(subgroup, subgroup_header), by = "subgroup") %>%
  mutate(
    subgroup_header = factor(
      subgroup_header,
      levels = metrics_df %>%
        arrange(match(subgroup, subgroup_order)) %>%
        pull(subgroup_header)
    ),
    part = factor(part, levels = c("Part 1", "Part 2"))
  )

if (nrow(plot_df) == 0) stop("No rows available for plotting after filtering.")

if (any(!is.finite(as.matrix(plot_df[c("effect", "ci_low", "ci_high")]))) ||
    any(plot_df$ci_low <= 0)) stop("Effect ratios or confidence limits cannot be plotted on a log scale.")
x_span <- range(log(c(plot_df$ci_low, plot_df$ci_high, 1)))
x_pad <- 0.08 * diff(x_span)
x_limits <- exp(c(x_span[1] - x_pad, x_span[2] + x_pad))
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write.csv(plot_df, OUT_PLOT_DATA, row.names = FALSE, na = "")
write.csv(metrics_df, OUT_METRICS, row.names = FALSE, na = "")

build_part_plot <- function(part_name, show_x_axis = TRUE, show_headers = TRUE) {
  ggplot(plot_df %>% filter(part == part_name), aes(x = effect, y = term_label)) +
    geom_vline(xintercept = 1, linewidth = 0.5, linetype = "dashed", color = "#8D8D8D") +
    geom_segment(
      aes(x = ci_low, xend = ci_high, y = term_label, yend = term_label, color = significant),
      linewidth = 0.6,
      alpha = 0.95
    ) +
    geom_point(
      aes(fill = significant),
      shape = 21,
      size = 2.4,
      stroke = 0.35,
      color = "black",
      alpha = 0.95
    ) +
    facet_grid(. ~ subgroup_header, scales = "fixed") +
    scale_fill_manual(values = c("No" = "#B54708", "Yes" = "#3E6FB4"), guide = "none") +
    scale_color_manual(values = c("No" = "#B54708", "Yes" = "#3E6FB4"), guide = "none") +
    scale_x_log10(limits = x_limits, breaks = scales::breaks_log(n = 5)) +
    labs(
      x = if (show_x_axis) "Ratio (95% CI; logarithmic scale)" else NULL,
      y = NULL
    ) +
    theme_bw(base_size = 14) +
    theme(
      panel.background = element_rect(fill = "transparent", color = NA),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major.y = element_line(color = "#F2F2F2", linewidth = 0.3),
      panel.grid.major.x = element_line(color = "#ECECEC", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      strip.background = if (show_headers) element_rect(fill = "white", color = NA) else element_blank(),
      strip.text.x = if (show_headers) {
        element_text(face = "bold", size = 13.6, lineheight = 1.1, margin = margin(5, 4, 5, 4))
      } else {
        element_blank()
      },
      panel.border = element_blank(),
      axis.line = element_line(color = "black", linewidth = 0.35),
      axis.text.y = element_text(size = 16, color = "#222222"),
      axis.text.x = if (show_x_axis) element_text(size = 12.7) else element_blank(),
      axis.title.x = if (show_x_axis) element_text(size = 14) else element_blank(),
      axis.title.y = element_blank(),
      panel.spacing.x = grid::unit(0.45, "lines"),
      plot.margin = margin(10, 14, 10, 28)
    )
}

p_part1 <- build_part_plot("Part 1", show_x_axis = FALSE, show_headers = TRUE)
p_part2 <- build_part_plot("Part 2", show_x_axis = TRUE, show_headers = FALSE)

p <- p_part1 / p_part2 +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = list(c("A  Part 1", "B  Part 2"))) &
  theme(
    plot.tag = element_text(face = "bold", size = 16, hjust = 0),
    plot.tag.position = c(0.01, 0.995)
  )

ggsave(
  filename = OUT_PDF,
  plot = p,
  width = 17.5,
  height = 8.4,
  units = "in",
  device = cairo_pdf,
  bg = "transparent"
)

ggsave(
  filename = OUT_TIFF,
  plot = p,
  width = 17.5,
  height = 8.4,
  units = "in",
  dpi = 600,
  bg = "transparent"
)

cat("Saved PDF:", OUT_PDF, "\n")
cat("Saved TIFF:", OUT_TIFF, "\n")
cat("Saved plot data:", OUT_PLOT_DATA, "\n")
cat("Saved header metrics:", OUT_METRICS, "\n")
