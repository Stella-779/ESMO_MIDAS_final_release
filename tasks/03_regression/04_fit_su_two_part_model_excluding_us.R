rm(list = ls())

if (dir.exists(".Rlibs")) .libPaths(c(normalizePath(".Rlibs"), .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUT_ROOT <- Sys.getenv("TWO_PART_OUT_ROOT", file.path(FINAL_DATA_ROOT, "regression/two_part/results/results_su"))
PATH_MAIN_DIR <- file.path(OUT_ROOT, "main_full_sample")
OUT_DIR <- file.path(OUT_ROOT, "sensitivity_excluding_us")
PATH_FULL_DATASET <- file.path(PATH_MAIN_DIR, "analysis_dataset_two_part.csv")
PATH_FULL_COEF <- file.path(PATH_MAIN_DIR, "two_part_overall_model_coefficients.csv")

OUT_DATASET <- file.path(OUT_DIR, "analysis_dataset_two_part_excluding_us.csv")
OUT_OVERALL_SAMPLE <- file.path(OUT_DIR, "two_part_overall_sample_counts_excluding_us.csv")
OUT_OVERALL_COEF <- file.path(OUT_DIR, "two_part_overall_model_coefficients_excluding_us.csv")
OUT_OVERALL_FIT <- file.path(OUT_DIR, "two_part_overall_model_fit_stats_excluding_us.csv")
OUT_PART2_COEF <- file.path(OUT_DIR, "part2_gamma_glm_coefficients_excluding_us.csv")
OUT_PART2_FIT <- file.path(OUT_DIR, "part2_gamma_glm_fit_stats_excluding_us.csv")
OUT_PART2_PRED <- file.path(OUT_DIR, "part2_gamma_glm_predictions_summary_excluding_us.csv")
OUT_COMPARISON <- file.path(OUT_DIR, "two_part_overall_no_benefit_comparison_full_vs_excluding_us.csv")

US_COUNTRY <- "UNITED STATES OF AMERICA"

FORMULA_OVERALL_PART1 <- y_positive ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp
FORMULA_OVERALL_PART2 <- y_su_per_10k_8q ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp

REQUIRED_MODEL_VARS <- c(
  "y_su_per_10k_8q",
  "y_positive",
  "no_benefit_indicator",
  "log_daly",
  "log_gni",
  "current_health_expenditure_gdp"
)

validate_keys <- function(data, keys, label) {
  k <- data[, keys, drop = FALSE]
  if (anyNA(k) || any(vapply(k, function(x) any(as.character(x) == ""), logical(1))) || anyDuplicated(k))
    stop("Missing or duplicate keys in ", label)
}

check_model <- function(model, label) {
  if (!isTRUE(model$converged)) stop("Model did not converge: ", label)
  if (model$rank < ncol(model.matrix(model))) stop("Rank-deficient model: ", label)
  if (df.residual(model) <= 0) stop("No residual degrees of freedom: ", label)
  if (any(!is.finite(coef(model))) || any(!is.finite(vcov(model))))
    stop("Non-finite coefficients or covariance: ", label)
  if (isTRUE(model$boundary)) warning("Boundary fit requires review: ", label)
  # These checks do not replace separation, residual or influence diagnostics.
}

extract_coef_df <- function(model_obj, split_type, subgroup_id, model_name) {
  check_model(model_obj, paste(split_type, subgroup_id, model_name, sep = " / "))
  sm <- summary(model_obj)
  coef_df <- as.data.frame(sm$coefficients, stringsAsFactors = FALSE)
  coef_df$term <- rownames(coef_df)
  rownames(coef_df) <- NULL

  value_col_3 <- names(coef_df)[3]
  value_col_4 <- names(coef_df)[4]

  coef_df %>%
    transmute(
      split_type,
      subgroup = subgroup_id,
      model = model_name,
      term,
      estimate = Estimate,
      std_error = `Std. Error`,
      residual_df = df.residual(model_obj),
      inference_distribution = if (identical(model_obj$family$family, "binomial")) "normal" else "t",
      z_or_t_value = .data[[value_col_3]],
      p_value = .data[[value_col_4]],
      exp_estimate = exp(Estimate)
    )
}

extract_fit_row <- function(model_obj, split_type, subgroup_id, model_name, n_used) {
  sm <- summary(model_obj)
  if (inherits(model_obj, "glm") && identical(model_obj$family$family, "binomial")) {
    data.frame(
      split_type = split_type,
      subgroup = subgroup_id,
      model = model_name,
      n = n_used,
      metric_1_name = "AIC",
      metric_1_value = AIC(model_obj),
      metric_2_name = "deviance",
      metric_2_value = sm$deviance,
      metric_3_name = "null_deviance",
      metric_3_value = sm$null.deviance,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      split_type = split_type,
      subgroup = subgroup_id,
      model = model_name,
      n = n_used,
      metric_1_name = "AIC",
      metric_1_value = AIC(model_obj),
      metric_2_name = "deviance",
      metric_2_value = sm$deviance,
      metric_3_name = "dispersion",
      metric_3_value = sm$dispersion,
      stringsAsFactors = FALSE
    )
  }
}

if (!file.exists(PATH_FULL_DATASET)) {
  stop("Full analysis dataset not found. Run tasks/03_regression/02_fit_su_two_part_model.R first: ", PATH_FULL_DATASET)
}


full_df <- read_csv(PATH_FULL_DATASET, show_col_types = FALSE)
missing_vars <- setdiff(c("drug", "country", REQUIRED_MODEL_VARS), names(full_df))
if (length(missing_vars) > 0) {
  stop("Full analysis dataset is missing required variable(s): ", paste(missing_vars, collapse = ", "))
}
validate_keys(full_df, c("drug", "country"), "full analysis dataset")
if (any(!vapply(full_df[REQUIRED_MODEL_VARS], function(x) is.numeric(x) && all(is.finite(x)), logical(1))) ||
    any(!full_df$no_benefit_indicator %in% c(0, 1)) ||
    any(full_df$y_positive != as.integer(full_df$y_su_per_10k_8q > 0)))
  stop("Invalid model variables or positive-consumption indicator in full dataset.")
source("tasks/helpers/drug_metadata.R")
metadata <- read_drug_metadata()
if (!setequal(full_df$drug, metadata$drug_std) ||
    any(full_df$no_benefit_indicator != as.integer(metadata$scb_category[match(full_df$drug, metadata$drug_std)] == "without benefit")))
  stop("Full analysis dataset disagrees with current drug metadata; rerun script 02.")
if (!file.exists(PATH_FULL_COEF)) stop("Full-sample coefficients missing; rerun script 02.")
full_coef <- read_csv(PATH_FULL_COEF, show_col_types = FALSE)
expected_terms <- c("(Intercept)", "no_benefit_indicator", "log_daly", "log_gni", "current_health_expenditure_gdp")
expected_models <- c("part1_logistic_PY_gt_0", "part2_gamma_EY_given_Y_gt_0")
required_coef <- c("model", "term", "estimate", "std_error", "p_value", "exp_estimate", "residual_df", "inference_distribution")
if (!all(required_coef %in% names(full_coef))) stop("Full coefficients lack inference metadata; rerun script 02.")
validate_keys(full_coef, c("model", "term"), "full coefficients")
expected_keys <- expand.grid(model = expected_models, term = expected_terms)
if (nrow(anti_join(expected_keys, full_coef, by = c("model", "term"))) ||
    nrow(anti_join(full_coef, expected_keys, by = c("model", "term"))))
  stop("Incomplete or unexpected full-model coefficients.")
if (any(!is.finite(as.matrix(full_coef[c("estimate", "std_error", "p_value", "exp_estimate", "residual_df")]))))
  stop("Non-finite full-model coefficients.")
expected_df <- ifelse(full_coef$model == expected_models[1], nrow(full_df), sum(full_df$y_positive)) - length(expected_terms)
if (any(full_coef$residual_df != expected_df)) stop("Full-model sample size mismatch; rerun script 02.")

suspicious_us_names <- full_df %>%
  distinct(country) %>%
  filter(country %in% c("US", "USA", "UNITED STATES") | grepl("UNITED STATES|AMERICA", country, ignore.case = TRUE)) %>%
  pull(country) %>%
  setdiff(US_COUNTRY)

if (length(suspicious_us_names) > 0) {
  stop(
    "Potential US country labels other than '", US_COUNTRY, "' found: ",
    paste(suspicious_us_names, collapse = ", ")
  )
}

n_full <- nrow(full_df)
n_us <- sum(full_df$country == US_COUNTRY, na.rm = TRUE)
analysis_df <- full_df %>%
  filter(country != US_COUNTRY)

n_excluding_us <- nrow(analysis_df)
if (n_us == 0L || n_excluding_us != n_full - n_us ||
    any(analysis_df$country == US_COUNTRY)) {
  stop("US exclusion did not remove exactly the expected US rows.")
}



cat("Full analysis rows:", n_full, "\n")
cat("Rows excluded as", US_COUNTRY, ":", n_us, "\n")
cat("US-excluded analysis rows:", n_excluding_us, "\n")


part1_df <- analysis_df
part2_df <- analysis_df %>% filter(y_su_per_10k_8q > 0)

overall_sample_df <- data.frame(
  split_type = "overall_excluding_us",
  subgroup = "overall",
  n_rows_part1 = nrow(part1_df),
  n_positive_part2 = nrow(part2_df),
  n_drugs = n_distinct(part1_df$drug),
  n_countries = n_distinct(part1_df$country),
  n_rows_full_analysis_dataset = n_full,
  n_us_rows_excluded = n_us,
  stringsAsFactors = FALSE
)

if (nrow(part1_df) == 0 || n_distinct(part1_df$y_positive) < 2) {
  stop("Cannot fit US-excluded part 1 logistic model: insufficient rows or single outcome class.")
}

if (nrow(part2_df) < 5) {
  stop("Cannot fit US-excluded part 2 Gamma model: too few positive rows (<5).")
}

part1_model <- glm(
  FORMULA_OVERALL_PART1,
  data = part1_df,
  family = binomial(link = "logit")
)

part2_model <- glm(
  FORMULA_OVERALL_PART2,
  data = part2_df,
  family = Gamma(link = "log"),
  control = glm.control(maxit = 100)
)

overall_coef_df <- bind_rows(
  extract_coef_df(part1_model, "overall_excluding_us", "overall", "part1_logistic_PY_gt_0"),
  extract_coef_df(part2_model, "overall_excluding_us", "overall", "part2_gamma_EY_given_Y_gt_0")
)

overall_fit_df <- bind_rows(
  extract_fit_row(part1_model, "overall_excluding_us", "overall", "part1_logistic_PY_gt_0", nrow(part1_df)),
  extract_fit_row(part2_model, "overall_excluding_us", "overall", "part2_gamma_EY_given_Y_gt_0", nrow(part2_df))
)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(analysis_df, OUT_DATASET, na = "")
write_csv(overall_sample_df, OUT_OVERALL_SAMPLE, na = "")
write_csv(overall_coef_df, OUT_OVERALL_COEF, na = "")
write_csv(overall_fit_df, OUT_OVERALL_FIT, na = "")

part2_coef_compat <- overall_coef_df %>%
  filter(model == "part2_gamma_EY_given_Y_gt_0") %>%
  transmute(
    term,
    estimate,
    std_error,
    t_value = z_or_t_value,
    p_value,
    exp_estimate
  )

part2_sm <- summary(part2_model)
fitted_part2 <- fitted(part2_model)

part2_fit_compat <- data.frame(
  n_positive = nrow(part2_df),
  n_drugs = n_distinct(part2_df$drug),
  n_countries = n_distinct(part2_df$country),
  aic = AIC(part2_model),
  null_deviance = part2_model$null.deviance,
  residual_deviance = part2_model$deviance,
  dispersion = part2_sm$dispersion,
  stringsAsFactors = FALSE
)

part2_pred_compat <- data.frame(
  observed_mean = mean(part2_df$y_su_per_10k_8q, na.rm = TRUE),
  fitted_mean = mean(fitted_part2, na.rm = TRUE),
  observed_median = median(part2_df$y_su_per_10k_8q, na.rm = TRUE),
  fitted_median = median(fitted_part2, na.rm = TRUE),
  obs_pred_correlation = suppressWarnings(cor(part2_df$y_su_per_10k_8q, fitted_part2, use = "complete.obs")),
  mean_obs_to_pred_ratio = mean(part2_df$y_su_per_10k_8q, na.rm = TRUE) /
    pmax(mean(fitted_part2, na.rm = TRUE), .Machine$double.eps),
  stringsAsFactors = FALSE
)

write_csv(part2_coef_compat, OUT_PART2_COEF, na = "")
write_csv(part2_fit_compat, OUT_PART2_FIT, na = "")
write_csv(part2_pred_compat, OUT_PART2_PRED, na = "")

comparison_df <- overall_coef_df %>%
  filter(term == "no_benefit_indicator") %>%
  mutate(analysis = "excluding_us") %>%
  select(analysis, model, term, estimate, std_error, p_value, exp_estimate)

full_comparison_df <- full_coef %>%
  filter(term == "no_benefit_indicator") %>%
  mutate(analysis = "full_sample") %>%
  select(analysis, model, term, estimate, std_error, p_value, exp_estimate)
comparison_df <- bind_rows(full_comparison_df, comparison_df)

write_csv(comparison_df, OUT_COMPARISON, na = "")

cat("Saved US-excluded sample counts:", OUT_OVERALL_SAMPLE, "\n")
cat("Saved US-excluded model coefficients:", OUT_OVERALL_COEF, "\n")
cat("Saved US-excluded model fit stats:", OUT_OVERALL_FIT, "\n")
cat("Saved US-excluded part 2 gamma coefficients:", OUT_PART2_COEF, "\n")
cat("Saved US-excluded part 2 gamma fit stats:", OUT_PART2_FIT, "\n")
cat("Saved US-excluded part 2 gamma prediction summary:", OUT_PART2_PRED, "\n")
cat("Saved no-benefit full-vs-US-excluded comparison:", OUT_COMPARISON, "\n")
