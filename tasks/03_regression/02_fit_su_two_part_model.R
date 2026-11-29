rm(list = ls())

local_lib <- normalizePath(".Rlibs", winslash = "/", mustWork = FALSE)
if (dir.exists(local_lib)) {
  .libPaths(c(local_lib, .libPaths()))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
})

source("tasks/helpers/drug_metadata.R")
FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
OUTCOME_DIR <- Sys.getenv("COHORT_OUTCOME_DIR", file.path(FINAL_DATA_ROOT, "outcome_construction"))
PATH_SU <- file.path(OUTCOME_DIR, "drug_country_su_per_10k_8q.csv")
PATH_DALY <- file.path(FINAL_DATA_ROOT, "covariate_construction/drug_country_year_log_daly.csv")
PATH_GNI <- file.path(FINAL_DATA_ROOT, "covariate_construction/drug_country_log_gni.csv")
PATH_CHE <- file.path(FINAL_DATA_ROOT, "covariate_construction/drug_country_current_health_expenditure_gdp.csv")
PATH_EU_US_REF <- "data/raw/country_name/eu_us_country_name_list.csv"
OUT_ROOT <- Sys.getenv("TWO_PART_OUT_ROOT", file.path(FINAL_DATA_ROOT, "regression/two_part/results/results_su"))
OUT_DIR <- file.path(OUT_ROOT, "main_full_sample")
OUT_DATASET <- file.path(OUT_DIR, "analysis_dataset_two_part.csv")
OUT_OVERALL_SAMPLE <- file.path(OUT_DIR, "two_part_overall_sample_counts.csv")
OUT_OVERALL_COEF <- file.path(OUT_DIR, "two_part_overall_model_coefficients.csv")
OUT_OVERALL_FIT <- file.path(OUT_DIR, "two_part_overall_model_fit_stats.csv")
OUT_STRAT_SAMPLE <- file.path(OUT_DIR, "two_part_stratified_sample_counts.csv")
OUT_STRAT_COEF <- file.path(OUT_DIR, "two_part_stratified_model_coefficients.csv")
OUT_STRAT_FIT <- file.path(OUT_DIR, "two_part_stratified_model_fit_stats.csv")
OUT_PART2_COEF <- file.path(OUT_DIR, "part2_gamma_glm_coefficients.csv")
OUT_PART2_FIT <- file.path(OUT_DIR, "part2_gamma_glm_fit_stats.csv")
OUT_PART2_PRED <- file.path(OUT_DIR, "part2_gamma_glm_predictions_summary.csv")
COHORT_ROOT <- Sys.getenv("ESMO_MIDAS_ANALYSIS_COHORT_DIR", "data/raw/drug_flow/06_analysis_cohorts")
PATH_COHORT <- file.path(COHORT_ROOT, "main_2y/eligible_drugs.csv")

FORMULA_OVERALL_PART1 <- y_positive ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp
FORMULA_OVERALL_PART2 <- y_su_per_10k_8q ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp
FORMULA_SUBGROUP_PART1 <- y_positive ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp
FORMULA_SUBGROUP_PART2 <- y_su_per_10k_8q ~ no_benefit_indicator + log_daly + log_gni + current_health_expenditure_gdp

REQUIRED_MODEL_VARS <- c(
  "y_su_per_10k_8q",
  "y_positive",
  "no_benefit_indicator",
  "log_daly",
  "log_gni",
  "current_health_expenditure_gdp",
  "orphan_group",
  "tumor_group"
)

normalize_country <- function(x) {
  x_key <- x %>%
    str_to_upper() %>%
    str_replace_all("[\r\n\t]+", " ") %>%
    str_squish()

  case_when(
    x_key %in% c("US", "USA", "UNITED STATES") ~ "UNITED STATES OF AMERICA",
    x_key %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN", "BRITAIN") ~ "UNITED KINGDOM",
    x_key %in% c("KOREA", "SOUTH KOREA", "KOREA, REP.") ~ "REPUBLIC OF KOREA",
    x_key %in% c("UAE") ~ "UNITED ARAB EMIRATES",
    x_key %in% c("CZECH REPUBLIC") ~ "CZECHIA",
    x_key %in% c("RUSSIA") ~ "RUSSIAN FEDERATION",
    x_key %in% c("TURKEY") ~ "TURKIYE",
    x_key %in% c("VIETNAM") ~ "VIET NAM",
    x_key %in% c("BOSNIA") ~ "BOSNIA AND HERZEGOVINA",
    x_key %in% c("TAIWAN PROVINCE OF CHINA") ~ "TAIWAN",
    TRUE ~ x_key
  )
}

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

fit_one_subgroup <- function(df, split_type, subgroup_id, formula_part1, formula_part2) {
  part1_df <- df
  part2_df <- df %>% filter(y_su_per_10k_8q > 0)

  sample_row <- data.frame(
    split_type = split_type,
    subgroup = subgroup_id,
    n_rows_part1 = nrow(part1_df),
    n_positive_part2 = nrow(part2_df),
    n_drugs = n_distinct(df$drug),
    n_countries = n_distinct(df$country),
    stringsAsFactors = FALSE
  )

  coef_rows <- list()
  fit_rows <- list()

  if (nrow(part1_df) > 0 && n_distinct(part1_df$y_positive) == 2) {
    part1_model <- glm(
      formula_part1,
      data = part1_df,
      family = binomial(link = "logit")
    )

    coef_rows[[length(coef_rows) + 1]] <- extract_coef_df(part1_model, split_type, subgroup_id, "part1_logistic_PY_gt_0")
    fit_rows[[length(fit_rows) + 1]] <- extract_fit_row(part1_model, split_type, subgroup_id, "part1_logistic_PY_gt_0", nrow(part1_df))
  } else {
    message("Skipping part 1 for ", split_type, " / ", subgroup_id, ": insufficient rows or only one outcome class.")
  }

  if (nrow(part2_df) >= 5) {
    part2_model <- glm(
      formula_part2,
      data = part2_df,
      family = Gamma(link = "log"),
      control = glm.control(maxit = 100)
    )

    coef_rows[[length(coef_rows) + 1]] <- extract_coef_df(part2_model, split_type, subgroup_id, "part2_gamma_EY_given_Y_gt_0")
    fit_rows[[length(fit_rows) + 1]] <- extract_fit_row(part2_model, split_type, subgroup_id, "part2_gamma_EY_given_Y_gt_0", nrow(part2_df))
  } else {
    message("Skipping part 2 for ", split_type, " / ", subgroup_id, ": too few positive rows (<5).")
  }

  list(
    sample = sample_row,
    coef = bind_rows(coef_rows),
    fit = bind_rows(fit_rows)
  )
}

fit_split <- function(df, split_type, subgroup_col, subgroup_levels, formula_part1, formula_part2) {
  out <- list()
  for (lv in subgroup_levels) {
    sub_df <- df %>% filter(.data[[subgroup_col]] == lv)
    out[[lv]] <- fit_one_subgroup(sub_df, split_type, lv, formula_part1, formula_part2)
  }

  list(
    sample = bind_rows(lapply(out, `[[`, "sample")),
    coef = bind_rows(lapply(out, `[[`, "coef")),
    fit = bind_rows(lapply(out, `[[`, "fit"))
  )
}

for (path_i in c(PATH_SU, PATH_DALY, PATH_GNI, PATH_CHE, PATH_EU_US_REF, PATH_COHORT)) {
  if (!file.exists(path_i)) stop("Required input not found: ", path_i)
}


analysis_countries <- read_csv(PATH_EU_US_REF, show_col_types = FALSE) %>%
  transmute(country = normalize_country(country_name)) %>%
  filter(!is.na(country), country != "") %>%
  distinct() %>%
  pull(country)

su_df <- read_csv(PATH_SU, show_col_types = FALSE) %>%
  transmute(
    drug = drug,
    country = normalize_country(country),
    first_approval_year = as.integer(first_approval_year),
    drug_key = drug,
    y_su_per_10k_8q = as.numeric(y_su_per_10k_8q)
  ) %>%
  filter(country %in% analysis_countries)

metadata <- read_drug_metadata() %>%
  transmute(drug_key = drug_std, ESMO_benefit = scb_category,
            no_benefit_indicator = as.integer(scb_category == "without benefit"),
            orphan_group = if_else(orphan_designation == "1", "orphan", "non_orphan"),
            disease_category = analysis_disease_category,
            tumor_group = if_else(analysis_tumour_group == "Solid tumor", "solid", "hematologic"))

daly_df <- read_csv(PATH_DALY, show_col_types = FALSE) %>%
  transmute(
    drug_key = molecule_std,
    country = normalize_country(country),
    first_approval_year = as.integer(first_approval_year),
    log_daly = as.numeric(log_daly)
  )

gni_df <- read_csv(PATH_GNI, show_col_types = FALSE) %>%
  transmute(
    drug_key = molecule_std,
    country = normalize_country(country),
    first_approval_year = as.integer(first_approval_year),
    log_gni = as.numeric(log_gni)
  )

che_df <- read_csv(PATH_CHE, show_col_types = FALSE) %>%
  transmute(
    drug_key = molecule_std,
    country = normalize_country(country),
    first_approval_year = as.integer(first_approval_year),
    current_health_expenditure_gdp = as.numeric(current_health_expenditure_gdp)
  )

pair_keys <- c("drug_key", "country", "first_approval_year")
validate_keys(su_df, c("drug_key", "country"), "consumption")
validate_keys(su_df, pair_keys, "consumption timing")
validate_keys(daly_df, pair_keys, "DALYs")
validate_keys(gni_df, pair_keys, "GNI")
validate_keys(che_df, pair_keys, "health expenditure")

analysis_df <- su_df %>%
  left_join(metadata, by = "drug_key") %>%
  left_join(daly_df, by = c("drug_key", "country", "first_approval_year")) %>%
  left_join(gni_df, by = c("drug_key", "country", "first_approval_year")) %>%
  left_join(che_df, by = c("drug_key", "country", "first_approval_year")) %>%
  mutate(
    y_positive = if_else(y_su_per_10k_8q > 0, 1L, 0L)
  )
if (anyNA(analysis_df[REQUIRED_MODEL_VARS]) ||
    any(!vapply(analysis_df[c("y_su_per_10k_8q", "log_daly", "log_gni", "current_health_expenditure_gdp")],
                function(x) all(is.finite(x)), logical(1))))
  stop("Missing/non-finite model variables; inspect covariate joins before fitting.")

cohort <- read_csv(PATH_COHORT, show_col_types = FALSE)
if (!nrow(cohort) || anyNA(cohort$analysis_ready) || !all(cohort$analysis_ready))
  stop("Cohort is not analysis-ready")
expected_drugs <- cohort$drug_std
if (anyNA(expected_drugs) || anyDuplicated(expected_drugs) ||
    !setequal(metadata$drug_key, expected_drugs) || !setequal(su_df$drug_key, expected_drugs))
  stop("Outcome drug identities do not match the current eligible cohort; rebuild inputs")
pair_keys <- c("drug_key", "country", "first_approval_year")
if (anyDuplicated(su_df[, pair_keys]) || anyDuplicated(analysis_df[, pair_keys]) ||
    nrow(analysis_df) != nrow(su_df) ||
    !setequal(analysis_df$drug_key, expected_drugs) ||
    sum(analysis_df$y_positive) != sum(su_df$y_su_per_10k_8q > 0)) {
  stop("Model joins or missing covariates changed the current outcome sample; inspect inputs")
}

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(analysis_df, OUT_DATASET, na = "")

cat("Overall formula, part 1:\n")
print(FORMULA_OVERALL_PART1)
cat("Overall formula, part 2:\n")
print(FORMULA_OVERALL_PART2)
cat("\nSubgroup formula, part 1:\n")
print(FORMULA_SUBGROUP_PART1)
cat("Subgroup formula, part 2:\n")
print(FORMULA_SUBGROUP_PART2)
cat("\nSaved analysis dataset:", OUT_DATASET, "\n\n")

res_tumor <- fit_split(
  df = analysis_df %>% filter(tumor_group %in% c("hematologic", "solid")),
  split_type = "tumor_group",
  subgroup_col = "tumor_group",
  subgroup_levels = c("hematologic", "solid"),
  formula_part1 = FORMULA_SUBGROUP_PART1,
  formula_part2 = FORMULA_SUBGROUP_PART2
)

res_orphan <- fit_split(
  df = analysis_df %>% filter(orphan_group %in% c("orphan", "non_orphan")),
  split_type = "orphan_group",
  subgroup_col = "orphan_group",
  subgroup_levels = c("orphan", "non_orphan"),
  formula_part1 = FORMULA_SUBGROUP_PART1,
  formula_part2 = FORMULA_SUBGROUP_PART2
)

strat_sample_df <- bind_rows(res_tumor$sample, res_orphan$sample)
strat_coef_df <- bind_rows(res_tumor$coef, res_orphan$coef)
strat_fit_df <- bind_rows(res_tumor$fit, res_orphan$fit)

write_csv(strat_sample_df, OUT_STRAT_SAMPLE, na = "")
write_csv(strat_coef_df, OUT_STRAT_COEF, na = "")
write_csv(strat_fit_df, OUT_STRAT_FIT, na = "")

overall_part1_df <- analysis_df
overall_part2_df <- analysis_df %>% filter(y_su_per_10k_8q > 0)

overall_sample_df <- data.frame(
  split_type = "overall",
  subgroup = "overall",
  n_rows_part1 = nrow(overall_part1_df),
  n_positive_part2 = nrow(overall_part2_df),
  n_drugs = n_distinct(overall_part1_df$drug),
  n_countries = n_distinct(overall_part1_df$country),
  stringsAsFactors = FALSE
)

if (nrow(overall_part1_df) == 0 || n_distinct(overall_part1_df$y_positive) < 2) {
  stop("Cannot fit overall part 1 logistic model: insufficient rows or single outcome class.")
}

if (nrow(overall_part2_df) < 5) {
  stop("Cannot fit overall part 2 Gamma model: too few positive rows (<5).")
}

overall_part1_model <- glm(
  FORMULA_OVERALL_PART1,
  data = overall_part1_df,
  family = binomial(link = "logit")
)

overall_part2_model <- glm(
  FORMULA_OVERALL_PART2,
  data = overall_part2_df,
  family = Gamma(link = "log"),
  control = glm.control(maxit = 100)
)

overall_coef_df <- bind_rows(
  extract_coef_df(overall_part1_model, "overall", "overall", "part1_logistic_PY_gt_0"),
  extract_coef_df(overall_part2_model, "overall", "overall", "part2_gamma_EY_given_Y_gt_0")
)

overall_fit_df <- bind_rows(
  extract_fit_row(overall_part1_model, "overall", "overall", "part1_logistic_PY_gt_0", nrow(overall_part1_df)),
  extract_fit_row(overall_part2_model, "overall", "overall", "part2_gamma_EY_given_Y_gt_0", nrow(overall_part2_df))
)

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

part2_sm <- summary(overall_part2_model)
fitted_part2 <- fitted(overall_part2_model)

part2_fit_compat <- data.frame(
  n_positive = nrow(overall_part2_df),
  n_drugs = n_distinct(overall_part2_df$drug),
  n_countries = n_distinct(overall_part2_df$country),
  aic = AIC(overall_part2_model),
  null_deviance = overall_part2_model$null.deviance,
  residual_deviance = overall_part2_model$deviance,
  dispersion = part2_sm$dispersion,
  stringsAsFactors = FALSE
)

part2_pred_compat <- data.frame(
  observed_mean = mean(overall_part2_df$y_su_per_10k_8q, na.rm = TRUE),
  fitted_mean = mean(fitted_part2, na.rm = TRUE),
  observed_median = median(overall_part2_df$y_su_per_10k_8q, na.rm = TRUE),
  fitted_median = median(fitted_part2, na.rm = TRUE),
  obs_pred_correlation = suppressWarnings(cor(overall_part2_df$y_su_per_10k_8q, fitted_part2, use = "complete.obs")),
  mean_obs_to_pred_ratio = mean(overall_part2_df$y_su_per_10k_8q, na.rm = TRUE) /
    pmax(mean(fitted_part2, na.rm = TRUE), .Machine$double.eps),
  stringsAsFactors = FALSE
)

write_csv(part2_coef_compat, OUT_PART2_COEF, na = "")
write_csv(part2_fit_compat, OUT_PART2_FIT, na = "")
write_csv(part2_pred_compat, OUT_PART2_PRED, na = "")

cat("Saved overall sample counts:", OUT_OVERALL_SAMPLE, "\n")
cat("Saved overall model coefficients:", OUT_OVERALL_COEF, "\n")
cat("Saved overall model fit stats:", OUT_OVERALL_FIT, "\n")
cat("Saved stratified sample counts:", OUT_STRAT_SAMPLE, "\n")
cat("Saved stratified model coefficients:", OUT_STRAT_COEF, "\n")
cat("Saved stratified model fit stats:", OUT_STRAT_FIT, "\n")
cat("Saved part 2 gamma coefficients:", OUT_PART2_COEF, "\n")
cat("Saved part 2 gamma fit stats:", OUT_PART2_FIT, "\n")
cat("Saved part 2 gamma prediction summary:", OUT_PART2_PRED, "\n")
