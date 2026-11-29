rm(list = ls())

if (dir.exists(".Rlibs")) .libPaths(c(normalizePath(".Rlibs"), .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(broom)
  library(sandwich)
  library(lmtest)
})

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
GROWTH_ROOT <- Sys.getenv("QUARTERLY_GROWTH_ROOT", file.path(FINAL_DATA_ROOT, "growth_rate"))
PATH_PANEL <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/distribution/data/drug_level_quarterly_panel_su_usd_per10k.csv")
OUT_DIR <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/trend_regression")
OUT_TABLE_DIR <- file.path(OUT_DIR, "tables")
OUT_DATA_DIR <- file.path(OUT_DIR, "data")

OUT_PANEL <- file.path(OUT_DATA_DIR, "trend_regression_analysis_panel.csv")
OUT_MAIN <- file.path(OUT_TABLE_DIR, "trend_regression_main_log1p.csv")
OUT_SENS <- file.path(OUT_TABLE_DIR, "trend_regression_sensitivity_quarter_factor.csv")
OUT_PRED <- file.path(OUT_TABLE_DIR, "trend_regression_predicted_values.csv")

if (!file.exists(PATH_PANEL)) {
  stop("Input panel not found: ", PATH_PANEL)
}

panel_df <- read_csv(PATH_PANEL, show_col_types = FALSE)
required <- c("drug", "post_q", "esmo_group", "su_per_10k_q_drug", "usd_per_10k_q_drug")
if (!all(required %in% names(panel_df))) stop("Quarterly panel is missing required columns.")
if (!nrow(panel_df) || anyNA(panel_df[required]) || any(panel_df$drug == "") ||
    anyDuplicated(panel_df[c("drug", "post_q")]) || any(!panel_df$post_q %in% 1:8) ||
    any(!panel_df$esmo_group %in% c("with benefit", "without benefit")))
  stop("Invalid drug-quarter keys, quarter numbers or SCB labels.")
coverage <- panel_df %>% group_by(drug) %>%
  summarise(n_quarters = n(), n_classes = n_distinct(esmo_group), .groups = "drop")
if (any(coverage$n_quarters != 8L) || any(coverage$n_classes != 1L))
  stop("Each drug must have eight quarters and one consistent SCB classification.")
if (any(!vapply(panel_df[c("su_per_10k_q_drug", "usd_per_10k_q_drug")],
                function(x) is.numeric(x) && all(is.finite(x)) && all(x > -1), logical(1))))
  stop("Outcomes must be finite and greater than -1 for log1p.")
panel_df <- panel_df %>% mutate(
  post_q = as.integer(post_q), post_q_c = post_q - 1L,
  esmo_group = factor(esmo_group, levels = c("without benefit", "with benefit")),
  drug = as.character(drug),
  log1p_su_per_10k_q_drug = log1p(su_per_10k_q_drug),
  log1p_usd_per_10k_q_drug = log1p(usd_per_10k_q_drug))

fit_clustered_lm <- function(data, formula, cluster_var) {
  fit <- lm(formula, data = data, na.action = na.fail)
  if (fit$rank != ncol(model.matrix(fit)) || df.residual(fit) <= 0 || n_distinct(data[[cluster_var]]) < 2)
    stop("Trend model has insufficient rank, residual degrees of freedom or clusters.")
  vc <- sandwich::vcovCL(fit, cluster = data[[cluster_var]], type = "HC1")
  if (any(!is.finite(vc)) || any(diag(vc) <= 0)) stop("Invalid clustered covariance matrix.")
  # Preserve the existing coeftest p-value convention explicitly.
  inference_df <- df.residual(fit)
  tidy_fit <- broom::tidy(lmtest::coeftest(fit, vcov. = vc, df = inference_df)) %>%
    mutate(
      conf.low = estimate - qt(0.975, inference_df) * std.error,
      conf.high = estimate + qt(0.975, inference_df) * std.error
    )
  list(fit = fit, vcov = vc, tidy = tidy_fit)
}

build_prediction_table <- function(fit_obj, vcov_mat, newdata, outcome_name) {
  mm <- model.matrix(delete.response(stats::terms(fit_obj)), newdata)
  beta_hat <- coef(fit_obj)
  pred_link <- as.numeric(mm %*% beta_hat)
  pred_se <- sqrt(diag(mm %*% vcov_mat %*% t(mm)))

  newdata %>%
    mutate(
      outcome = outcome_name,
      pred_log1p = pred_link,
      conf.low_log1p = pred_link - qt(0.975, df.residual(fit_obj)) * pred_se,
      conf.high_log1p = pred_link + qt(0.975, df.residual(fit_obj)) * pred_se,
      prediction_type = "Back-transformed fitted log1p value; not an arithmetic mean or individual prediction interval",
      pred_response = expm1(pred_link),
      conf.low_response = expm1(conf.low_log1p),
      conf.high_response = expm1(conf.high_log1p)
    )
}

make_result_table <- function(result_obj, outcome_name, model_name) {
  result_obj$tidy %>%
    mutate(
      outcome = outcome_name,
      model = model_name,
      .before = 1
    ) %>%
    select(outcome, model, term, estimate, std.error, statistic, p.value, conf.low, conf.high)
}

main_specs <- list(
  list(outcome = "su_per_10k_q_drug", log_outcome = "log1p_su_per_10k_q_drug"),
  list(outcome = "usd_per_10k_q_drug", log_outcome = "log1p_usd_per_10k_q_drug")
)

main_results <- list()
sens_results <- list()
pred_results <- list()
joint_results <- list()

for (spec in main_specs) {
  formula_main <- as.formula(paste0(spec$log_outcome, " ~ post_q_c * esmo_group"))
  formula_sens <- as.formula(paste0(spec$log_outcome, " ~ factor(post_q) * esmo_group"))

  fit_main <- fit_clustered_lm(panel_df, formula_main, cluster_var = "drug")
  fit_sens <- fit_clustered_lm(panel_df, formula_sens, cluster_var = "drug")
  # Joint Wald F test of all quarter-by-SCB interactions, using the same
  # clustered covariance and residual-df convention as the coefficient tests.
  interaction_terms <- grep(":", names(coef(fit_sens$fit)), value = TRUE)
  beta <- coef(fit_sens$fit)[interaction_terms]
  covariance <- fit_sens$vcov[interaction_terms, interaction_terms, drop = FALSE]
  if (!length(beta) || qr(covariance)$rank < length(beta))
    stop("Joint interaction covariance is singular; test requires review.")
  wald_f <- as.numeric(crossprod(beta, solve(covariance, beta))) / length(beta)
  joint_results[[spec$outcome]] <- data.frame(
    outcome = spec$outcome, test = "All quarter-by-SCB interactions equal zero",
    statistic = wald_f, df1 = length(beta), df2 = df.residual(fit_sens$fit),
    p_value = pf(wald_f, length(beta), df.residual(fit_sens$fit), lower.tail = FALSE))


  main_results[[spec$outcome]] <- make_result_table(fit_main, spec$outcome, "main_continuous_quarter")
  sens_results[[spec$outcome]] <- make_result_table(fit_sens, spec$outcome, "sensitivity_quarter_factor")

  pred_grid <- expand.grid(
    post_q = 1:8,
    esmo_group = levels(panel_df$esmo_group),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      post_q_c = post_q - 1L,
      esmo_group = factor(esmo_group, levels = levels(panel_df$esmo_group))
    )

  pred_results[[spec$outcome]] <- build_prediction_table(
    fit_obj = fit_main$fit,
    vcov_mat = fit_main$vcov,
    newdata = pred_grid,
    outcome_name = spec$outcome
  )
}

main_table <- bind_rows(main_results) %>% arrange(outcome, match(term, c("(Intercept)", "post_q_c", "esmo_groupwith benefit", "post_q_c:esmo_groupwith benefit"), nomatch = 99))
sens_table <- bind_rows(sens_results) %>% arrange(outcome, term)
pred_table <- bind_rows(pred_results) %>% arrange(outcome, esmo_group, post_q)

for (dir_path in c(OUT_TABLE_DIR, OUT_DATA_DIR)) dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
write_csv(panel_df, OUT_PANEL)
write_csv(bind_rows(joint_results), file.path(OUT_TABLE_DIR, "trend_regression_joint_interaction_test.csv"))
write_csv(main_table, OUT_MAIN)
write_csv(sens_table, OUT_SENS)
write_csv(pred_table, OUT_PRED)

cat("Saved trend regression outputs to:", OUT_DIR, "\n")
cat("- Analysis panel:", OUT_PANEL, "\n")
cat("- Main model results:", OUT_MAIN, "\n")
cat("- Sensitivity model results:", OUT_SENS, "\n")
cat("- Predicted values:", OUT_PRED, "\n")
