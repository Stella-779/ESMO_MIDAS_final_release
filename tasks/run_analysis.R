# Main two-year workflow only. Default prints the plan without changing outputs.
args <- commandArgs(trailingOnly=TRUE)
if(any(!args %in% c("main","all","--execute")))
  stop("Usage: Rscript tasks/run_analysis.R [main|all] [--execute]")
scope <- setdiff(args,"--execute")
if(length(scope)>1L) stop("Select one scope; all is an alias for main.")
if(!file.exists("tasks/helpers/drug_metadata.R")) stop("Run from the package root.")
jobs <- lapply(c(
  "tasks/01_data_pipeline/01_build_midas_targets.R",
  "tasks/01_data_pipeline/02_build_outcomes.R",
  "tasks/01_data_pipeline/03_build_covariates.R",
  "tasks/02_descriptive/01_table1_medicine_characteristics.R",
  "tasks/02_descriptive/02_table2_country_availability.R",
  "tasks/02_descriptive/03_figure1_country_su_usd_by_scb.R",
  "tasks/02_descriptive/04_figure2_tumor_su_usd_by_scb.R",
  "tasks/03_regression/01_describe_su_metric_distributions.R",
  "tasks/03_regression/02_fit_su_two_part_model.R",
  "tasks/03_regression/03_plot_su_two_part_forest.R",
  "tasks/03_regression/04_fit_su_two_part_model_excluding_us.R",
  "tasks/04_growth_quarterly/01_build_panel_boxplots_aqgf.R",
  "tasks/04_growth_quarterly/02_plot_hist_density.R",
  "tasks/04_growth_quarterly/03_plot_quarterly_trajectories.R",
  "tasks/04_growth_quarterly/04_fit_trend_regression.R",
  "tasks/05_scenario_analysis/01_country_level_os_benefit.R"
), function(path) c(path))
for(job in jobs) if(!file.exists(job[1])) stop("Missing script: ",job[1])
for(job in jobs) {
 cat("Rscript ",paste(job,collapse=" "),"\n",sep="")
 if("--execute" %in% args) {
  status <- system2(file.path(R.home("bin"),"Rscript"),vapply(job,shQuote,character(1)))
  if(status!=0L) stop("Workflow stopped at ",job[1]," (status ",status,")")
 }
}
if(!"--execute" %in% args) cat("Plan only. Add --execute to regenerate outputs.\n")
