REGULATORY_FIELDS <- c("breakthrough", "fasttrack", "priority_review", "orphan_designation", "accelerated_approval")
# Read the rebuilt, single-header metadata; do not infer classifications from prose.
read_drug_metadata <- function(path = Sys.getenv("DRUG_METADATA_PATH", "data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")) {
  x <- readr::read_csv(path, col_types = readr::cols(.default = "c"),
                      show_col_types = FALSE, progress = FALSE)
  required <- c("drug", "drug_std", "fda_initial_indication", "tumour_subtype",
                "stage_or_treatment_setting", "analysis_disease_category", "analysis_daly_cause",
                "analysis_tumour_group", "esmo_mcbs_score", "scb_category", "demonstrated_os_benefit")
  required <- c(required, REGULATORY_FIELDS)
  missing <- setdiff(required, names(x))
  if (length(missing)) stop("Rebuilt drug metadata missing columns: ", paste(missing, collapse = ", "))
  if (!nrow(x) || anyNA(x$drug_std) || any(x$drug_std == "") || anyDuplicated(x$drug_std))
    stop("Drug metadata requires nonempty, unique drug_std keys.")
  for (nm in c("analysis_disease_category", "analysis_daly_cause", "analysis_tumour_group", "esmo_mcbs_score", "scb_category")) {
    if (anyNA(x[[nm]]) || any(trimws(x[[nm]]) == "")) stop("Incomplete metadata field: ", nm)
  }
  if (!all(x$scb_category %in% c("with benefit", "without benefit"))) stop("Unknown retained SCB category.")
  if (!all(x$analysis_tumour_group %in% c("Solid tumor", "Hematologic tumor"))) stop("Unknown tumour group.")
  if (!all(x$demonstrated_os_benefit %in% c("0", "1"))) stop("OS benefit must preserve explicit 0/1 source choices.")
  for (nm in REGULATORY_FIELDS) {
    if (anyNA(x[[nm]]) || !all(x[[nm]] %in% c("0", "1")))
      stop("Regulatory classification must be explicit 0/1: ", nm)
  }
  x
}

