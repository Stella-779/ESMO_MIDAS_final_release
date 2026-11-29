# Required analysis inputs

The analysis uses the final 53-drug cohort and its clinical-benefit information. All paths below are relative to the package root. Use the study input versions and preserve their schemas and classifications. [INPUT_SCHEMA.md](INPUT_SCHEMA.md) specifies the required fields, units and file layouts.

The code is supplied separately from the study data. For execution, supply the runtime inputs below at the documented paths. Drug characteristics are described in the supplementary materials; the scripts require the corresponding machine-readable tables.

## Drug, utilisation and country-level inputs

| Relative path | Role / access consideration |
|---|---|
| `data/raw/MIDAS_cancer_raw/MIDAS_CANCER_FINAL.csv` | Primary licensed MIDAS extraction; obtain through an authorised IQVIA arrangement |
| `data/raw/MIDAS_cancer_raw/MIDAS-CANCER.csv` | Additional licensed MIDAS records used for product/cohort extraction, needed by the active main extraction logic |
| `data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv` | Main-cohort indication, clinical benefit, OS classification, disease categories and regulatory characteristics |
| `data/raw/country_name/eu_us_country_name_list.csv` | US/European country scope |
| `data/raw/country_name/other_country_name_list.csv` | Other-country/region scope |
| `data/raw/population_2024/country_income.csv` | Income-group classification |
| `data/raw/country_metrics/country_iso3_map.csv` | Country/ISO mapping |
| `data/raw/country_metrics/wb_pop_2014_2024.csv` | World Bank population series |
| `data/raw/country_metrics/unpopulation_dataportal_20260305122759.csv` | UN Taiwan population series |
| `data/raw/country_metrics/wb_gn_2014_2024.csv` | World Bank GNI series |
| `data/raw/health_expenditure/Current_health_expenditure_%_of_GDP.csv` | Health-expenditure covariate; retain its existing metadata/header rows |
| `data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv` | US inflation series for expenditure conversion |
| `data/raw/cancer_daly_20260217/cancer_daly.csv` | Main disease DALY series; confirm provider licence/access |
| `data/raw/cancer_daly_20260217/cancer_daly_supplementary.csv` | Supplementary DALY series |
| `data/raw/cancer_daly_20260217/cancer_daly_supplementary_2.csv` | Additional supplementary DALY series |

## Final cohort and approval dates

`data/raw/drug_flow/06_analysis_cohorts/main_2y/eligible_drugs.csv` supplies the final cohort, FDA/EMA initial approval dates and analysis-readiness fields. Its drug identifiers must match the 53 drugs in `drug_final_info.csv`. The US observation window uses FDA approval dates; European windows use EMA approval dates.

## Intermediate datasets

The ordered pipeline generates MIDAS panels, two-year outcomes and covariates under `data/final/`. Subsequent analysis steps read these generated files.

## Access

IQVIA MIDAS requires authorised access. Other source extracts and curated inputs are subject to their respective access and redistribution terms. Contact the corresponding author regarding the exact study input files.

## Optional current OS metadata producer: code without evidence payload

`data/raw/drug_flow/scripts/05_build_drug_metadata.py` requires the following external
files under `data/raw/drug_flow/`; none is included:

- `03_initial_indications/records/CONFIRMED_53_COHORT.csv`
- `03_initial_indications/records/CONFIRMED_53_SCORE_COMPARISON.csv`
- `03_initial_indications/records/CONFIRMED_53_INITIAL_INDICATIONS.csv`
- `03_initial_indications/records/FDA_INITIAL_LABEL_EXCERPTS.json`
- `05_clinical_benefit/mapping/fda_indication_annotations.csv`
- `05_clinical_benefit/mapping/mapping_review_annotations.json`
- `05_clinical_benefit/inputs/historical_metadata_54.csv`
- `05_clinical_benefit/inputs/archived_os_benefit_54.csv`
- `05_clinical_benefit/manual_scoring/supplementary_pivotal_trial_table_manual_scoring_curated_input.csv`
- `05_clinical_benefit/scorecards/esmo_mcbs_solid_scorecards.json`
- `05_clinical_benefit/scorecards/esmo_mcbs_haematological_scorecards.json`
- `02_regulatory_history/fda/evidence/dailymed_initial_labels/INDICATION_EXTRACTS.json`
- `05_clinical_benefit/mapping/manual_os_extractions.json`
- `05_clinical_benefit/mapping/OS_BENEFIT_REVIEW.csv`
- `05_clinical_benefit/mapping/os_category_adjudications.csv`

It also fingerprints the `xml_file` and `zip_file` paths referenced by the DailyMed
extracts; those external original files are required, not just the JSON.
`--export-clean PATH` additionally reads
`02_regulatory_history/decisions/confirmed_stage_treatment_setting.csv`.

The approved current nominal rule requires a favourable significant OS HR **AND** a
positive median OS gain. Six exact author-adjudicated records overlay the retained
archive labels. Operational binary labels are 17 demonstrated Yes / 36 No demonstrated
benefit; four quantitative records remain unresolved within the No group. This does
not establish evidence of no benefit. The producer validates and applies supplied
adjudications; it does not independently infer the current rule from raw HR prose.
Its `classify_os`/`os_strict_rule_audit_only` criteria are historical audit fields, not
the current nominal adjudication. Historical source filenames containing 54 do not
change the current 53-drug main cohort.

Run the producer only in an isolated authorised input copy. It writes
`mapping/clinical_evidence_extraction.csv`, creates `mapping/SOURCE_FINGERPRINTS.csv`
if absent (otherwise warns if retained fingerprints differ), and optionally overwrites
the explicit clean-export path. `mapping/` must already exist. Do not point a clean
export directly at the final runtime metadata: it does not add all required regulatory
0/1 columns. The separate regulatory integration and entire source/cohort regeneration
workflow are not included. Supply complete final `drug_final_info.csv` and the reviewed
main cohort externally before running the main analysis. Generated metadata, evidence
ledgers and fingerprints remain restricted local computation artifacts, not release members.
