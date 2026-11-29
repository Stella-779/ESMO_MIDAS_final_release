# Required analysis inputs

The analysis uses the final 53-drug cohort and its clinical-benefit information. All paths below are relative to the package root. Use the study input versions and preserve their schemas and classifications. [INPUT_SCHEMA.md](INPUT_SCHEMA.md) specifies the required fields, units and file layouts.

Supply the external files below at these root-relative paths, including complete curated metadata and the reviewed cohort.

## Drug, utilisation and country-level inputs

| Relative path                                                           | Role / access consideration                                                                                      |
| ----------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------- |
| `data/raw/MIDAS_cancer_raw/MIDAS_CANCER_FINAL.csv`                    | Primary licensed MIDAS extraction; obtain through an authorised IQVIA arrangement                                |
| `data/raw/MIDAS_cancer_raw/MIDAS-CANCER.csv`                          | Additional licensed MIDAS records used for product/cohort extraction, needed by the active main extraction logic |
| `data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv`          | Main-cohort indication, clinical benefit, OS classification, disease categories and regulatory characteristics   |
| `data/raw/country_name/eu_us_country_name_list.csv`                   | US/European country scope                                                                                        |
| `data/raw/country_name/other_country_name_list.csv`                   | Other-country/region scope                                                                                       |
| `data/raw/population_2024/country_income.csv`                         | Income-group classification                                                                                      |
| `data/raw/country_metrics/country_iso3_map.csv`                       | Country/ISO mapping                                                                                              |
| `data/raw/country_metrics/wb_pop_2014_2024.csv`                       | World Bank population series                                                                                     |
| `data/raw/country_metrics/unpopulation_dataportal_20260305122759.csv` | UN Taiwan population series                                                                                      |
| `data/raw/country_metrics/wb_gn_2014_2024.csv`                        | World Bank GNI series                                                                                            |
| `data/raw/health_expenditure/Current_health_expenditure_%_of_GDP.csv` | Health-expenditure covariate; retain its existing metadata/header rows                                           |
| `data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv`         | US inflation series for expenditure conversion                                                                   |
| `data/raw/cancer_daly_20260217/cancer_daly.csv`                       | Main disease DALY series; confirm provider licence/access                                                        |
| `data/raw/cancer_daly_20260217/cancer_daly_supplementary.csv`         | Supplementary DALY series                                                                                        |
| `data/raw/cancer_daly_20260217/cancer_daly_supplementary_2.csv`       | Additional supplementary DALY series                                                                             |

## Final cohort and approval dates

`data/raw/drug_flow/06_analysis_cohorts/main_2y/eligible_drugs.csv` supplies the final cohort, FDA/EMA initial approval dates and analysis-readiness fields. Its drug identifiers must match the 53 drugs in `drug_final_info.csv`. The US observation window uses FDA approval dates; European windows use EMA approval dates.

## Intermediate datasets

The ordered pipeline generates MIDAS panels, two-year outcomes and covariates under `data/final/`. Subsequent analysis steps read these generated files.

## Access

IQVIA MIDAS requires authorised access. Other source extracts and curated inputs are subject to their respective access and redistribution terms. Contact the corresponding author regarding the exact study input files.
