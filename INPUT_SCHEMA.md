# Input schemas

Use the exact study input versions at the paths in [REQUIRED_INPUTS.md](REQUIRED_INPUTS.md). CSV headers are case-sensitive. Preserve UTF-8 text, quoted text containing commas, original identifiers and missing values. The schemas below describe the separately supplied analysis inputs. Drug metadata may retain provenance fields alongside the runtime fields.

## Licensed MIDAS extracts

Both `MIDAS_CANCER_FINAL.csv` and `MIDAS-CANCER.csv` use a wide quarterly layout. Each row is a source product/pack record in a country, potentially separated by sector and other source dimensions.

| Field | Meaning / format |
|---|---|
| `Country` | MIDAS country/region name |
| `Molecule.List` | Source molecule or combination name, retained for molecule matching |
| `International.Product` | Source product name, required for explicit product mappings |
| `Q1.2015_Standard.Units` … `Q4.2024_Standard.Units` | Quarterly consumption in standard units; header pattern `Q[1–4].YYYY_Standard.Units` |
| `Q1.2015_USD.MNF` … `Q4.2024_USD.MNF` | Quarterly expenditure in manufacturer-price US dollars; header pattern `Q[1–4].YYYY_USD.MNF` |

Retain the source quarterly coverage through Q4 2024, signed values and blank cells. The workflow sums source records to drug–country quarters. Source dimensions such as sector and pack identifiers should also be preserved: the extraction removes exact duplicate rows before aggregation, so dropping distinguishing fields can alter the result. The broader extract supplies belantamab mafodotin records. Supply original manufacturer-dollar values; population standardisation and conversion to Q4-2024 dollars are performed by the code.

## Author-curated inputs

### `drug_final_info.csv`

One row per included medicine, with unique nonempty `drug_std`; the 53 identifiers must match `eligible_drugs.csv`.

| Fields | Content |
|---|---|
| `drug`, `drug_std` | Display name and harmonised drug identifier |
| `fda_initial_approval_date`, `ema_initial_approval_date` | Initial approval dates in `YYYY-MM-DD` format; match the corresponding cohort dates |
| `fda_initial_indication`, `tumour_subtype`, `stage_or_treatment_setting` | Indication and disease descriptions |
| `analysis_disease_category`, `analysis_daly_cause` | Retained disease category and matching DALY cause name |
| `analysis_tumour_group` | Exactly `Solid tumor` or `Hematologic tumor` |
| `confirmed_stage_or_disease_status`, `confirmed_treatment_line_or_setting` | Confirmed descriptions used for the grouped medicine-characteristics table |
| `esmo_mcbs_score`, `scb_category` | Retained grade (including applicable letter notation); SCB category exactly `with benefit` or `without benefit` |
| `demonstrated_os_benefit` | Explicit `0` or `1` |
| `breakthrough`, `fasttrack`, `priority_review`, `orphan_designation`, `accelerated_approval` | Each explicitly `0` or `1` |
| `score_evidence_type` | Optional provenance: `archived_ESMO_card` or `curated_manual_score`; not read by the main analysis scripts |
| `score_form`, `score_version`, `evaluated_endpoint` | Optional provenance (not read by the main analysis scripts): scoring form/version and evaluated outcome; recorded outcomes include `OS`, `PFS`, `ORR`, `ORR/DoR`, `iDFS, OS`, `MFS`, `MRR`, `Other` |
| `trial_nct`, `esmo_score_source`, `scorecard_id` | Optional provenance (not read by the main analysis scripts): trial identifier, score source and card identifier |

### `main_2y/eligible_drugs.csv`

Required fields: `drug_std`, `analysis_ready`, `FDA_first_indication_approval_date`, `EMA_first_indication_approval_date`. Use one unique row per included medicine, `TRUE` for every `analysis_ready` value, and full `YYYY-MM-DD` dates. These dates define the eight full quarters after approval. Other eligibility/provenance fields may remain in the file.

### Country definitions

| File | Fields / conventions |
|---|---|
| Both country-name lists | `country_name`; unique scope entries, with US/Europe and other-country lists disjoint after normalisation |
| `country_iso3_map.csv` | `country_std`, `iso3c`; country names mapped consistently to ISO3 codes |
| `country_income.csv` | `TableName`, `IncomeGroup`; classifications such as `High income`, `Upper middle income`, `Lower middle income` |

## Population and economic sources

| File | Fields / layout / units |
|---|---|
| `wb_pop_2014_2024.csv` | `iso3c`, annual columns `2014` … `2024`; population in persons |
| `unpopulation_dataportal_20260305122759.csv` | `IndicatorId`, `Iso3`, `Time`, `Value`; the code selects indicator `49`, `TWN`, and interprets `Value` as persons and `Time` as calendar year |
| `wb_gn_2014_2024.csv` | `iso3c`, annual columns `2014` … `2024`; the study GNI-per-capita series, retaining its original units and values |
| `Current_health_expenditure_%_of_GDP.csv` | Four metadata rows before the CSV header; header contains `Country Code`, annual columns `2014` … `2024`; values are percentages of GDP, not proportions |
| `us_monthly_inflation_rates_2015_2024.csv` | `year`, `month`, `monthly_inflation_rate_percent`; month is 1–12 and rates are percentages; preserve the monthly series through December 2024 |

Population and economic covariates are linked to the approval year. Missing GNI and health-expenditure values are filled from the nearest available year by the code, with the earlier year used to break a tie. Preserve source missing values rather than replacing them with zero.

## DALY extracts

All three DALY files require `measure_name`, `sex_name`, `age_name`, `location_name`, `year`, `cause_name`, `metric_name`, `val`. Rows must have `measure_name = DALYs (Disability-Adjusted Life Years)`, `sex_name = Both`, and `age_name = All ages`. The code selects `metric_name = Rate` and uses `val` as supplied; verify the denominator and units against the exact external source rather than inferring standardisation. Across the combined extracts, rate rows must be unique by country, year and cause after exact duplicate removal. Retain the causes matched by `analysis_daly_cause` and the approval-year coverage for the included countries.
