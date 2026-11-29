# Required input schemas

Use the exact study input versions at the paths in [REQUIRED_INPUTS.md](REQUIRED_INPUTS.md).
Headers are case-sensitive; retain UTF-8, identifiers, signed values and missingness.
All inputs are external, not the figure-summary CSVs in this repository.

## Licensed MIDAS extracts

Both extracts use product/pack-level rows with `Country`, `Molecule.List`,
`International.Product` and wide quarterly fields `Q1.2015_Standard.Units` through
`Q4.2024_Standard.Units` and `Q1.2015_USD.MNF` through `Q4.2024_USD.MNF`.
Supply manufacturer-price USD before inflation adjustment. Preserve sector/pack/source
dimensions: exact duplicate removal precedes aggregation, so dropping distinguishing
fields can change results. Retain blank cells and negative source values unchanged.

## Curated metadata: `drug_final_info.csv`

One row per medicine; 53 unique nonempty `drug_std` keys matching the main cohort.

| Fields | Contract |
|---|---|
| `drug`, `drug_std` | Display and harmonised medicine names |
| `fda_initial_approval_date`, `ema_initial_approval_date` | `YYYY-MM-DD`; match cohort agency dates |
| `fda_initial_indication`, `tumour_subtype`, `stage_or_treatment_setting` | Retained indication/disease descriptions |
| `analysis_disease_category`, `analysis_daly_cause` | Retained disease category and matching DALY cause |
| `analysis_tumour_group` | `Solid tumor` or `Hematologic tumor` |
| `confirmed_stage_or_disease_status`, `confirmed_treatment_line_or_setting` | Confirmed descriptions used by characteristics tables |
| `esmo_mcbs_score` | Retained grade, including applicable letter notation |
| `scb_category` | `with benefit` or `without benefit` |
| `demonstrated_os_benefit` | Explicit `0`/`1`; No demonstrated benefit does not establish evidence of no benefit |
| `breakthrough`, `fasttrack`, `priority_review`, `orphan_designation`, `accelerated_approval` | Explicit `0`/`1` for each |

Supply complete reviewed metadata; the analysis does not infer these classifications
from prose or reconstruct the evidence/adjudications. Additional provenance columns may remain.

## Main cohort: `main_2y/eligible_drugs.csv`

One unique `drug_std` per included medicine. Required fields: `drug_std`,
`analysis_ready` (all `TRUE`), `FDA_first_indication_approval_date`,
`EMA_first_indication_approval_date` (both full `YYYY-MM-DD`). Approval dates define
the eight full quarters after the approval quarter; metadata/cohort identities must match.

## Country, population and economic files

| File | Required fields/layout |
|---|---|
| Both country lists | `country_name`; unique scope entries, disjoint after normalisation |
| `country_iso3_map.csv` | `country_std`, `iso3c` |
| `country_income.csv` | `TableName`, `IncomeGroup` (`High income`, `Upper middle income`, `Lower middle income`) |
| `wb_pop_2014_2024.csv` | `iso3c`, annual `2014`…`2024`; persons |
| UN Taiwan population file | `IndicatorId`, `Iso3`, `Time`, `Value`; indicator `49`, `TWN`, calendar year and persons |
| `wb_gn_2014_2024.csv` | `iso3c`, annual `2014`…`2024`; retain study GNI-per-capita units |
| `Current_health_expenditure_%_of_GDP.csv` | Four metadata rows, then header with `Country Code`, annual `2014`…`2024`; percentages of GDP |
| Monthly inflation file | `year`, `month` (1–12), `monthly_inflation_rate_percent`; contiguous months through December 2024 |

Population/covariates use the approval year. Missing economic covariates use the nearest
available year, earlier on ties; preserve missing source values rather than imputing zero.

## DALY extracts

All three files require `measure_name`, `sex_name`, `age_name`, `location_name`,
`year`, `cause_name`, `metric_name`, `val`. Required selections: measure
`DALYs (Disability-Adjusted Life Years)`, sex `Both`, age `All ages`, metric `Rate`.
Retain matched causes/approval-year coverage. Combined rates must be unique by
country/year/cause after exact duplicate removal. `val` is used as supplied; verify
denominator/units against the external source, not inferred age-standardisation.
