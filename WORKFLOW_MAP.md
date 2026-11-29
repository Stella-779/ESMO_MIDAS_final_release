# Included workflow

The main runner prints 16 jobs, in original main order, each in a separate R process:

1. `01_data_pipeline`: extract the main-cohort MIDAS panels, build two-year outcomes,
   and covariates. `03_build_covariates.R` invokes `03a_build_disease_daly_covariates.R`;
   do not run that subscript twice. Requires complete external main cohort/metadata.
2. `02_descriptive`: medicine characteristics, country availability and country/tumour
   consumption/expenditure. Outputs under `data/final/description/`.
3. `03_regression`: SU distributions, two-part full/subgroup models, forest plots and
   the existing excluding-US comparison. Outputs under `data/final/regression/`.
4. `04_growth_quarterly`: main eight-quarter panels/boxplots, histogram/density plots,
   trajectories and clustered trend regression with its quarter-factor comparison.
5. `05_scenario_analysis/01_country_level_os_benefit.R`: reclassify consumption and
   expenditure by supplied current OS labels; outputs under the intentionally retained
   spelling `data/final/scenerio_analysis/`.

Shared dependencies: `country_scope.R`, `drug_metadata.R`, `utilisation_inputs.R` and
`figure_collection_style.R`. Figure-4-only export additionally sources
`05_scenario_analysis/figure4_publication_style.R` and requires the pinned generated OS
totals file. It is optional, not a job in the main runner.

The standalone OS metadata producer has only Python standard-library imports. It applies
externally reviewed evidence/adjudication inputs and does not build complete regulatory
metadata or cohorts. See `REQUIRED_INPUTS.md` for its exact boundary and side effects.

No uptake, one-/three-/four-year, withdrawal, crosscheck, broad publication replay or
document-generation workflow is available here. Main/all/default are the same plan;
additional/response-only and unknown scopes are rejected.
