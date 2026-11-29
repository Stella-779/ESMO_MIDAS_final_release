# ESMO–MIDAS: analysis code and figure summaries

**Global analysis of real-world consumption and expenditure versus clinical benefit of novel oncology drugs**

## Scope

Code covers the main 53-drug, two-year pipeline, descriptive analyses, SU two-part
regression (including the excluding-US comparison), quarterly trends and the
OS-classification scenario. Plotting scripts and their helpers are included.
Uptake timing/anchor/regression and one-, three- and four-year sensitivity **code is
excluded**, as are withdrawal-only analysis and manuscript-generation workflows.
Curated drug metadata and cohort inputs must be supplied externally; **metadata/source
generation scripts are not included**.

`source_data/` supplies 16 summary CSVs for 15 figures: Main 1/2/4, Extended Data 2/3
and Supplementary 1/2/4–11. Main 2 has a separate trend CSV. These include summaries
from sensitivity analyses whose code is excluded. Main 3 values remain in the
manuscript's Supplementary Table 10; ED1 and restricted SF3 have no export here.
See [column definitions and limitations](source_data/README.md). SF2/SF11 support
partial reconstruction only. This is **not complete manuscript reproduction**.

## Run

Use R (checked with R 4.5.2). In a separate working copy, supply the authorised
[inputs](REQUIRED_INPUTS.md) with the documented [schemas](INPUT_SCHEMA.md), then run:

```sh
Rscript install_dependencies.R
Rscript tasks/run_analysis.R main             # plan only
Rscript tasks/run_analysis.R main --execute   # writes/overwrites data/final outputs
```

The installer adds missing current CRAN packages; it is not a version lock.
No arguments or `all` selects the same main-only plan. If R temporary paths contain
spaces, set `TMPDIR=/tmp`. Licensed MIDAS records and other restricted raw/intermediate
inputs are not supplied; figure summaries cannot replace them.

## Access and rights

This repository is **private**, shared for inspection only. No additional reuse,
modification or redistribution licence is granted. Applicable legal rights and
exceptions are unaffected; third-party software/data retain their own terms.
