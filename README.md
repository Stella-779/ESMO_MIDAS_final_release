# ESMO–MIDAS: data and code 

**Global analysis of real-world consumption and expenditure versus clinical benefit of novel oncology drugs**

## Scope

Code covers the main 53-drug, two-year pipeline, descriptive analyses, SU two-part
regression (including the excluding-US comparison), quarterly trends and the
OS-classification scenario. Plotting scripts and their helpers are included.
Curated drug metadata and cohort inputs must be supplied externally.

`source_data/` supplies 16 summary CSVs for 15 figures: Main 1/2/4, Extended Data 2/3
and Supplementary 1/2/4–11. Main 2 has a separate trend CSV. Main 3 values remain in the manuscript's Supplementary Table 10.
See [column definitions](source_data/README.md). SF2 supplies box summaries; SF11
supplies country medians and counts.

## Study protocol and cross-checks

- [Study protocol (PDF)](protocol/ESMO_MIDAS_Study_Protocol.pdf) describes drug selection, clinical benefit assessment and sales analyses.
- [Cross-check script](crosscheck_Y.J./cc_0426.R) runs separately from the main analysis and requires the input files referenced under `current_sources/`, including licensed MIDAS inputs.

## Run

Use R. In a separate working copy, supply the authorised
[inputs](REQUIRED_INPUTS.md) with the documented [schemas](INPUT_SCHEMA.md), then run:

```sh
Rscript install_dependencies.R
Rscript tasks/run_analysis.R main             # plan only
Rscript tasks/run_analysis.R main --execute   # writes/overwrites data/final outputs
```

The installer adds missing current CRAN packages.
No arguments or `all` selects the same main-only plan. If R temporary paths contain
spaces, set `TMPDIR=/tmp`. IQVIA MIDAS inputs require licensed access and the
external files described above.

## Access and rights

This repository is **public**, shared for inspection only. No additional reuse,
modification or redistribution licence is granted. Applicable legal rights and
exceptions are unaffected; third-party software/data retain their own terms.
