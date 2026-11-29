# Final revision figure source data

Prepared locally on 29 November 2026 for the final revision dated 28 November. **15 figures, 16 figure-data CSVs, 1,286 data rows.** With this README and `verification_index.csv`, the folder contains **18 files**. No upload was performed.

## Coverage and verification index

`verification_index.csv` records each data file's row count, SHA-256, repository-relative numerical source paths/hashes, final artwork paths/hashes, checks and limitations. `DOCX::member` identifies artwork embedded inside the saved Supplementary Information document. Source datasets are referenced, not included.

| Figure | CSV basename | Rows | Coverage |
|---|---|---:|---|
| Main 1 | main_figure_01 | 108 | 27 US/European countries, SCB-class consumption/expenditure and non-SCB shares |
| Main 2 | main_figure_02 | 32 | Eight-quarter group medians, Q1/Q3 and n |
| Main 2 legend | main_figure_02_trend | 2 | Interaction estimates, SE, 95% CI, t, exact P and inference metadata |
| Main 4 | main_figure_04 | 108 | 27 US/European countries, OS-class consumption/expenditure and shares |
| Extended Data 2 | extended_data_figure_02 | 108 | 27 other countries/regions, SCB-class totals and shares |
| Extended Data 3 | extended_data_figure_03 | 108 | Uptake scenario only, 27 US/European countries, SCB totals and shares |
| Supplementary 1 | supplementary_figure_01 | 8 | Tumour-group SCB shares and displayed drug counts, no unpublished totals |
| Supplementary 2 | supplementary_figure_02 | 32 | Box summaries only, including derived whiskers; partial reconstruction |
| Supplementary 4 | supplementary_figure_04 | 108 | 27 other countries/regions, OS-class totals/shares, eight quarters |
| Supplementary 5 | supplementary_figure_05 | 100 | 25 US/European countries, four quarters |
| Supplementary 6 | supplementary_figure_06 | 88 | 22 other countries/regions, four quarters |
| Supplementary 7 | supplementary_figure_07 | 100 | 25 US/European countries, twelve quarters |
| Supplementary 8 | supplementary_figure_08 | 112 | 28 other countries/regions, twelve quarters |
| Supplementary 9 | supplementary_figure_09 | 100 | 25 US/European countries, sixteen quarters |
| Supplementary 10 | supplementary_figure_10 | 116 | 29 other countries/regions, sixteen quarters |
| Supplementary 11 | supplementary_figure_11_summaries | 56 | 28 country-by-SCB median/count summaries and displayed country-wide annotations; partial reconstruction |

All basenames above have extension `.csv`; row counts exclude headers. Supplementary 5–10 contain SCB-class totals/shares for separately eligible cohorts, not a common longitudinal cohort. Only displayed countries are exported. Source country aliases are retained.

## Definitions and safe reuse

- Files are comma-delimited UTF-8 with one header. Decimal points are used without thousands separators. `NA` means missing, undefined or a non-applicable annotation, never zero. Status fields distinguish missing classes and undefined shares. Numeric zero preserves the existing calculated zero.
- Panel A is consumption in standard units per 10,000 population, not doses or patients. Panel B is expenditure in inflation-adjusted **2024 Q4 US dollars per 10,000 population**. Country-class amounts sum medicine contributions using country-specific approval-year populations, not one pooled-population denominator. Baseline windows are eight full calendar quarters after the approval quarter. Extended Data 3 instead starts at the first positive-consumption quarter and includes seven subsequent quarters, retaining approval-year population.
- US/European index dates use FDA/EMA approval respectively. Other-region analyses use the earlier FDA/EMA approval as an exploratory anchor, not verified local approval. SCB means substantial clinical benefit under ESMO-MCBS. OS No/without demonstrated OS benefit is an operational category, not proof of no survival benefit; it includes unresolved-evidence cases.
- Main 2 and Supplementary 2 summarize medicine-level **single-quarter sums of country-standardized rates**, including zeros, across 15 SCB and 38 non-SCB medicines each quarter. Q1/median/Q3 use R type-7 quantiles. Main 2 intervals are IQRs, not confidence intervals. Supplementary 2 whiskers are the extreme observed values within 1.5-IQR fences, not the fences themselves. No individual outlier values, coordinates or counts are exported, so its outlier dots cannot be reconstructed.
- Main 2 trend estimates describe the between-SCB-group difference in quarterly slope of natural-log(1+outcome). Drug-clustered HC1 covariance, two-sided t inference, residual df=420, 424 observations/53 medicine clusters and no multiplicity adjustment match the saved legend/model. These are model counts, not released observations. Exact P values are retained, rather than the rounded legend strings.
- Main/Extended Data bar files repeat `share_without_pct` on both class rows: it is always the **without-benefit share**, not that row's class share. Supplementary 4–10 instead give each row's class share in `share_percent`. Their `country_total` repeats across classes. Use `share_label` or `without_benefit_annotation` for the actual printed labels (`<1`, `>99`, genuine 0/100 or absent). Do not sum repeated totals/shares. Shares require both class records and a positive denominator. Luxembourg's absent class and New Zealand's zero-expenditure denominator remain distinct.
- Supplementary 1 repeats the tumour-group drug count across classes/outcomes. Supplementary 11 repeats country-wide n and displayed By Q1/After Q8 counts/percentages across class rows: deduplicate by country before summing. Its class median is the first 50% threshold (lower middle rank for even n), not the arithmetic median. By Q1 includes pre-/approval-quarter positives; `>Q8` pools later first positives; `—` means an empty class, not quarter zero. Counts describe drug-country pairs, not patients. No individual points, coordinates, exact later quarters or finer country-by-SCB timing-bin counts, including singleton bins, are exported. These summaries cannot reconstruct the dots.
- Amounts/quantiles generally use two decimal places. Main/Extended Data values below one retain three significant figures; supplementary nonzero values that would round to zero also retain three significant figures. Numeric shares use two decimals in main/Extended Data and one in supplementary files, with extra precision for tiny/near-100 nonboundary shares. Exact printed annotations are preserved separately. Rounded segments may differ from rounded totals by 0.01; calculate ratios from unrounded sources when exact arithmetic is needed. Tiny positive contributions are not replaced by zero.
- Blank quarterly sales cells follow the **author-confirmed zero/no-recorded-sales convention** recorded in the project workbook on 14 October 2026. This is owner confirmation, not independent vendor-dictionary validation. Absent country-class records remain missing and undefined shares remain `NA`; these exports do not recover distinct upstream reporting histories.

## Checks and limits

Actual saved exports were compared with current final PDFs or embedded supplementary artwork, including printed labels and relevant legends. Prior deeper numerical audits were reused only after checking current hashes. Main/Extended Data resolvable bar-coordinate discrepancies are below 0.00254 pt; Main 2 median/IQR discrepancies after rounding are below 0.00758 pt. Supplementary 2's 32 boxes/160 endpoints agree with current SVG within 0.00595 pt. Supplementary 1's eight percentages, Supplementary 4–10's 362 annotation positions and Supplementary 11's 56 medians/56 count-percentage entries agree. Raster bars were visually assessed, not exhaustively pixel-digitized. Independent final read-only review covers consistency and restricted-data exclusion.

Eight positive Extended Data 2 segments remain below recoverable artwork resolution. Their source values and labels reconcile, but exact tiny geometry is not certified. Supplementary 2 and 11 deliberately provide partial reconstruction. Supplementary 5–10 retain **12 of 79 stale historical input-receipt entries**; current-input numerical concordance does not repair that build-history gap. No receipts were refreshed.

These checks are not a fresh full vendor-ingestion audit, independent clinical re-scoring or external-source validation. Historical manual-scoring provenance limitations remain. Local aggregate-package approval does not independently establish third-party licensing or authorize publication. Saved manuscript Data Availability wording was not changed; resolve publication permissions/wording separately.

## Exclusions

**Main Figure 3 source data are already provided in existing Supplementary Table 10** (all 40 plotted estimates and associated inference). Extended Data Figure 1 gives counts directly in the flowchart. Supplementary Figure 3 is excluded at the author's request because its underlying drug-level sales/model-input data are restricted. No new table exports are included.

No vendor inputs, drug identifiers, drug-level/intermediate sales panels, per-pair timing, individual outliers, model residuals, scoring forms or diagnostic datasets are included. Manuscript, artwork and analysis code were not edited. This folder is a local source-data package, not an upload or an updated code archive.
