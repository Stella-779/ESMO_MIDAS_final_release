# Figure summary data

Sixteen UTF-8 CSVs (1,286 data rows) cover 15 figures. Filenames identify Main 1/2/4,
Extended Data 2/3 and Supplementary 1/2/4–11; `main_figure_02_trend.csv` holds the
Main 2 trend estimates. Only displayed countries/classes are included. These are
aggregate summaries, not the licensed observations needed to rerun the analyses.

## Columns and units

| File group | Main columns and interpretation |
|---|---|
| Main 1/4, ED2/3 | `panel`, `outcome`, `country`, `benefit_class`, `value`; `share_without_pct` always refers to the **without-benefit** share, repeated on both class rows. `share_label` is the printed annotation. Record/value/share status columns distinguish absent classes and undefined shares. |
| Main 2 | `postapproval_quarter`, `scb_group`, `n_drugs`, `median`, `q1`, `q3`; quartiles are IQR endpoints, not confidence limits. |
| Main 2 trend | `estimate`, `std_error`, `ci_low`, `ci_high`, `t_statistic`, exact `p_value`; between-SCB-group difference in quarterly slope of natural-log(1+outcome), with inference/count fields. Drug-clustered HC1 covariance; two-sided t inference, residual df 420; no multiplicity adjustment. |
| SF1 | `tumour_group`, `scb_class`, `share_percent`, `n_drugs`; counts repeat across class/outcome rows. |
| SF2 | `post_approval_quarter`, `scb_class`, `n`, `q1`, `median`, `q3`, `whisker_low`, `whisker_high`; whiskers are observed extrema within 1.5-IQR fences, not the fences. |
| SF4–10 | `value`, `country_total`, `share_percent` for each `benefit_class`; total repeats across classes. `without_benefit_annotation` is the displayed annotation. `record_status`/`share_status` distinguish missing and undefined values. |
| SF11 | `class_n`, `median_first_50_percent_quarter`; country-wide `country_n`, `by_q1_count/percent`, `after_q8_count/percent` repeat on class rows. Deduplicate by country before summing these annotations. |

- Panel A consumption is standard units **per 10,000 population**, not doses/patients.
  Panel B expenditure is **2024 Q4 US dollars per 10,000 population**. Country-class
  totals sum medicine contributions with their approval-year population denominators;
  they do not use one pooled-population denominator. Columns `unit`/`population_basis`
  identify the units/aggregation. Main 2/SF2 summarize single-quarter sums of these
  country-standardised rates across medicines, including zeros (15 SCB/38 non-SCB).
  Their quartiles use R type-7 quantiles.
- SCB means substantial clinical benefit under ESMO-MCBS. OS categories concern
  demonstrated overall-survival benefit; the No group includes unresolved evidence,
  not proof of no benefit. `country_group`/`region` and order fields identify the
  plotted scope/order. `source_file`/`source_path` reference external numerical sources,
  not additional files supplied here.
- Main and SF4 windows are eight full calendar quarters after approval. SF5–6 use
  four quarters, SF7–8 twelve, SF9–10 sixteen; these are separately eligible cohorts.
  US/European dates use FDA/EMA approval respectively; other-region dates use the
  earlier agency date, not verified local approval. ED3 instead starts at the first
  positive-consumption quarter and includes seven subsequent quarters, retaining
  approval-year population. `window`/`window_quarters` record the window.
- SF11 median is the first 50% threshold (lower middle rank for even n), not an
  arithmetic median. By Q1 includes pre-/approval-quarter positives; After Q8 pools
  later positives. Counts concern drug-country pairs, not patients. `—` is an empty
  class, not quarter zero; count/percent/median unit columns define each measure.

## Missingness, rounding and reconstruction limits

`NA` means missing, undefined or non-applicable, **never zero**. Zero preserves the
calculated zero. Shares require both class records and a positive denominator.
Underlying blank sales follow the owner's confirmed zero/no-recorded-sales convention,
not an independently inspected vendor dictionary; absent class records remain missing.
Do not sum repeated country totals, counts or shares across class rows.

Amounts generally use two decimals; tiny positive values retain additional significant
figures rather than becoming zero. Share columns are percentages (0–100), not
proportions. Tiny/near-100 shares retain extra precision, and printed `<1`/`>99` labels
are separate. Rounded parts can differ from rounded totals; the files cannot recover
unrounded arithmetic or original source reporting histories.

SF2 excludes individual outliers; SF11 excludes individual points and finer timing-bin
counts. Both permit **partial reconstruction only**. Eight positive ED2 segments are
below recoverable artwork geometry. Some SF5–10 historical provenance receipts are stale;
the summaries do not certify a complete upstream rerun. Main 3 values remain in the
manuscript's Supplementary Table 10, ED1 in its flowchart; restricted SF3 is excluded.
No artwork, vendor inputs, individual sales panels or new table exports are supplied.
