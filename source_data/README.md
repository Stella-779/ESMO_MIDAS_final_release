# Figure summary data

Sixteen UTF-8 CSVs (1,286 data rows) cover 15 figures. Filenames identify Main 1/2/4,
Extended Data 2/3 and Supplementary 1/2/4–11; `main_figure_02_trend.csv` holds the
Main 2 trend estimates. Only displayed countries/classes are included. These are
selected aggregate source data.

## Columns and units

| File group | Main columns and interpretation |
|---|---|
| Main 1/4, ED2/3 | `panel`, `outcome`, `country`, `benefit_class`, `value`; `share_without_pct` always refers to the **without-benefit** share, repeated on both class rows. `share_label` is the printed annotation. Record/value/share status columns distinguish absent classes and undefined shares. |
| Main 2 | `postapproval_quarter`, `scb_group`, `n_drugs`, `median`, `q1`, `q3`; quartiles are IQR endpoints, not confidence limits. |
| Main 2 trend | `estimate`, `std_error`, `ci_low`, `ci_high`, `t_statistic`, exact `p_value`; between-SCB-group difference in quarterly slope of natural-log(1+outcome), with inference/count fields. Drug-clustered HC1 covariance; two-sided t inference, residual df 420; no multiplicity adjustment. |
| SF1 | `tumour_group`, `scb_class`, `share_percent`, `n_drugs`; counts repeat across class/outcome rows. |
| SF2 | `post_approval_quarter`, `scb_class`, `n`, `q1`, `median`, `q3`, `whisker_low`, `whisker_high`; whiskers are observed extrema within 1.5-IQR fences. |
| SF4–10 | `value`, `country_total`, `share_percent` for each `benefit_class`; total repeats across classes. `without_benefit_annotation` is the displayed annotation. `record_status`/`share_status` distinguish missing and undefined values. |
| SF11 | `class_n`, `median_first_50_percent_quarter`; country-wide `country_n`, `by_q1_count/percent`, `after_q8_count/percent` repeat on class rows. Deduplicate by country before summing these annotations. |

- Panel A consumption is standard units **per 10,000 population**.
  Panel B expenditure is **2024 Q4 US dollars per 10,000 population**. Country-class
  totals sum medicine contributions using each medicine's approval-year population denominator. Columns `unit`/`population_basis`
  identify the units/aggregation. Main 2/SF2 summarize single-quarter sums of these
  country-standardised rates across medicines, including zeros (15 SCB/38 non-SCB).
  Their quartiles use R type-7 quantiles.
- SCB means substantial clinical benefit under ESMO-MCBS. OS categories concern
  demonstrated overall-survival benefit; the No group includes unresolved evidence. `country_group`/`region` and order fields identify the
  plotted scope/order. `source_file`/`source_path` identify external numerical sources.
- Main and SF4 windows are eight full calendar quarters after approval. SF5–6 use
  four quarters, SF7–8 twelve, SF9–10 sixteen; these are separately eligible cohorts.
  US/European dates use FDA/EMA approval respectively; other-region dates use the
  earlier agency date. ED3 instead starts at the first
  positive-consumption quarter and includes seven subsequent quarters, retaining
  approval-year population. `window`/`window_quarters` record the window.
- SF11 median is the first 50% threshold (lower middle rank for even n). By Q1 includes pre-/approval-quarter positives; After Q8 pools
  later positives. Counts are drug-country pairs. `—` is an empty
  class, not quarter zero; count/percent/median unit columns define each measure.

## Missingness and rounding

`NA` means missing, undefined or non-applicable, **never zero**. Zero preserves the
calculated zero. Shares require both class records and a positive denominator.
Blank sales follow the owner-confirmed zero/no-recorded-sales convention; absent
class records remain missing.
Do not sum repeated country totals, counts or shares across class rows.

Amounts generally use two decimals; tiny positive values retain additional significant
figures rather than becoming zero. Share columns are percentages (0–100), not
proportions. Tiny/near-100 shares retain extra precision, and printed `<1`/`>99` labels
are separate. Rounded parts can differ from rounded totals.

SF2 provides box and derived-whisker summaries. SF11 provides country-class median
quarters and counts, together with country-wide timing annotations.
