# ESMO–MIDAS final release: main-analysis code and figure summaries

**Global analysis of real-world consumption and expenditure versus clinical benefit of novel oncology drugs**

## Two distinct payloads — not complete manuscript reproduction

This separate final release contains **53 explicitly allowlisted files**: 35 code,
documentation and integrity files plus 18 reviewed files in `source_data/`. The October
peer-review package is retained unchanged. Publication is a separate operation from
local preparation; the destination is https://github.com/Stella-779/ESMO_MIDAS_final_release.

### Main-analysis-only code

Included: the main 53-drug, two-year (eight full post-approval quarters) pipeline;
medicine and country/tumour-group descriptive analyses; main SU two-part regressions,
their existing excluding-US comparison and forest plots; quarterly distributions,
trajectories and trend regression (including the quarter-factor comparison); and the
OS-classification scenario, with the current OS metadata producer and transitive helpers.
Already prepared authorised cohort/metadata inputs are required: the runner does not
build the full evidence/cohort source pipeline.

**Code exclusions:** all uptake timing, uptake-anchor and uptake regression workflows;
one-, three- and four-year sensitivity workflows; withdrawal-only analysis; historical
crosscheck; pivotal-trial/evidence-table builders; broad publication replay, optional
diagnostics and manuscript/document exporters. Summary data for some excluded workflows
are included below; this does not mean their analysis code is released.

### Broader figure-summary coverage

`source_data/` contains **16 figure-data CSVs for 15 figures**, 1,286 data rows, a
verification index and README (18 files total). Coverage is Main Figures **1, 2, 4**;
Extended Data Figures **2, 3**; Supplementary Figures **1, 2, 4–11**. Main Figure 2 has
a separate trend-estimate CSV. These are selected displayed aggregates, including the
uptake scenario and one-/three-/four-year summaries whose analysis code is excluded.
See [source-data definitions and qualifications](source_data/README.md) and
[file-level verification index](source_data/verification_index.csv).

Main Figure 3 values are provided in the manuscript's existing Supplementary Table 10,
which is **not included here**. Extended Data Figure 1 counts remain in its flowchart,
also not included. Restricted Supplementary Figure 3 data are excluded. No new table
exports are included. Supplementary Figure 2 has box/derived-whisker summaries, not
individual outliers; Supplementary Figure 11 has country-class medians/counts and
displayed country-wide annotations, not individual dots or finer timing-bin counts.
Both support **partial reconstruction only**. Eight ED2 positive segments are below
recoverable artwork resolution; SF5–10 retain 12/79 stale historical receipt entries.
These disclosed limitations were not repaired by changing historical receipts.

### Restricted inputs remain external

No vendor/raw evidence, MIDAS extracts, drug-level or drug–country sales/model datasets,
quarterly contributor panels, individual outliers, per-pair timing, model objects,
diagnostics, manuscript/artwork files, internal reports, logs, drafts or original Git
history are included. A `.py` file under `data/raw/` is code, not a data payload.
The figure aggregates do not replace runtime inputs or establish third-party rights.
Prior numerical/artwork and disclosure checks are reused only with exact source-data
hash continuity; no fresh full licensed-data replay or complete figure reconstruction
is claimed. Sales blanks follow owner-confirmed zero/no-recorded-sales semantics,
not an independently inspected vendor dictionary. See `VALIDATION.txt`.

## Software and inputs

Use R and Python; the OS producer and archive utility use only the Python standard library.
`DEPENDENCIES.txt` records detected R package requirements and the preparation-host
versions, not an environment lockfile or proof of a clean installation. To install
missing R packages explicitly, run `Rscript install_dependencies.R`; this uses current
CRAN versions, leaving existing packages unchanged. Match the recorded versions in a
separate library when evaluating version-sensitive results. Plot appearance also depends
on fonts/devices; the Figure-4 helper uses Helvetica and a SHA-256-pinned OS totals file.

`REQUIRED_INPUTS.md` and `INPUT_SCHEMA.md` describe external inputs. IQVIA MIDAS access
requires an authorised licence/agreement; obtain other source extracts and author-curated
records under their respective access and redistribution permissions. This package grants
no data-access rights. Contact the corresponding author for exact study input versions.
Public display summaries alone cannot substitute for these runtime inputs.

## Run from an isolated package copy

```sh
Rscript tasks/run_analysis.R main             # plan only; no analysis execution
Rscript tasks/run_analysis.R main --execute   # only with authorised external inputs
```

No arguments or `all` selects the same main-only plan. Other scopes are rejected.
The runner stops at the first failing script. Outputs under `data/final/` are created or
overwritten; never execute in a code-release staging tree. Scripts support some output
overrides, but not a universal relocation of all raw inputs. Start from a disposable copy
with clean analysis-related environment overrides. If R temporary paths with spaces fail,
set `TMPDIR=/tmp` for the process. The OS producer is optional, not run by this command;
its external evidence requirements and side effects are detailed in `REQUIRED_INPUTS.md`.

The original OS plotting script supports `--figure4-only OUTPUT.pdf` after its OS totals
are generated. The retained style helper refuses totals that differ from its recorded
hash. No full-figure replay, numerical validation or manuscript-display equivalence is
claimed by the preparation checks.

## Exact combined inventory and checks

`package_archive.py` has a fixed **53-file member allowlist**, including every approved
source-data filename individually: no whole-directory admission. It rejects unlisted
files/directories, hidden/session/generated files, symlinks, missing members and stale
checksums. `SHA256_MANIFEST.csv` covers all 52 other members; the manifest's own hash
is recorded in the publication handoff. `SOURCE_PROVENANCE.csv` records scientific
code originals and scoped transformations. Source-data checks are indexed separately.

From a clean combined release directory or download:

```sh
python3 package_archive.py --check
```

Git metadata is not a release member: use a clean exact-member copy rather than a Git
checkout containing `.git`. The optional `--archive NEW_PATH.zip` still selects only
the fixed members, refuses existing/in-package output paths and never refreshes hashes.
No ZIP is required for this release. Never use the original recursive workspace
`release/prepare_code_package.py`, or recursively add arbitrary workspace directories.
Analyses should run in a separate disposable input copy, not this release tree.

## Public inspection only — no additional reuse licence

Public availability does not itself grant additional rights to reuse, modify or
redistribute this package. No additional reuse licence is granted. Applicable rights
and exceptions under law are unaffected; third-party software, data and materials
retain their respective rights and access terms. This is not an open-source licence.
See `LICENSE_STATUS.md`. Historical peer-review-only terms are not carried over.

The source-data README/index are retained byte-for-byte as preparation provenance;
their local-preparation/no-upload statements describe that phase, not an assertion
about the current remote publication status. They do not override these release terms.
