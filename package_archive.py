#!/usr/bin/env python3
"""Validate an exact combined release member list; create a new ZIP without refreshing hashes."""
import argparse
import csv
import hashlib
from pathlib import Path
import stat
import zipfile

MEMBERS = ('DEPENDENCIES.txt', 'INPUT_SCHEMA.md', 'LICENSE_STATUS.md', 'README.md', 'REQUIRED_INPUTS.md', 'SHA256_MANIFEST.csv', 'SOURCE_PROVENANCE.csv', 'VALIDATION.txt', 'WORKFLOW_MAP.md', 'data/raw/drug_flow/scripts/05_build_drug_metadata.py', 'install_dependencies.R', 'package_archive.py', 'source_data/README.md', 'source_data/extended_data_figure_02.csv', 'source_data/extended_data_figure_03.csv', 'source_data/main_figure_01.csv', 'source_data/main_figure_02.csv', 'source_data/main_figure_02_trend.csv', 'source_data/main_figure_04.csv', 'source_data/supplementary_figure_01.csv', 'source_data/supplementary_figure_02.csv', 'source_data/supplementary_figure_04.csv', 'source_data/supplementary_figure_05.csv', 'source_data/supplementary_figure_06.csv', 'source_data/supplementary_figure_07.csv', 'source_data/supplementary_figure_08.csv', 'source_data/supplementary_figure_09.csv', 'source_data/supplementary_figure_10.csv', 'source_data/supplementary_figure_11_summaries.csv', 'source_data/verification_index.csv', 'tasks/01_data_pipeline/01_build_midas_targets.R', 'tasks/01_data_pipeline/02_build_outcomes.R', 'tasks/01_data_pipeline/03_build_covariates.R', 'tasks/01_data_pipeline/03a_build_disease_daly_covariates.R', 'tasks/02_descriptive/01_table1_medicine_characteristics.R', 'tasks/02_descriptive/02_table2_country_availability.R', 'tasks/02_descriptive/03_figure1_country_su_usd_by_scb.R', 'tasks/02_descriptive/04_figure2_tumor_su_usd_by_scb.R', 'tasks/02_descriptive/helpers/country_scope.R', 'tasks/03_regression/01_describe_su_metric_distributions.R', 'tasks/03_regression/02_fit_su_two_part_model.R', 'tasks/03_regression/03_plot_su_two_part_forest.R', 'tasks/03_regression/04_fit_su_two_part_model_excluding_us.R', 'tasks/04_growth_quarterly/01_build_panel_boxplots_aqgf.R', 'tasks/04_growth_quarterly/02_plot_hist_density.R', 'tasks/04_growth_quarterly/03_plot_quarterly_trajectories.R', 'tasks/04_growth_quarterly/04_fit_trend_regression.R', 'tasks/05_scenario_analysis/01_country_level_os_benefit.R', 'tasks/05_scenario_analysis/figure4_publication_style.R', 'tasks/helpers/drug_metadata.R', 'tasks/helpers/figure_collection_style.R', 'tasks/helpers/utilisation_inputs.R', 'tasks/run_analysis.R')


def validated_payload(root: Path) -> dict[str, bytes]:
    """Reject additions, links, missing files and stale checksums before any output write."""
    allowed = set(MEMBERS)
    directories = {str(p) for member in MEMBERS for p in Path(member).parents if str(p) != "."}
    actual = set()
    for path in root.rglob("*"):
        relative = path.relative_to(root).as_posix()
        mode = path.lstat().st_mode
        if stat.S_ISLNK(mode):
            raise ValueError("Symlink rejected: " + relative)
        if stat.S_ISDIR(mode):
            if relative not in directories:
                raise ValueError("Unlisted directory: " + relative)
        elif stat.S_ISREG(mode):
            if relative not in allowed:
                raise ValueError("Unlisted file: " + relative)
            actual.add(relative)
        else:
            raise ValueError("Nonregular member rejected: " + relative)
    if actual != allowed:
        raise ValueError("Missing members: " + ", ".join(sorted(allowed - actual)))
    payload = {name: (root / name).read_bytes() for name in MEMBERS}
    rows = list(csv.DictReader(payload["SHA256_MANIFEST.csv"].decode("utf-8").splitlines()))
    names = [row["path"] for row in rows]
    if len(names) != len(set(names)) or set(names) != allowed - {"SHA256_MANIFEST.csv"}:
        raise ValueError("Checksum manifest coverage differs from member allowlist")
    for row in rows:
        data = payload[row["path"]]
        if len(data) != int(row["bytes"]) or hashlib.sha256(data).hexdigest() != row["sha256"]:
            raise ValueError("Integrity mismatch: " + row["path"])
    return payload


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--check", action="store_true")
    action.add_argument("--archive", type=Path, help="New ZIP outside this package; never overwritten")
    args = parser.parse_args()
    root = Path(__file__).resolve().parent
    payload = validated_payload(root)
    if args.archive is not None:
        target = args.archive.absolute()
        resolved = target.resolve()
        if resolved == root or root in resolved.parents:
            parser.error("Archive must be outside the release package")
        # Exclusive creation preserves earlier archives. ZIP member names are fixed.
        with zipfile.ZipFile(target, "x", compression=zipfile.ZIP_DEFLATED) as archive:
            for name in MEMBERS:
                archive.writestr(str(Path(root.name) / name), payload[name])
        with zipfile.ZipFile(target) as archive:
            if archive.testzip() is not None:
                raise RuntimeError("Archive CRC failed")
    print("Verified " + str(len(MEMBERS)) + " exact approved code/document/figure-summary members.")


if __name__ == "__main__":
    main()
