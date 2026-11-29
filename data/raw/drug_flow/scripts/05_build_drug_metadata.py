#!/usr/bin/env python3
"""Reconstruct clinical-benefit evidence and export the confirmed clean source."""
from __future__ import annotations

import csv
import argparse
import hashlib
import json
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
BASE = ROOT / "data/raw/drug_flow"
RECORDS = BASE / "03_initial_indications/records"
OUT = BASE / "05_clinical_benefit/mapping"


def read(path: Path) -> list[dict]:
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return list(csv.DictReader(handle))


def norm(value: str) -> str:
    return re.sub(r"[^a-z0-9]", "", value.lower())


def write(path: Path, rows: list[dict]) -> None:
    assert rows
    with path.open("w", encoding="utf-8-sig", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(rows[0]))
        writer.writeheader()
        writer.writerows(rows)


def compact(value) -> str:
    if isinstance(value, (dict, list)):
        return json.dumps(value, ensure_ascii=False)
    return str(value or "").strip()


def clean_excerpt(text: str) -> str:
    """Remove PDF layout whitespace and line-number artifacts, not clinical restrictions."""
    lines = text.splitlines()
    # The original numbered-label extract keeps >=3 spaces after marginal line numbers.
    lines = [re.sub(r"^\s*\d+\s{3,}(?=\S)", "", line) for line in lines]
    return re.sub(r"\s+", " ", " ".join(lines)).strip()


def classify_os(median_gain: str, formal_significance: str) -> str:
    """Require both criteria; preserve unresolved evidence rather than impute zero."""
    allowed = {"TRUE", "FALSE", "UNKNOWN"}
    if median_gain not in allowed or formal_significance not in allowed:
        raise ValueError("OS criteria must be TRUE, FALSE or UNKNOWN")
    if "FALSE" in (median_gain, formal_significance):
        return "0"
    if median_gain == formal_significance == "TRUE":
        return "1"
    return ""


def load_os_adjudications(path: Path) -> dict[str, dict]:
    """Load approved label corrections and unresolved-evidence operational Nos."""
    rows = read(path)
    adjudications = {row["drug"]: row for row in rows}
    approved = {
        "dinutuximab": ("1", "0", "96"), "ripretinib": ("0", "1", "228"),
        "asciminib": ("0", "0", ""), "idecabtagene vicleucel": ("0", "0", ""),
        "relugolix": ("0", "0", "321"),
        "nivolumab and relatlimab-rmbw": ("0", "0", "330"),
    }
    if len(adjudications) != len(rows) or set(adjudications) != set(approved):
        raise ValueError("OS adjudications must contain exactly the six approved drugs, once each")
    for drug, row in adjudications.items():
        if tuple(row[k] for k in ("recorded_os_benefit", "current_os_benefit", "scorecard_id")) != approved[drug]:
            raise ValueError(f"OS adjudication differs from approved correction: {drug}")
        if not row["os_benefit_evidence"].strip() or not row["decision_id"].strip():
            raise ValueError(f"OS adjudication needs evidence and decision provenance: {drug}")
    return adjudications


def main(export_clean: Path | None = None) -> None:
    inputs = [
        RECORDS / "CONFIRMED_53_COHORT.csv",
        RECORDS / "CONFIRMED_53_SCORE_COMPARISON.csv",
        RECORDS / "CONFIRMED_53_INITIAL_INDICATIONS.csv",
        RECORDS / "FDA_INITIAL_LABEL_EXCERPTS.json",
        OUT / "fda_indication_annotations.csv",
        OUT / "mapping_review_annotations.json",
        ROOT / "data/raw/drug_flow/05_clinical_benefit/inputs/historical_metadata_54.csv",
        ROOT / "data/raw/drug_flow/05_clinical_benefit/inputs/archived_os_benefit_54.csv",
        ROOT / "data/raw/drug_flow/05_clinical_benefit/manual_scoring/supplementary_pivotal_trial_table_manual_scoring_curated_input.csv",
        ROOT / "data/raw/drug_flow/05_clinical_benefit/scorecards/esmo_mcbs_solid_scorecards.json",
        ROOT / "data/raw/drug_flow/05_clinical_benefit/scorecards/esmo_mcbs_haematological_scorecards.json",
        BASE / "02_regulatory_history/fda/evidence/dailymed_initial_labels/INDICATION_EXTRACTS.json",
        OUT / "manual_os_extractions.json",
        OUT / "OS_BENEFIT_REVIEW.csv",
        OUT / "os_category_adjudications.csv",
    ]
    fingerprints = {p: hashlib.sha256(p.read_bytes()).hexdigest() for p in inputs}
    cohorts = read(inputs[0])
    comparisons = {r["drug"]: r for r in read(inputs[1])}
    indication_rows = read(inputs[2])
    excerpts = json.loads(inputs[3].read_text())
    historical = {r['drug']: r for r in json.loads(inputs[11].read_text())}
    manual_os = json.loads(inputs[12].read_text())
    os_review_rows = read(inputs[13])
    os_adjudications = load_os_adjudications(inputs[14])
    os_reviews = {r['drug']: r for r in os_review_rows}
    assert len(os_reviews) == len(os_review_rows), "Duplicate OS review drug"
    for record in historical.values():
        for field in ('xml_file', 'zip_file'):
            path = ROOT / record[field]
            fingerprints[path] = hashlib.sha256(path.read_bytes()).hexdigest()
    annotations = {r["drug"]: r for r in read(inputs[4])}
    reviews = json.loads(inputs[5].read_text())
    with inputs[6].open(encoding="utf-8-sig") as handle:
        raw = list(csv.reader(handle))
    old = {norm(r[0]): r for r in raw[2:] if r and r[0].strip()}
    os_rows = {norm(r["drug molecule name"]): r for r in read(inputs[7])}
    manual = {norm(r["drug_molecule_name"]): r for r in read(inputs[8])}
    cards = {}
    for family, path in zip(("solid", "haematological"), inputs[9:11]):
        for card in json.loads(path.read_text()):
            key = (family, str(card["scorecardId"]))
            if key in cards:
                raise ValueError(f"Ambiguous archived card: {key}")
            cards[key] = card
    names = {r["drug"] for r in cohorts}
    assert len(cohorts) == len(names) == 53
    assert names == set(annotations) == set(reviews) == set(comparisons)
    assert names == set(os_reviews)
    outputs = []
    for cohort in cohorts:
        drug = cohort["drug"]
        match = comparisons[drug]
        key = norm(match["source_table_name"])
        original = old[key]
        os = os_rows[key]
        annotation = annotations[drug]
        review = reviews[drug]
        chosen = review.get("selected_initial_indication", "1")
        records = [r for r in indication_rows if r["drug"] == drug and r["indication_group"] == chosen]
        assert len(records) == 1, drug
        record = records[0]
        label_candidates = [r for r in excerpts if r["drug"] == drug]
        if label_candidates:
            label = label_candidates[0]
            full_text = label["indication_text"]
            selected_text = full_text
            if "selected_text_start" in review:
                assert review["selected_text_start"] in selected_text, drug
                selected_text = selected_text.split(review["selected_text_start"], 1)[1]
                if review.get("selected_text_end"):
                    assert review["selected_text_end"] in selected_text, drug
                    selected_text = selected_text.split(review["selected_text_end"], 1)[0]
                selected_text = review.get("selected_text_prefix", "") + selected_text
            evidence_kind = "original_FDA_label_Section_1"
            local_file = label["local_file"]
        elif drug in historical:
            historical_record = historical[drug]
            full_text = selected_text = historical_record['indication_text']
            evidence_kind = "original_approval_era_label_via_NLM_DailyMed_SPL"
            local_file = historical_record['xml_file']
        else:
            full_text = selected_text = record["initial_fda_indication"]
            evidence_kind = "historical_FDA_indication_summary_original_label_pending"
            local_file = ""
        row = dict(
            drug=drug,
            drug_std=cohort["drug_std"],
            fda_initial_approval_date=cohort["FDA_first_indication_approval_date"],
            ema_initial_approval_date=cohort["EMA_first_indication_approval_date"],
            selected_initial_indication_number=chosen,
            selection_note=review.get("selection_note", "Initial indication; grouped histologies retained"),
            fda_initial_indication=clean_excerpt(selected_text),
            fda_indication_evidence_type=evidence_kind,
            fda_source_urls=record["source"],
            fda_local_label=local_file,
            historical_label_metadata=compact(historical.get(drug, {})),
            fda_original_section1_extract=full_text,
            tumour_subtype=annotation["tumour_subtype"],
            stage_or_treatment_setting=annotation["stage_or_treatment_setting"],
            subgroup=annotation["subgroup"],
            combination_partners=annotation["combination_partners"],
            analysis_disease_category=annotation["analysis_disease_category"],
            analysis_daly_cause=annotation["analysis_daly_cause"],
            analysis_tumour_group=annotation["analysis_tumour_group"],
            analysis_mapping_provenance=annotation["analysis_mapping_provenance"],
            original_scorecard_reference=os["scorecard_link"],
            candidate_scorecard_reference="",
            score_evidence_type=match["selected_source_kind"],
            score_archive_file="",
            scorecard_id="",
            score_version="",
            score_issue_date="",
            score_last_update="",
            esmo_scored_indication="",
            esmo_scored_population="",
            score_form="",
            trial_name="",
            trial_nct="",
            trial_phase="",
            comparator="",
            trial_design_source_text="",
            primary_endpoint="",
            evaluated_endpoint="",
            archived_preliminary_scores="",
            archived_final_scores="",
            initial_esmo_score_legacy=original[24],
            recorded_esmo_score=match["recorded_grade"],
            archived_combined_final_score="",
            recorded_scb=match["current_scb"],
            demonstrated_os_benefit_recorded=os["OS_benefit"],
            os_benefit_evidence_recorded=os["os_evidence"],
            demonstrated_os_benefit=os["OS_benefit"],
            os_benefit_evidence=os["os_evidence"],
            os_benefit_verification="Existing classification retained; not independently re-adjudicated",
            os_control="", os_gain="", os_hr="",
            os_treatment="", os_estimate_source_type="", os_estimate_source="",
            os_extraction_note="", os_strict_rule_audit_only="",
            os_median_gain_criterion="", os_formal_significance_criterion="",
            os_classification_basis="", os_verification_source="",
            pfs_control="", pfs_gain="", pfs_hr="", orr="", dor="",
            qol_evidence="", toxicity_evidence="", score_adjustments="",
            evidence_references="", evidence_links="", source_comments="",
            legacy_initial_trial=original[9],
            legacy_initial_trial_link=original[11],
            manual_score_components_legacy="",
            mapping_assessment=review["mapping_assessment"],
            mapping_notes=review["mapping_notes"],
            score_retention_decision="Author confirmed retaining current scores with indication-versus-trial population qualifications; not independent validation of calculations",
            additional_scorecard_evidence="",
            analysis_ready="FALSE",
        )
        link = os["scorecard_link"]
        if drug in historical:
            row['fda_source_urls'] += ';' + historical[drug]['source_url']
        if link.startswith("http"):
            family = "haematological" if "haematological" in link else "solid"
            sid = review.get("candidate_scorecard_id", re.search(r"scorecard=(\d+)", link)[1])
            card = cards[(family, sid)]
            row["candidate_scorecard_reference"] = re.sub(r"scorecard=[^&]+", "scorecard=" + sid, link)
            row["score_archive_file"] = str(inputs[10 if family == "haematological" else 9].relative_to(ROOT))
            row["scorecard_id"] = sid
            row["score_version"] = card.get("esmoMcbsVersion", "")
            row["score_issue_date"] = card.get("issueDate", "")
            row["score_last_update"] = card.get("lastUpdateOrScorecardMaintance", "")
            row["esmo_scored_indication"] = compact({k: v for k, v in card.items() if "therapeuticindication" in k.lower()})
            row["esmo_scored_population"] = compact({k: v for k, v in card.items() if any(x in k.lower() for x in ("biomarker", "stage", "subtype"))})
            row["score_form"] = compact({k: v for k, v in card.items() if k.startswith("forms")})
            for destination, source in {
                "trial_name": "trialName", "trial_nct": "nct", "trial_phase": "phase",
                "comparator": "controlArm", "primary_endpoint": "primaryOutcome",
                "evaluated_endpoint": "evaluatedOutcome", "os_control": "osControl",
                "os_gain": "osGain", "os_hr": "osHr", "pfs_control": "pfsControl",
                "pfs_gain": "pfsGain", "pfs_hr": "pfsHr", "orr": "orr", "dor": "dor",
                "qol_evidence": "qolComment", "evidence_references": "references",
                "evidence_links": "articleUrls",
            }.items():
                row[destination] = compact(card.get(source, ""))
            preliminary = {k: v for k, v in card.items() if k.startswith("preliminary") and "Score" in k}
            final = {k: v for k, v in card.items() if k.startswith("final") and "Score" in k}
            row["archived_preliminary_scores"] = compact(preliminary)
            row["archived_final_scores"] = compact(final)
            # Preserve both assessments where the source provides both; never discard A.
            row["archived_combined_final_score"] = "/".join(dict.fromkeys(str(v) for k, v in sorted(final.items(), key=lambda kv: ("NonCurative" not in kv[0], kv[0]))))
            row["toxicity_evidence"] = compact({k: v for k, v in card.items() if "toxicity" in k.lower() or "adverseeffects" in k.lower()})
            row["score_adjustments"] = compact({k: v for k, v in card.items() if "adjustment" in k.lower()})
            row["source_comments"] = compact({k: v for k, v in card.items() if k.startswith("comment") or k in ("pendingData", "typeOfPendingData")})
            for extra in review.get("additional_card_ids", []):
                if not row["additional_scorecard_evidence"]:
                    row["additional_scorecard_evidence"] = []
                row["additional_scorecard_evidence"].append(cards[(family, extra)])
            row["additional_scorecard_evidence"] = compact(row["additional_scorecard_evidence"])
            row["os_estimate_source_type"] = "matched_archived_ESMO_scorecard"
            row["os_estimate_source"] = row["candidate_scorecard_reference"]
            row["os_extraction_note"] = "Raw scorecard values preserved. Blank means not supplied, not zero. Trial verification is separate from extraction."
        else:
            m = manual[key]
            row["candidate_scorecard_reference"] = str(inputs[8].relative_to(ROOT))
            row["score_form"] = m["form_used_for_scoring"]
            row["score_version"] = m["form_used_for_scoring"].split(";")[0].strip()
            row["trial_nct"] = m["nct_trial_id"]
            row["trial_design_source_text"] = m["single_arm_vs_two_arm"]
            row["evaluated_endpoint"] = m["evaluated_outcomes"]
            forms = re.findall(r"Form [123][abc]?", m["form_used_for_scoring"])
            if len(set(forms)) == 1 and forms[0] in ("Form 2a", "Form 2b"):
                endpoint = {"Form 2a": "OS", "Form 2b": "PFS"}[forms[0]]
                if endpoint not in m["evaluated_outcomes"]:
                    raise ValueError(f"Manual form/outcome conflict: {drug}")
                row["evaluated_endpoint"] = endpoint
            row["source_comments"] = m["notes"]
            row["manual_score_components_legacy"] = compact({raw[1][i].strip(): original[i] for i in (28, 29, 30, 31, 32, 33, 34)})
            row["additional_scorecard_evidence"] = match["other_trial_matched_archived_cards"]
            extracted = manual_os[drug]
            for field in ("os_control", "os_gain", "os_hr", "os_treatment"):
                row[field] = extracted[field]
            row["os_estimate_source_type"] = "trial_publication_or_followup"
            row["os_estimate_source"] = extracted["source_url"]
            row["os_extraction_note"] = extracted["extraction_note"]
        adjudication = os_reviews[drug]
        result = classify_os(adjudication["median_gain_criterion"], adjudication["formal_significance_criterion"])
        assert result == adjudication["reviewed_os_benefit"], drug
        row["os_strict_rule_audit_only"] = result
        row["os_median_gain_criterion"] = adjudication["median_gain_criterion"]
        row["os_formal_significance_criterion"] = adjudication["formal_significance_criterion"]
        row["os_benefit_verification"] = "Author confirmed direct use of drug_OS_benefit.csv; strict-rule review is audit only and not applied"
        row["os_classification_basis"] = adjudication["decision_basis"]
        row["os_verification_source"] = adjudication["verification_source"]
        if drug in os_adjudications:
            current = os_adjudications[drug]
            if (row["demonstrated_os_benefit_recorded"] != current["recorded_os_benefit"]
                    or row["scorecard_id"] != current["scorecard_id"]):
                raise ValueError(f"OS adjudication does not match recorded archive/card: {drug}")
            row["demonstrated_os_benefit"] = current["current_os_benefit"]
            row["os_benefit_evidence"] = current["os_benefit_evidence"]
            row["os_benefit_verification"] = (
                f"Current archive-only nominal HR AND positive median OS gain rule; "
                f"curated adjudication: {inputs[14].relative_to(ROOT)}; {current['decision_id']}. "
                "Recorded evidence and strict-rule criteria/basis/source remain historical audit only, not current nominal adjudication."
            )
        outputs.append(row)
    assert len(outputs) == 53 and len({r["drug"] for r in outputs}) == 53
    assert all(r["fda_initial_indication"] and r["mapping_notes"] for r in outputs)
    assert all(r["recorded_esmo_score"] == comparisons[r["drug"]]["recorded_grade"] for r in outputs)
    assert all(r["recorded_scb"] == comparisons[r["drug"]]["current_scb"] for r in outputs)
    assert set(manual_os) == {r["drug"] for r in outputs if not r["scorecard_id"]}
    assert all(r["analysis_disease_category"] and r["analysis_daly_cause"] and r["analysis_tumour_group"] for r in outputs)
    assert all(hashlib.sha256(p.read_bytes()).hexdigest() == digest for p, digest in fingerprints.items())
    write(OUT / "clinical_evidence_extraction.csv", outputs)
    fingerprint_path = OUT / "SOURCE_FINGERPRINTS.csv"
    if fingerprint_path.exists():
        retained = {r["path"]: r["sha256"] for r in read(fingerprint_path)}
        changed = [str(p.relative_to(ROOT)) for p, digest in fingerprints.items()
                   if retained.get(str(p.relative_to(ROOT))) != digest]
        if changed:
            print("WARNING: retained SOURCE_FINGERPRINTS.csv unchanged; inputs not recertified: " + "; ".join(changed))
    else:
        write(fingerprint_path, [{"path": str(p.relative_to(ROOT)), "sha256": v} for p, v in fingerprints.items()])
    if export_clean is not None:
        fields = [
            "drug", "drug_std", "fda_initial_approval_date", "ema_initial_approval_date",
            "selected_initial_indication_number", "selection_note", "fda_initial_indication",
            "tumour_subtype", "stage_or_treatment_setting", "subgroup", "combination_partners",
            "fda_source_urls", "fda_indication_evidence_type",
            "analysis_disease_category", "analysis_daly_cause", "analysis_tumour_group",
            "recorded_esmo_score", "recorded_scb", "score_evidence_type",
            "candidate_scorecard_reference", "scorecard_id", "score_archive_file",
            "score_version", "score_issue_date", "score_last_update", "score_form",
            "esmo_scored_indication", "esmo_scored_population", "trial_name", "trial_nct",
            "trial_phase", "comparator", "primary_endpoint", "evaluated_endpoint",
            "qol_evidence", "toxicity_evidence", "score_adjustments",
            "demonstrated_os_benefit", "os_benefit_evidence", "mapping_notes",
        ]
        rename = {"recorded_esmo_score": "esmo_mcbs_score", "recorded_scb": "scb_category",
                  "candidate_scorecard_reference": "esmo_score_source"}
        clean = []
        for row in outputs:
            record = {rename.get(k, k): row[k] for k in fields}
            record["os_source"] = str(inputs[14 if row["drug"] in os_adjudications else 7].relative_to(ROOT))
            clean.append(record)
        categories = read(ROOT / "data/raw/drug_flow/02_regulatory_history/decisions/confirmed_stage_treatment_setting.csv")
        category_map = {r["drug_std"]: r for r in categories}
        if len(category_map) != len(categories) or set(category_map) != {r["drug_std"] for r in clean}:
            raise ValueError("Confirmed stage categories do not match clean metadata cohort")
        for record in clean:
            category = category_map[record["drug_std"]]
            if category["review_status"] != "CONFIRMED":
                raise ValueError("Unconfirmed stage category")
            for field in ("confirmed_stage_or_disease_status", "confirmed_treatment_line_or_setting"):
                if not category[field].strip():
                    raise ValueError("Empty confirmed category")
                record[field] = category[field]
        write(export_clean, clean)
        print(f"Exported clean source: {len(clean)} drugs, {len(clean[0])} named columns: {export_clean}")
    print(f"Saved clinical evidence extraction: {len(outputs)} rows, {len(outputs[0])} columns.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--export-clean", type=Path, help="Explicit destination for the clean, single-header source")
    main(parser.parse_args().export_clean)
