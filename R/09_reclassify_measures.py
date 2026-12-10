#!/usr/bin/env python3
"""
09_reclassify_measures.py — Reclassify extraordinary_measure from bottom-up

Reads coder_notes and passage text in both coded CSVs and replaces the
original extraordinary_measure categories with a grounded taxonomy
derived inductively from the data itself.

New categories:
  criminal_prosecution — conviction, sentencing, court verdict
  criminal_investigation — formal suspicion, opening proceedings, charges
  detention — arrest, detention, seizure of person
  search_operation — raids, security operations, searches of UOC-MP premises
  evidence_seizure — discovery of propaganda, weapons, passports, cash
  citizenship_revocation — revocation of Ukrainian citizenship
  legislative_action — bills, laws, renaming requirements, parliamentary votes
  autocephaly_initiative — Tomos diplomacy, appeal to Constantinople
  parliamentary_inquiry — formal interpellations to security agencies
  rhetorical_securitisation — framing UOC-MP as security threat without
                              a specific institutional action proposed/taken

The existing non-"other" values (ban, sanction, seizure, dissolution, none)
are preserved unless the notes clearly indicate a better fit.

Usage:
    python3 R/09_reclassify_measures.py
    python3 R/09_reclassify_measures.py --dry-run   # preview without writing
"""

import csv
import sys
import os
import shutil
from collections import Counter


def classify_measure(notes: str, passage: str, source: str, current: str) -> str:
    """Assign an extraordinary_measure category from notes + passage text."""
    nl = notes.lower()
    pl = passage.lower()
    combined = nl + " " + pl

    # Keep "none" as-is
    if current == "none":
        return "none"

    # Keep existing specific categories if they're accurate
    if current == "ban" and ("ban" in nl or "заборон" in pl or "law" in nl):
        return "ban"
    if current == "sanction" and ("sanction" in nl or "санкц" in pl):
        return "sanction"
    if current == "dissolution" and ("dissolut" in nl or "ліквід" in pl):
        return "dissolution"

    # --- SBU law-enforcement actions ---
    if source == "sbu_press_release":
        # Citizenship revocation
        if "citizenship" in nl or "громадянств" in combined:
            return "citizenship_revocation"

        # Criminal prosecution — sentencing, conviction, verdict
        if any(w in nl for w in ["sentenced", "conviction", "convicted",
                                  "verdict", "pleaded guilty", "years in prison",
                                  "років тюрми", "засудж"]):
            return "criminal_prosecution"
        if any(w in pl for w in ["засуджено", "вирок", "років тюрми",
                                  "років ув'язнення", "років за ґратами",
                                  "провед", "за ґратами"]):
            return "criminal_prosecution"

        # Detention / arrest
        if any(w in nl for w in ["detention", "detained", "arrest"]):
            return "detention"
        if any(w in pl for w in ["затримала", "затримано", "заарештов"]):
            return "detention"

        # Criminal investigation / suspicion
        if any(w in nl for w in ["notified of suspicion", "suspicion",
                                  "criminal proceeding", "investigation",
                                  "indicted", "charged"]):
            return "criminal_investigation"
        if any(w in pl for w in ["підозр", "повідомила про", "кримінальн"]):
            return "criminal_investigation"

        # Search / raid / security operation
        if any(w in nl for w in ["search", "raid", "security operation",
                                  "counter-intelligence", "security measure",
                                  "security campaign"]):
            return "search_operation"
        if any(w in pl for w in ["обшук", "безпеков", "перевір"]):
            return "search_operation"

        # Evidence discovery
        if any(w in nl for w in ["uncovered", "discovered", "found",
                                  "exposed", "seized material"]):
            return "evidence_seizure"
        if any(w in pl for w in ["виявила", "знайшла", "вилуч"]):
            return "evidence_seizure"

        # Fallback for SBU: most are criminal investigation
        return "criminal_investigation"

    # --- Political / parliamentary actions ---

    # Parliamentary inquiry / interpellation
    if any(w in nl for w in ["interpellation", "inquiry", "запит"]):
        return "parliamentary_inquiry"

    # Legislative action
    if any(w in nl for w in ["legislation", "bill", "law ", "legal",
                              "rename", "resolution", "vote",
                              "parliamentary vote", "amend"]):
        return "legislative_action"
    if any(w in pl for w in ["закон", "законопроект", "голосуван",
                              "постанов", "перейменуван"]):
        return "legislative_action"

    # Autocephaly initiative
    if any(w in nl for w in ["autocephal", "tomos", "canonical",
                              "ecumenical patriarch", "synod"]):
        return "autocephaly_initiative"
    if any(w in pl for w in ["автокефал", "томос", "вселенськ"]):
        return "autocephaly_initiative"

    # Sanction (RNBO / NSDC sanctions)
    if any(w in nl for w in ["sanction", "rnbo", "nsdc"]):
        return "sanction"
    if any(w in pl for w in ["санкц", "рнбо"]):
        return "sanction"

    # Ban framing
    if any(w in nl for w in ["ban ", "banned", "prohibit", "outlaw"]):
        return "ban"
    if any(w in pl for w in ["заборон"]):
        return "ban"

    # Default: rhetorical securitisation (threat framing without specific action)
    return "rhetorical_securitisation"


def reclassify(csv_path: str, dry_run: bool = False) -> dict:
    """Reclassify extraordinary_measure in a coded CSV."""
    with open(csv_path, newline="", encoding="utf-8") as f:
        reader = csv.DictReader(f)
        fieldnames = reader.fieldnames
        rows = list(reader)

    if "extraordinary_measure" not in fieldnames:
        print(f"  No extraordinary_measure column in {csv_path}")
        return {}

    changes = Counter()
    old_dist = Counter()
    new_dist = Counter()
    transitions = Counter()

    for row in rows:
        if row.get("is_securitising") != "TRUE":
            continue

        old = row.get("extraordinary_measure", "")
        old_dist[old] += 1

        notes = row.get("coder_notes", "")
        passage = row.get("passage", "")
        source = row.get("doc_content_type", "")

        new = classify_measure(notes, passage, source, old)
        new_dist[new] += 1

        if new != old:
            changes[f"{old} -> {new}"] += 1
            if not dry_run:
                row["extraordinary_measure"] = new

        transitions[(old, new)] += 1

    if not dry_run:
        backup = csv_path.replace(".csv", "_pre_reclassify.csv")
        shutil.copy2(csv_path, backup)
        print(f"  Backup: {backup}")

        with open(csv_path, "w", newline="", encoding="utf-8") as f:
            writer = csv.DictWriter(f, fieldnames=fieldnames)
            writer.writeheader()
            writer.writerows(rows)

    return {
        "old_dist": old_dist,
        "new_dist": new_dist,
        "changes": changes,
        "transitions": transitions,
    }


def main():
    dry_run = "--dry-run" in sys.argv

    if dry_run:
        print("=== DRY RUN (no files modified) ===\n")

    coded_csv = os.path.join("output", "llm_coded_full.csv")
    sec_csv = os.path.join("output", "llm_coded_securitising.csv")

    for path in [coded_csv, sec_csv]:
        if not os.path.exists(path):
            print(f"Skipping {path} (not found)")
            continue

        print(f"{'Previewing' if dry_run else 'Reclassifying'}: {path}")
        result = reclassify(path, dry_run)

        if not result:
            continue

        print("\n  BEFORE:")
        for k, v in sorted(result["old_dist"].items(), key=lambda x: -x[1]):
            print(f"    {k}: {v}")

        print("\n  AFTER:")
        for k, v in sorted(result["new_dist"].items(), key=lambda x: -x[1]):
            print(f"    {k}: {v}")

        print(f"\n  Changes: {sum(result['changes'].values())}")
        for k, v in sorted(result["changes"].items(), key=lambda x: -x[1]):
            print(f"    {k}: {v}")
        print()

    if dry_run:
        print("Re-run without --dry-run to apply changes.")


if __name__ == "__main__":
    main()
