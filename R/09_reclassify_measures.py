#!/usr/bin/env python3
"""
09_reclassify_measures.py — Reclassify extraordinary_measure from bottom-up

Reads coder_notes and passage text in both coded CSVs and replaces the
original extraordinary_measure categories with a grounded taxonomy
derived inductively from the data itself.

Taxonomy (7 categories):

  criminal_enforcement — Coercive state law enforcement actions
      against UOC-MP: criminal prosecution and sentencing, formal
      suspicion notifications, detention/arrest, searches and raids
      on UOC-MP premises, and evidence seizure during operations.
      Represents the deployment of the security apparatus against
      the church as an institution and its individual clerics.

  citizenship_revocation — Revocation of Ukrainian citizenship of
      UOC-MP clerics. Qualitatively distinct from criminal
      enforcement as it strips a person's legal relationship to
      the state entirely.

  legislative_action — Parliamentary and legal instruments: bills,
      laws (e.g. renaming law, ban bill readings), parliamentary
      votes, formal interpellations/inquiries to security agencies.
      Distinct from 'ban' in that these are procedural steps that
      may or may not culminate in outright prohibition.

  autocephaly_initiative — Concrete institutional push for OCU
      autocephaly: the presidential appeal to the Ecumenical
      Patriarch, diplomatic engagement with Constantinople,
      Synod proceedings, parliamentary resolutions supporting
      the Tomos. An extraordinary measure because it represents
      state intervention in religious-institutional structures
      to sever a foreign power's ecclesiastical influence.

  ban — Direct prohibition or call for prohibition of UOC-MP
      as an organisation. The sharpest legislative measure,
      qualitatively distinct from other parliamentary actions.

  sanction — Executive sanctions imposed via RNBO (National
      Security and Defence Council) against individual clerics
      or calls for international sanctions against ROC/Kirill.

  dissolution — Organisational dissolution of UOC-MP structures.

  none — No extraordinary measure proposed or taken; the passage
      contains a securitising speech act (threat framing) but
      without reference to a specific institutional action.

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

    # --- Preserve clear existing categories ---
    if current == "none":
        return "none"
    if current == "ban" and ("ban" in nl or "заборон" in pl or "law" in nl):
        return "ban"
    if current == "dissolution" and ("dissolut" in nl or "ліквід" in pl):
        return "dissolution"

    # --- Sanction (check early — applies across sources) ---
    if current == "sanction":
        return "sanction"
    if any(w in nl for w in ["sanction", "church sanctions"]):
        return "sanction"
    if "санкц" in pl and "rnbo" not in nl.replace("rnbo","") + "x":
        return "sanction"

    # --- SBU: narrow sanction match, citizenship revocation, then criminal_enforcement ---
    if source == "sbu_press_release":
        if any(w in nl for w in ["church sanctions", "sanctions list",
                                  "sanctions package"]):
            return "sanction"
        if "санкції рнбо" in combined or "санкцій рнбо" in combined:
            return "sanction"
        if "citizenship" in nl or "громадянств" in combined:
            return "citizenship_revocation"
        return "criminal_enforcement"

    # --- Political / parliamentary actions ---

    # Ban (direct prohibition)
    if any(w in nl for w in ["ban ", "banned", "prohibit", "outlaw",
                              "ban bill", "liquidat"]):
        return "ban"
    if any(w in pl for w in ["заборон", "ліквідац"]):
        return "ban"

    # Autocephaly initiative (Tomos diplomacy, Constantinople process)
    # Check before sanctions — RNBO briefings about Tomos are autocephaly
    if any(w in nl for w in ["autocephal", "tomos", "canonical",
                              "ecumenical patriarch", "synod"]):
        return "autocephaly_initiative"
    if any(w in pl for w in ["автокефал", "томос", "вселенськ"]):
        return "autocephaly_initiative"

    # Sanction (RNBO / international sanctions — non-SBU sources)
    if "sanction" in nl:
        return "sanction"
    if "санкц" in pl:
        return "sanction"

    # Legislative action (bills, votes, interpellations, legal instruments)
    if any(w in nl for w in ["legislation", "bill", "law ", "legal",
                              "rename", "resolution", "vote",
                              "parliamentary vote", "amend",
                              "interpellation", "inquiry"]):
        return "legislative_action"
    if any(w in pl for w in ["закон", "законопроект", "голосуван",
                              "постанов", "перейменуван", "запит"]):
        return "legislative_action"

    # Default: no specific extraordinary measure (pure securitising discourse)
    return "none"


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
