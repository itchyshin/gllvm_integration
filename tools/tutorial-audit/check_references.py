#!/usr/bin/env python3
"""Audit tutorial citation keys and the bounded manuscript reference record.

Metadata comparisons for the supplied manuscript are recorded in the Luna
review ledger; this checker verifies that the ledger remains complete and that
the public tutorial's citations and known authoritative metadata stay aligned.
It does not fetch the web or change manuscript files.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TUTORIAL = ROOT / "tutorial"
LEDGER = ROOT / "docs/dev-log/tutorial-audit/luna-inventory.md"


def require(ok: bool, message: str) -> None:
    if not ok:
        raise AssertionError(message)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--verify", action="store_true", help="run the read-only reference assertions")
    parser.parse_args()

    bib = (TUTORIAL / "references.bib").read_text(encoding="utf-8")
    keys = re.findall(r"@\w+\s*\{\s*([^,]+),", bib)
    require(len(keys) == len(set(keys)), "tutorial bibliography contains duplicate keys")
    used: set[str] = set()
    for page in TUTORIAL.glob("*.qmd"):
        used.update(re.findall(r"(?<![\w])@([A-Za-z][A-Za-z0-9_:-]*)", page.read_text(encoding="utf-8")))
    used = {key for key in used if not key.startswith(("eq-", "fig-", "tbl-"))}
    require(used <= set(keys), f"unresolved tutorial citation keys: {sorted(used - set(keys))}")

    # The three references used on the tutorial opener were checked against
    # their official journal/software citation records during this audit.
    # The two red-knot source articles were added on 2026-09-25 with the
    # metadata confirmed in the Luna ledger (PubMed 31490730; RUG research portal).
    require(used == {"brooks2017glmmtmb", "mcgillycuddy2025parsimoniously", "gllvmtmb2026",
                     "kok2019within", "mathot2020redknots"},
            f"tutorial citation set changed; review and extend this audit: {sorted(used)}")
    require("doi={10.1086/704593}" in bib and "pages={455--469}" in bib,
            "Kok et al. 2019 DOI or pages are absent or changed")
    require("doi={10.1242/jeb.231993}" in bib and "number={21}" in bib,
            "Mathot et al. 2020 DOI or issue is absent or changed")
    require("doi = {10.32614/RJ-2017-066}" in bib,
            "glmmTMB article DOI is absent or changed")
    require("volume = {112}" in bib and "number = {1}" in bib and
            "pages = {1--19}" in bib and "doi = {10.18637/jss.v112.i01}" in bib,
            "McGillycuddy et al. JSS metadata or DOI is incomplete")
    require("R package version 0.7.1; methods paper in preparation" in bib and
            "https://itchyshin.github.io/gllvmTMB/authors.html#citation" in bib,
            "gllvmTMB version citation must match the saved analysis and current citation page")
    require(not re.search(r"doi\s*=", re.search(r"@Manual\{gllvmtmb2026,(.*?)\n\}", bib, re.S).group(1), re.I),
            "do not invent a DOI for the software citation")

    # The supplied manuscript has 44 reference records. Luna's source audit
    # documents 43 author lists confirmed against source records and one
    # unresolved dataset author list; preserve that distinction explicitly.
    ledger = LEDGER.read_text(encoding="utf-8")
    block = re.search(r"```tsv\nkey\tverified full author list\tauthoritative author/source record\tstatus\n(.*?)\n```", ledger, re.S)
    require(block is not None, "the manuscript reference verification table is missing")
    rows = [line for line in block.group(1).splitlines() if line.strip()]
    require(len(rows) == 44, f"expected 44 manuscript references in the audit ledger; found {len(rows)}")
    require(sum("unresolved:" in row for row in rows) == 1,
            "unresolved manuscript reference author lists must be explicitly counted")
    require("swafford2023behavior" in "\n".join(rows),
            "the unresolved dataset reference is not identified")
    require("@Article" not in bib or "@Manual" in bib,
            "expected the software record to remain clearly identified as a manual")

    print(f"REFERENCE_AUDIT_PASS: tutorial={len(keys)} entries/{len(used)} citations; manuscript=44 records, 1 author-list unresolved")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except (AssertionError, AttributeError) as exc:
        print(f"REFERENCE_AUDIT_FAIL: {exc}", file=sys.stderr)
        raise SystemExit(1)
