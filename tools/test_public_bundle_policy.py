#!/usr/bin/env python3
"""Reject raw inputs, stale campaign artefacts and private paths in public delivery."""
from __future__ import annotations

import csv
import re
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parents[1]
BUNDLE = ROOT / "tutorial" / "downloads" / "reproduction.zip"
SITE = ROOT / "tutorial" / "_site"
DOWNLOADS = ROOT / "tutorial" / "downloads"
CAMPAIGN = ROOT / "analysis/results/bootstrap/campaign-available-response-20260921-final"
RECEIPTS = ("pilot-20260921T183822.819668-9954", "smoke-20260921T182822.854237-98388")
WITHHELD_PREFIXES = ("analysis/data/", "data/", "tutorial/downloads/data/")
WITHHELD_SUFFIXES = (".xlsx", ".xls")
TUTORIAL_SITE_INPUTS = {
    "data/arctic-charr-original.xlsx",
    "data/red-knots-original.csv",
    "data/dogs-modified.csv",
    "data/prepare-charr.R",
    "data/prepare-red-knots.R",
    "data/prepare-dogs.R",
    "data/README.md",
}
WITHHELD_BASENAMES = {"dogs.csv", "knot_data.csv", "marginal_residuals.csv"}
WITHHELD_DERIVED_PREFIXES = ("marginal-qq", "marginal-residuals", "red-knot-input-preview", "charr-input-preview")
LOCAL_PATH = re.compile(b"(?:/(?:Users|private|var/folders|Volumes|home)/|[A-Za-z]:\\\\(?:Users|home)\\\\)")
LEGACY = {
    "22_gllvm_refit_timing_smoke.R", "23_campaign_common.R", "24_glmm_campaign_shard.R",
    "25_aggregate_glmm_campaign.R", "26_gllvm_paired_concordance.R", "27_totoro_campaign.sh",
    "29_release_interval_tables.R", "target_draws.csv",
}


def withheld(name: str) -> bool:
    path = Path(name.replace("\\", "/"))
    if path.as_posix() == "tutorial/data/arctic-charr-original.xlsx":
        return False
    return (name.replace("\\", "/").startswith(WITHHELD_PREFIXES)
            or path.suffix.lower() in WITHHELD_SUFFIXES
            or path.name in WITHHELD_BASENAMES
            or path.name.startswith(WITHHELD_DERIVED_PREFIXES))


def scan(label: str, name: str, data: bytes) -> list[str]:
    if LOCAL_PATH.search(data):
        return [f"{label} contains a local absolute-path signature: {name}"]
    return []


def expected_public() -> dict[str, bytes]:
    """Return every current bootstrap artefact that must agree across delivery paths."""
    expected: dict[str, bytes] = {}
    for source in (
        ROOT / "analysis/bootstrap_helpers.R",
        ROOT / "analysis/21_bootstrap_uncertainty.R",
        ROOT / "analysis/35_totoro_available_response_campaign.sh",
        ROOT / "analysis/36_aggregate_available_response_campaign.R",
        ROOT / "analysis/tests/test_bootstrap_helpers.R",
        ROOT / "analysis/tests/test_red_knots_available_response.R",
    ):
        target = DOWNLOADS / "bootstrap" / source.name
        expected[target.relative_to(ROOT).as_posix()] = source.read_bytes()
    for source in sorted(CAMPAIGN.glob("*.csv")):
        target = DOWNLOADS / "bootstrap/available-response" / source.name
        expected[target.relative_to(ROOT).as_posix()] = source.read_bytes()
    for receipt in RECEIPTS:
        for source in sorted((ROOT / "analysis/results/bootstrap" / receipt).glob("*")):
            if source.is_file() and source.suffix.lower() in {".csv", ".json"}:
                target = DOWNLOADS / "bootstrap" / receipt / source.name
                expected[target.relative_to(ROOT).as_posix()] = source.read_bytes()
    return expected


def scan_public_links(name: str, data: bytes) -> list[str]:
    if Path(name).suffix.lower() != ".html":
        return []
    if re.search(rb"(?:href|src)=[\"'][^\"']*(?:downloads/data/|marginal_residuals\.csv|marginal-(?:qq|residuals)[^\"']*\.(?:csv|pdf|png)|(?:red-knot-input-preview|charr-input-preview)\.(?:pdf|png))", data):
        return [f"rendered site links directly to withheld empirical material: {name}"]
    return []


def detector_check() -> list[str]:
    unix = b"/" + b"Users" + b"/reader/example.csv"
    windows = b"C:" + b"\\" + b"Users" + b"\\reader\\example.csv"
    return [] if LOCAL_PATH.search(unix) and LOCAL_PATH.search(windows) else ["local-path detector fixture failed"]


def campaign_sync() -> list[str]:
    errors: list[str] = []
    expected = expected_public()
    for relative, data in expected.items():
        path = ROOT / relative
        if not path.is_file():
            errors.append(f"missing current campaign file: {relative}")
        elif path.read_bytes() != data:
            errors.append(f"stale current campaign file: {relative}")
    parts = [DOWNLOADS / "bootstrap/available-response" / f"target_draws_part_{i:02d}.csv" for i in (1, 2)]
    if not all(part.is_file() for part in parts):
        errors.append("target-level draw ledger is not split into both public parts")
    manifest = DOWNLOADS / "bootstrap/available-response/target_draws_manifest.csv"
    if not manifest.is_file():
        errors.append("target-level draw manifest is missing")
    elif all(part.is_file() for part in parts):
        with manifest.open(newline="") as handle:
            manifest_rows = list(csv.DictReader(handle))
        headers, row_counts = [], []
        for part in parts:
            with part.open(newline="") as handle:
                reader = csv.reader(handle)
                headers.append(next(reader, None))
                row_counts.append(sum(1 for _ in reader))
        declared = [int(row["data_rows"]) for row in manifest_rows]
        if len(manifest_rows) != 2 or headers[0] != headers[1] or declared != row_counts:
            errors.append("target-level draw parts do not match the declared manifest")
    for path in DOWNLOADS.rglob("*"):
        if path.is_file() and path.name in LEGACY:
            errors.append(f"retired public campaign artefact remains: {path.relative_to(ROOT)}")
    if BUNDLE.is_file():
        with ZipFile(BUNDLE) as archive:
            names = set(archive.namelist())
            for relative, data in expected.items():
                if relative not in names:
                    errors.append(f"missing campaign file in public ZIP: {relative}")
                elif archive.read(relative) != data:
                    errors.append(f"stale campaign file in public ZIP: {relative}")
            for name in names:
                if Path(name).name in LEGACY:
                    errors.append(f"retired campaign artefact in public ZIP: {name}")
    if SITE.is_dir():
        for relative, data in expected.items():
            path = SITE / relative.removeprefix("tutorial/")
            if not path.is_file():
                errors.append(f"missing campaign file in rendered site: {path.relative_to(SITE)}")
            elif path.read_bytes() != data:
                errors.append(f"stale campaign file in rendered site: {path.relative_to(SITE)}")
    return errors


def scan_bundle() -> list[str]:
    if not BUNDLE.is_file():
        return [f"missing reproduction bundle: {BUNDLE}"]
    with ZipFile(BUNDLE) as archive:
        return [error for name in archive.namelist()
                for error in (([f"bundle contains withheld raw input: {name}"] if withheld(name) else [])
                              + scan("bundle", name, archive.read(name)))]


def scan_site() -> list[str]:
    if not SITE.is_dir():
        return [f"missing rendered tutorial site: {SITE}"]
    errors: list[str] = []
    for path in SITE.rglob("*"):
        if path.is_file():
            name = path.relative_to(SITE).as_posix()
            if withheld(name) and name not in TUTORIAL_SITE_INPUTS:
                errors.append(f"rendered site contains withheld raw input: {name}")
            errors.extend(scan("rendered site", name, path.read_bytes()))
            errors.extend(scan_public_links(name, path.read_bytes()))
    return errors


def scan_tracked() -> list[str]:
    result = subprocess.run(["git", "-C", str(ROOT), "ls-files", "-z"], check=True, capture_output=True)
    return [f"Git source tree tracks withheld empirical material: {name.decode()}"
            for name in result.stdout.split(b"\0") if name and withheld(name.decode("utf-8", "surrogateescape"))]


def main() -> None:
    errors = detector_check() + campaign_sync() + scan_bundle() + scan_site() + scan_tracked()
    if errors:
        print("PUBLIC_BUNDLE_POLICY_FAIL", file=sys.stderr)
        print("\n".join(f"- {error}" for error in errors), file=sys.stderr)
        raise SystemExit(1)
    print("PUBLIC_BUNDLE_POLICY_PASS")

if __name__ == "__main__":
    main()
