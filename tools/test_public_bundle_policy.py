#!/usr/bin/env python3
"""Reject raw inputs, stale campaign artefacts and private paths in public delivery."""
from __future__ import annotations

import re
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile

from build_companion_bundle import bundle_paths, download_paths

ROOT = Path(__file__).resolve().parents[1]
BUNDLE = ROOT / "tutorial" / "downloads" / "reproduction.zip"
SITE = ROOT / "tutorial" / "_site"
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


def delivery_sync() -> list[str]:
    errors = []
    if BUNDLE.is_file():
        expected = {path.relative_to(ROOT).as_posix(): path for path in bundle_paths()}
        with ZipFile(BUNDLE) as archive:
            actual = set(archive.namelist())
            for name in sorted(actual - expected.keys()):
                errors.append(f"extra file in public ZIP: {name}")
            for name, source in expected.items():
                if name not in actual or archive.read(name) != source.read_bytes():
                    errors.append(f"missing or changed file in public ZIP: {name}")
    if SITE.is_dir():
        expected = {path.relative_to(ROOT / "tutorial").as_posix(): path for path in download_paths()}
        expected["downloads/reproduction.zip"] = BUNDLE
        actual = {path.relative_to(SITE).as_posix() for path in (SITE / "downloads").rglob("*")
                  if path.is_file()}
        for name in sorted(actual - expected.keys()):
            errors.append(f"extra file among site downloads: {name}")
        for name, source in expected.items():
            if name not in actual or (SITE / name).read_bytes() != source.read_bytes():
                errors.append(f"missing or changed site download: {name}")
        for basename in ("dogs.html", "dogs-fourteen.html"):
            if (SITE / basename).exists():
                errors.append(f"superseded lesson in rendered site: {basename}")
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
    errors = detector_check() + delivery_sync() + scan_bundle() + scan_site() + scan_tracked()
    if errors:
        print("PUBLIC_BUNDLE_POLICY_FAIL", file=sys.stderr)
        print("\n".join(f"- {error}" for error in errors), file=sys.stderr)
        raise SystemExit(1)
    print("PUBLIC_BUNDLE_POLICY_PASS")

if __name__ == "__main__":
    main()
