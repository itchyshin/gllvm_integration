#!/usr/bin/env python3
"""Reject withheld empirical inputs and local machine paths in public outputs.

Run after rebuilding ``tutorial/downloads/reproduction.zip`` and rendering the
Quarto site.  The policy is intentionally based on public output paths, rather
than the local source tree: authorised local inputs may remain available for
private analysis while the public tutorial explains how readers can obtain
their own authorised copy.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path
from zipfile import ZipFile


ROOT = Path(__file__).resolve().parents[1]
BUNDLE = ROOT / "tutorial" / "downloads" / "reproduction.zip"
SITE = ROOT / "tutorial" / "_site"

# These locations are raw empirical inputs whose redistribution terms have not
# been verified for this public release.  Derived result tables remain public.
WITHHELD_PREFIXES = (
    "analysis/data/",
    "data/",
    "tutorial/downloads/data/",
)
WITHHELD_SUFFIXES = (".xlsx", ".xls")
WITHHELD_BASENAMES = {"dogs.csv", "knot_data.csv"}
WITHHELD_DERIVED_BASENAMES = {"marginal_residuals.csv"}
WITHHELD_DERIVED_PREFIXES = (
    "marginal-qq", "marginal-residuals", "red-knot-input-preview",
    "charr-input-preview", "house-sparrow-latencies",
)

# Detect personal/workstation paths, not portable relative paths in documented
# code. Platform-specific temporary directories are prohibited as well; a
# public script should use ``tempdir()`` rather than assume a macOS layout.
LOCAL_PATH = re.compile(
    b"(?:/(?:Users|private|var/folders|Volumes|home)/|[A-Za-z]:\\\\(?:Users|home)\\\\)"
)


def is_withheld_name(name: str) -> bool:
    posix = name.replace("\\", "/")
    path = Path(posix)
    return (
        posix.startswith(WITHHELD_PREFIXES)
        or path.suffix.lower() in WITHHELD_SUFFIXES
        or path.name in WITHHELD_BASENAMES
        or path.name in WITHHELD_DERIVED_BASENAMES
        or path.name.startswith(WITHHELD_DERIVED_PREFIXES)
    )


def scan_asset(label: str, name: str, data: bytes) -> list[str]:
    """Scan every public asset because PDF/PNG metadata can carry local paths."""
    if LOCAL_PATH.search(data):
        return [f"{label} contains a local absolute-path signature: {name}"]
    return []


def scan_public_links(name: str, data: bytes) -> list[str]:
    """Reject direct links to withheld paths even if a render omitted the file."""
    if Path(name).suffix.lower() != ".html":
        return []
    if re.search(
        rb"(?:href|src)=[\"'][^\"']*(?:downloads/data/|marginal_residuals\.csv|marginal-(?:qq|residuals)[^\"']*\.(?:csv|pdf|png)|(?:red-knot-input-preview|charr-input-preview|house-sparrow-latencies)\.(?:pdf|png))",
        data,
    ):
        return [f"rendered site links directly to withheld empirical material: {name}"]
    return []


def check_signature_detector() -> list[str]:
    """Keep the Unix and Windows path protections executable, not aspirational."""
    unix_fixture = b"/" + b"Users" + b"/reader/example.csv"
    windows_fixture = b"C:" + b"\\" + b"Users" + b"\\reader\\example.csv"
    if not LOCAL_PATH.search(unix_fixture) or not LOCAL_PATH.search(windows_fixture):
        return ["local absolute-path detector does not recognise both Unix and Windows signatures"]
    return []


def scan_bundle() -> list[str]:
    if not BUNDLE.is_file():
        return [f"missing reproduction bundle: {BUNDLE}"]
    errors: list[str] = []
    with ZipFile(BUNDLE) as archive:
        for name in archive.namelist():
            if is_withheld_name(name):
                errors.append(f"bundle contains withheld raw input: {name}")
            errors.extend(scan_asset("bundle", name, archive.read(name)))
    return errors


def scan_site() -> list[str]:
    if not SITE.is_dir():
        return [f"missing rendered tutorial site: {SITE}"]
    errors: list[str] = []
    for path in SITE.rglob("*"):
        if not path.is_file():
            continue
        name = path.relative_to(SITE).as_posix()
        if is_withheld_name(name):
            errors.append(f"rendered site contains withheld raw input: {name}")
        errors.extend(scan_asset("rendered site", name, path.read_bytes()))
        errors.extend(scan_public_links(name, path.read_bytes()))
    return errors


def main() -> None:
    errors = [*check_signature_detector(), *scan_bundle(), *scan_site()]
    if errors:
        print("PUBLIC_BUNDLE_POLICY_FAIL", file=sys.stderr)
        print("\n".join(f"- {error}" for error in errors), file=sys.stderr)
        raise SystemExit(1)
    print("PUBLIC_BUNDLE_POLICY_PASS")


if __name__ == "__main__":
    main()
