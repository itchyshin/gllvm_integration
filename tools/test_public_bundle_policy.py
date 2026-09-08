#!/usr/bin/env python3
"""Reject withheld empirical inputs and local machine paths in public delivery.

Run after rebuilding ``tutorial/downloads/reproduction.zip`` and rendering the
Quarto site.  It also reads the Git index, because an excluded Quarto resource
would still be downloadable from a public repository if it remained tracked.
Authorised local inputs may remain available for private analysis while the
public tutorial explains how readers can obtain their own authorised copy.
"""

from __future__ import annotations

import re
import subprocess
import sys
from pathlib import Path
from zipfile import ZipFile


ROOT = Path(__file__).resolve().parents[1]
BUNDLE = ROOT / "tutorial" / "downloads" / "reproduction.zip"
SITE = ROOT / "tutorial" / "_site"
DOWNLOADS = ROOT / "tutorial" / "downloads"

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

# The public tutorial may teach a reusable server workflow, but it must not
# publish a personal SSH ControlMaster identity/path. Generic host aliases and
# environment-variable configuration remain acceptable.
PRIVATE_CONTROLMASTER = re.compile(b"c" + b"m-" + rb"[^\s@]+" + b"@" + rb"[^\s]+")
CURRENT_PILOT = "pilot-20260908T063457.648164-46370"
CURRENT_TIMING = "gllvm_timing_smoke-20260908T064527.700833-63323"
CURRENT_EXECUTOR_LOCK = "campaign-executor-lock-20260908.sha256"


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
    if PRIVATE_CONTROLMASTER.search(data):
        return [f"{label} contains a personal ControlMaster signature: {name}"]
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
    controlmaster_fixture = b"c" + b"m-" + b"reader" + b"@" + b"host.example:22"
    if not LOCAL_PATH.search(unix_fixture) or not LOCAL_PATH.search(windows_fixture):
        return ["local absolute-path detector does not recognise both Unix and Windows signatures"]
    if not PRIVATE_CONTROLMASTER.search(controlmaster_fixture):
        return ["personal ControlMaster detector does not recognise a socket identity"]
    return []


def check_campaign_download_sync() -> list[str]:
    """Ensure every served copy of reviewed campaign code is current.

    The nested ``bootstrap/`` record is linked from the lesson, while the
    top-level chronological copies also enter Quarto resources and the public
    ZIP.  A byte comparison prevents a safe launcher from being accompanied by
    a stale executable under another public path.
    """
    errors: list[str] = []
    executors = (
        "23_campaign_common.R",
        "24_glmm_campaign_shard.R",
        "25_aggregate_glmm_campaign.R",
        "26_gllvm_paired_concordance.R",
        "campaign_capacity_common.sh",
        "27_totoro_campaign.sh",
    )
    expected_public: dict[str, bytes] = {}
    for name in executors:
        source = ROOT / "analysis" / name
        for public in (DOWNLOADS / name, DOWNLOADS / "bootstrap" / name):
            relative = public.relative_to(ROOT).as_posix()
            expected_public[relative] = source.read_bytes()
            if not public.is_file():
                errors.append(f"missing public campaign executable: {public.relative_to(ROOT)}")
            elif public.read_bytes() != source.read_bytes():
                errors.append(f"stale public campaign executable: {public.relative_to(ROOT)}")
    for name in ("bootstrap_helpers.R", "21_bootstrap_uncertainty.R", "22_gllvm_refit_timing_smoke.R"):
        source = ROOT / "analysis" / name
        public = DOWNLOADS / "bootstrap" / name
        expected_public[public.relative_to(ROOT).as_posix()] = source.read_bytes()
        if not public.is_file() or public.read_bytes() != source.read_bytes():
            errors.append(f"stale public bootstrap source: {public.relative_to(ROOT)}")
    for source in (
        ROOT / "analysis" / "BOOTSTRAP.md",
        ROOT / "analysis" / "BOOTSTRAP-CAMPAIGN.md",
        ROOT / "analysis" / "results" / "bootstrap" / CURRENT_EXECUTOR_LOCK,
        ROOT / "analysis" / "results" / "bootstrap" / "campaign-runtime-contract-20260907.json",
    ):
        public = DOWNLOADS / "bootstrap" / source.name
        expected_public[public.relative_to(ROOT).as_posix()] = source.read_bytes()
        if not public.is_file() or public.read_bytes() != source.read_bytes():
            errors.append(f"stale public bootstrap record: {public.relative_to(ROOT)}")
    legacy_lock = DOWNLOADS / "bootstrap" / "campaign-executor-lock-20260907.sha256"
    if legacy_lock.exists():
        errors.append(f"superseded public executor lock remains served: {legacy_lock.relative_to(ROOT)}")
    for source in sorted((ROOT / "analysis" / "tests").glob("test_*.R")):
        for public in (DOWNLOADS / "bootstrap" / source.name, DOWNLOADS / "bootstrap" / "tests" / source.name):
            expected_public[public.relative_to(ROOT).as_posix()] = source.read_bytes()
            if not public.is_file() or public.read_bytes() != source.read_bytes():
                errors.append(f"stale public bootstrap regression test: {public.relative_to(ROOT)}")
    for receipt in (CURRENT_PILOT, CURRENT_TIMING):
        source_dir = ROOT / "analysis" / "results" / "bootstrap" / receipt
        public_dir = DOWNLOADS / "bootstrap" / receipt
        if not source_dir.is_dir():
            errors.append(f"missing retained current receipt: {source_dir.relative_to(ROOT)}")
            continue
        for source in source_dir.iterdir():
            if not source.is_file() or source.suffix.lower() not in {".csv", ".json"}:
                continue
            public = public_dir / source.name
            expected_public[public.relative_to(ROOT).as_posix()] = source.read_bytes()
            if not public.is_file() or public.read_bytes() != source.read_bytes():
                errors.append(f"stale public current receipt: {public.relative_to(ROOT)}")

    # The generated ZIP and rendered site are public delivery paths too.  The
    # byte checks ensure that a caller cannot rebuild one public form while
    # silently serving a previous launcher from another.
    if BUNDLE.is_file():
        with ZipFile(BUNDLE) as archive:
            for relative, expected in expected_public.items():
                try:
                    actual = archive.read(relative)
                except KeyError:
                    errors.append(f"missing campaign file in public ZIP: {relative}")
                else:
                    if actual != expected:
                        errors.append(f"stale campaign file in public ZIP: {relative}")
    if SITE.is_dir():
        for relative, expected in expected_public.items():
            site_relative = relative.removeprefix("tutorial/")
            public = SITE / site_relative
            if not public.is_file():
                errors.append(f"missing campaign file in rendered site: {site_relative}")
            elif public.read_bytes() != expected:
                errors.append(f"stale campaign file in rendered site: {site_relative}")
    return errors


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


def scan_tracked_source() -> list[str]:
    """Reject withheld material that would be exposed by the Git source tree.

    The local working tree deliberately retains authorised inputs for private
    reruns.  ``git ls-files`` is therefore the relevant boundary: ignored local
    files are permitted, whereas tracked files can be browsed or downloaded by
    repository readers independently of Quarto's resource filters.
    """
    try:
        result = subprocess.run(
            ["git", "-C", str(ROOT), "ls-files", "-z"],
            check=True,
            capture_output=True,
        )
    except (OSError, subprocess.CalledProcessError) as exc:
        return [f"could not inspect Git-tracked source files: {exc}"]

    errors: list[str] = []
    for raw_name in result.stdout.split(b"\0"):
        if not raw_name:
            continue
        name = raw_name.decode("utf-8", errors="surrogateescape")
        if is_withheld_name(name):
            errors.append(f"Git source tree tracks withheld empirical material: {name}")
    return errors


def main() -> None:
    errors = [
        *check_signature_detector(),
        *check_campaign_download_sync(),
        *scan_bundle(),
        *scan_site(),
        *scan_tracked_source(),
    ]
    if errors:
        print("PUBLIC_BUNDLE_POLICY_FAIL", file=sys.stderr)
        print("\n".join(f"- {error}" for error in errors), file=sys.stderr)
        raise SystemExit(1)
    print("PUBLIC_BUNDLE_POLICY_PASS")


if __name__ == "__main__":
    main()
