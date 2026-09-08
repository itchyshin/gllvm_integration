#!/usr/bin/env python3
"""Build the public reproducibility download without unverified raw inputs."""
from pathlib import Path
from zipfile import ZipFile, ZIP_DEFLATED
from shutil import copy2
import re

ROOT = Path(__file__).resolve().parents[1]
output = ROOT / 'tutorial/downloads/reproduction.zip'

# The public tutorial can publish code, derived result tables and figures while
# the redistribution terms for its empirical input files are checked.  The
# local analysis retains those inputs at their documented relative paths.
WITHHELD_INPUT_PREFIXES = (
    ('analysis', 'data'),
    ('data',),
    ('tutorial', 'downloads', 'data'),
)
WITHHELD_INPUT_SUFFIXES = {'.xls', '.xlsx'}
WITHHELD_INPUT_BASENAMES = {'dogs.csv', 'knot_data.csv'}
WITHHELD_DERIVED_BASENAMES = {'marginal_residuals.csv'}
WITHHELD_DERIVED_PREFIXES = (
    'marginal-qq', 'marginal-residuals', 'red-knot-input-preview',
    'charr-input-preview', 'house-sparrow-latencies',
)
LOCAL_PATH_SIGNATURE = re.compile(
    b'(?:/(?:Users|private|var/folders|Volumes|home)/|[A-Za-z]:\\\\(?:Users|home)\\\\)'
)


def is_withheld_input(relative: Path) -> bool:
    """Return whether a path is a raw empirical input, not a derived output."""
    parts = relative.parts
    return (
        any(parts[:len(prefix)] == prefix for prefix in WITHHELD_INPUT_PREFIXES)
        or relative.suffix.lower() in WITHHELD_INPUT_SUFFIXES
        or relative.name in WITHHELD_INPUT_BASENAMES
        or relative.name in WITHHELD_DERIVED_BASENAMES
        or relative.name.startswith(WITHHELD_DERIVED_PREFIXES)
    )


def assert_public_content(path: Path, relative: Path) -> None:
    """Fail closed if any included asset exposes a local absolute path."""
    if LOCAL_PATH_SIGNATURE.search(path.read_bytes()):
        raise RuntimeError(f'Public bundle source contains a local absolute-path signature: {relative.as_posix()}')

# A reader rerun must refresh the files the pages actually display.  Raw input
# files are deliberately absent: see tutorial/downloads/DATA-AVAILABILITY.md.
downloads = output.parent
downloads.mkdir(parents=True, exist_ok=True)
sources = list((ROOT / 'analysis').glob('*.R')) + [ROOT / 'analysis/SPEC.md']
sources += [p for p in (ROOT / 'analysis/results').iterdir()
            if p.is_file() and p.suffix.lower() in {'.csv', '.json', '.md', '.txt', '.png', '.pdf'}
            and not is_withheld_input(p.relative_to(ROOT))]
sources += list((ROOT / 'tutorial/figures').glob('*.R'))
sources += [ROOT / 'tutorial/make-marginal-diagnostics.R', ROOT / 'tools/render_teaching_diagram.R']
for source in sources:
    copy2(source, downloads / source.name)
# The chronological top-level download set also serves the campaign launcher.
# Keep this copy synchronized with the nested record below: it is included in
# the public ZIP and Quarto resources even though the lesson links the nested
# version directly.
for source in (
    ROOT / 'analysis/campaign_capacity_common.sh',
    ROOT / 'analysis/27_totoro_campaign.sh',
):
    copy2(source, downloads / source.name)

# The Downloads lesson links a compact, nested bootstrap record.  Keep every
# linked executable source and regression test synchronized from analysis so
# readers never receive an older covariance extractor than the one reviewed
# against the retained result artifacts.
bootstrap_downloads = downloads / 'bootstrap'
bootstrap_downloads.mkdir(parents=True, exist_ok=True)
legacy_executor_lock = bootstrap_downloads / 'campaign-executor-lock-20260907.sha256'
if legacy_executor_lock.exists():
    legacy_executor_lock.unlink()
bootstrap_sources = [
    ROOT / 'analysis/bootstrap_helpers.R',
    ROOT / 'analysis/21_bootstrap_uncertainty.R',
    ROOT / 'analysis/22_gllvm_refit_timing_smoke.R',
    ROOT / 'analysis/23_campaign_common.R',
    ROOT / 'analysis/24_glmm_campaign_shard.R',
    ROOT / 'analysis/25_aggregate_glmm_campaign.R',
    ROOT / 'analysis/26_gllvm_paired_concordance.R',
    ROOT / 'analysis/29_release_interval_tables.R',
    ROOT / 'analysis/campaign_capacity_common.sh',
    ROOT / 'analysis/27_totoro_campaign.sh',
]
for source in bootstrap_sources:
    copy2(source, bootstrap_downloads / source.name)
for source in (ROOT / 'analysis/BOOTSTRAP.md', ROOT / 'analysis/BOOTSTRAP-CAMPAIGN.md'):
    copy2(source, bootstrap_downloads / source.name)
for source in (
    ROOT / 'analysis/results/bootstrap/campaign-executor-lock-20260908.sha256',
    ROOT / 'analysis/results/bootstrap/campaign-runtime-contract-20260907.json',
):
    copy2(source, bootstrap_downloads / source.name)
for source in (ROOT / 'analysis/tests').glob('test_*.R'):
    copy2(source, bootstrap_downloads / source.name)
    test_target = bootstrap_downloads / 'tests'
    test_target.mkdir(parents=True, exist_ok=True)
    copy2(source, test_target / source.name)
rss_guard_test = ROOT / 'analysis/tests/test_campaign_rss_guard.sh'
if not rss_guard_test.is_file():
    raise RuntimeError(f'Missing campaign RSS guard regression: {rss_guard_test}')
copy2(rss_guard_test, bootstrap_downloads / rss_guard_test.name)
test_target = bootstrap_downloads / 'tests'
test_target.mkdir(parents=True, exist_ok=True)
copy2(rss_guard_test, test_target / rss_guard_test.name)

# This is the only pilot that the current campaign utility accepts.  Copy its
# retained public receipts at the same path the Downloads lesson cites.
current_pilot = ROOT / 'analysis/results/bootstrap/pilot-20260908T063457.648164-46370'
if not current_pilot.is_dir():
    raise RuntimeError(f'Missing current retained bootstrap pilot: {current_pilot}')
pilot_target = bootstrap_downloads / current_pilot.name
pilot_target.mkdir(parents=True, exist_ok=True)
for source in current_pilot.iterdir():
    if source.is_file() and source.suffix.lower() in {'.csv', '.json'}:
        copy2(source, pilot_target / source.name)
current_timing = ROOT / 'analysis/results/bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323'
if not current_timing.is_dir():
    raise RuntimeError(f'Missing current retained gllvmTMB timing receipt: {current_timing}')
timing_target = bootstrap_downloads / current_timing.name
timing_target.mkdir(parents=True, exist_ok=True)
for source in current_timing.iterdir():
    if source.is_file() and source.suffix.lower() in {'.csv', '.json'}:
        copy2(source, timing_target / source.name)

# The completed primary campaign's public surface contains only aggregate
# interval summaries and endpoint diagnostics, never generated responses or
# row-level empirical data.  Keep this small evidence ledger synchronized with
# the tutorial links.
completed_campaign = ROOT / 'analysis/results/bootstrap/campaign-20260908-r45-deadfix'
if not completed_campaign.is_dir():
    raise RuntimeError(f'Missing completed primary bootstrap campaign: {completed_campaign}')
copy2(completed_campaign / 'endpoint_stability.csv', bootstrap_downloads / 'endpoint_stability.csv')
interval_source = completed_campaign / 'intervals'
interval_target = bootstrap_downloads / 'intervals'
interval_target.mkdir(parents=True, exist_ok=True)
for source in interval_source.glob('*.csv'):
    copy2(source, interval_target / source.name)
copy2(interval_source / 'README.txt', interval_target / 'README.txt')
for source in (
    ROOT / 'analysis/results/bootstrap/SUPERSEDED.md',
    ROOT / 'analysis/results/bootstrap/MEMORY-OBSERVATION.md',
    ROOT / 'analysis/results/bootstrap/memory-wrapper-time-unsandboxed.txt',
):
    copy2(source, bootstrap_downloads / source.name)

files = []
for folder in ('analysis', 'tutorial', 'tools'):
    for path in (ROOT / folder).rglob('*'):
        if not path.is_file() or path == output:
            continue
        relative = path.relative_to(ROOT)
        if any(part in ('cache', '_site', '.quarto', '__pycache__') for part in relative.parts):
            continue
        if is_withheld_input(relative):
            continue
        if path.suffix.lower() in ('.rds', '.pyc', '.zip'):
            continue
        files.append(path)
files += [ROOT / 'README.md']
with ZipFile(output, 'w', compression=ZIP_DEFLATED) as archive:
    for path in sorted(set(files)):
        name = path.relative_to(ROOT).as_posix()
        assert not name.startswith('MS/')
        if is_withheld_input(path.relative_to(ROOT)):
            raise RuntimeError(f'Refusing to archive withheld raw input: {name}')
        assert_public_content(path, path.relative_to(ROOT))
        archive.write(path, name)
with ZipFile(output) as archive:
    assert archive.testzip() is None
    assert 'analysis/run_all.R' in archive.namelist()
    assert 'analysis/16_dogs_glmm_dispersion.R' in archive.namelist()
    assert not any(n.startswith('MS/') or '/cache/' in n or is_withheld_input(Path(n)) for n in archive.namelist())
print(f'BUNDLE_PASS: {len(files)} source/output files; no manuscript or fitted-object cache')
