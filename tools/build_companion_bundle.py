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
