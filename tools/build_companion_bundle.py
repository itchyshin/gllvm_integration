#!/usr/bin/env python3
"""Build the local reproducibility download; deliberately excludes manuscript/cache."""
from pathlib import Path
from zipfile import ZipFile, ZIP_DEFLATED
from shutil import copy2
ROOT = Path(__file__).resolve().parents[1]
output = ROOT / 'tutorial/downloads/reproduction.zip'

# A reader rerun must refresh the files the pages actually display. Keep this
# explicit allowlist separate from manuscript sources and fitted-object caches.
downloads = output.parent
downloads.mkdir(parents=True, exist_ok=True)
sources = list((ROOT / 'analysis').glob('*.R')) + [ROOT / 'analysis/SPEC.md']
sources += [p for p in (ROOT / 'analysis/results').iterdir()
            if p.is_file() and p.suffix.lower() in {'.csv', '.json', '.md', '.txt', '.png', '.pdf'}]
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
        if path.suffix.lower() in ('.rds', '.pyc', '.zip'):
            continue
        files.append(path)
files += [ROOT / p for p in (
    'README.md', 'data/bird/knot_data.csv',
    'data/bird/RedKnotData_ReadMe_20260306.txt', 'data/fish/Data.xlsx',
    'data/fish/README.md',
    'data/Prospective Datasets/House Sparrows 2023/1-s2.0-S0376635723000955-mmc1.xlsx')]
with ZipFile(output, 'w', compression=ZIP_DEFLATED) as archive:
    for path in sorted(set(files)):
        name = path.relative_to(ROOT).as_posix()
        assert not name.startswith('MS/')
        archive.write(path, name)
with ZipFile(output) as archive:
    assert archive.testzip() is None
    assert 'analysis/run_all.R' in archive.namelist()
    assert 'analysis/16_dogs_glmm_dispersion.R' in archive.namelist()
    assert not any(n.startswith('MS/') or '/cache/' in n for n in archive.namelist())
print(f'BUNDLE_PASS: {len(files)} source/output files; no manuscript or fitted-object cache')
