#!/usr/bin/env python3
"""Build public companion downloads from the current available-response analysis."""
from pathlib import Path
from zipfile import ZipFile, ZIP_DEFLATED
from shutil import copy2, rmtree
import re

ROOT = Path(__file__).resolve().parents[1]
DOWNLOADS = ROOT / 'tutorial/downloads'
OUTPUT = DOWNLOADS / 'reproduction.zip'
LOCAL_PATH_SIGNATURE = re.compile(b'(?:/(?:Users|private|var/folders|Volumes|home)/|[A-Za-z]:\\\\(?:Users|home)\\\\)')
WITHHELD_PREFIXES = (('analysis', 'data'), ('data',), ('tutorial', 'downloads', 'data'))
WITHHELD_NAMES = {'dogs.csv', 'knot_data.csv', 'marginal_residuals.csv',
                  'dog_norm_ranks_no_identifiers.csv'}
CHARR_WORKBOOK = Path('tutorial/data/arctic-charr-original.xlsx')


def withheld(relative: Path) -> bool:
    if relative == CHARR_WORKBOOK:
        return False
    return (any(relative.parts[:len(prefix)] == prefix for prefix in WITHHELD_PREFIXES)
            or relative.name in WITHHELD_NAMES
            or relative.suffix.lower() in {'.rds', '.xlsx', '.xls', '.pyc', '.zip'})


def public(path: Path) -> None:
    if LOCAL_PATH_SIGNATURE.search(path.read_bytes()):
        raise RuntimeError(f'Local absolute path in public file: {path.relative_to(ROOT)}')


def copy(source: Path, target: Path) -> None:
    if not source.is_file():
        raise RuntimeError(f'Missing required public source: {source.relative_to(ROOT)}')
    target.parent.mkdir(parents=True, exist_ok=True)
    copy2(source, target)


DOWNLOADS.mkdir(parents=True, exist_ok=True)
# Generated download artefacts from the retired 387-period campaign must not
# remain beside the current analysis. Source-history remains in Git; this
# public directory is a reader-facing current record.
for path in DOWNLOADS.glob('*charr*'):
    if path.is_file() and path.name != 'charr-nine-data-audit.csv':
        path.unlink()
# Remove top-level copies of the retired campaign too: Quarto and the ZIP see
# every file below downloads/, not merely the linked nested record.
for name in ('22_gllvm_refit_timing_smoke.R', '23_campaign_common.R',
             '24_glmm_campaign_shard.R', '25_aggregate_glmm_campaign.R',
             '26_gllvm_paired_concordance.R', '27_totoro_campaign.sh',
             '29_release_interval_tables.R'):
    target = DOWNLOADS / name
    if target.exists():
        target.unlink()
for name in ('bootstrap/intervals',
             'bootstrap/pilot-20260908T063457.648164-46370',
             'bootstrap/gllvm_timing_smoke-20260908T064527.700833-63323'):
    target = DOWNLOADS / name
    if target.exists():
        rmtree(target)
for name in ('campaign-executor-lock-20260907.sha256',
             'campaign-runtime-contract-20260907.json',
             'endpoint_stability.csv', 'SUPERSEDED.md', 'MEMORY-OBSERVATION.md',
             'memory-wrapper-time-unsandboxed.txt'):
    target = DOWNLOADS / 'bootstrap' / name
    if target.exists():
        target.unlink()

# Current point-analysis scripts and derived outputs, excluding raw data and
# campaign directories (the latter are copied below with an explicit name).
# The public empirical record now has red knots and dogs only. Arctic charr
# was removed from the tutorial and is therefore not copied into downloads.
for source in list((ROOT / 'analysis').glob('*.R')) + [ROOT / 'analysis/SPEC.md']:
    if 'charr' not in source.name.lower() and source.name not in {
        '22_gllvm_refit_timing_smoke.R', '23_campaign_common.R',
        '24_glmm_campaign_shard.R', '25_aggregate_glmm_campaign.R',
        '26_gllvm_paired_concordance.R', '27_totoro_campaign.sh', '29_release_interval_tables.R'}:
        copy(source, DOWNLOADS / source.name)
for source in (ROOT / 'analysis/results').iterdir():
    if (source.is_file() and source.suffix.lower() in {'.csv', '.json', '.md', '.txt', '.png', '.pdf'}
            and 'charr' not in source.name.lower()):
        copy(source, DOWNLOADS / source.name)
for source in (ROOT / 'tutorial/figures').glob('*.R'):
    copy(source, DOWNLOADS / source.name)
for source in (ROOT / 'tutorial/make-marginal-diagnostics.R', ROOT / 'tools/render_teaching_diagram.R'):
    copy(source, DOWNLOADS / source.name)

# The full dog-suite lesson is an exploratory rank and observation-model
# exercise. Publish only its scripts and aggregate tables; never copy the
# restricted dog rows or fitted objects into the downloadable site.
dogs14_scripts = (
    'SPEC.md', 'RESULTS.md', 'audit_data.R', 'compare_rank_summaries.R',
    'export_aggregate_results.R', 'export_gllvm_point_checks.R',
    'export_selected_matrices.R', 'fit_candidate.R', 'gllvm_point_check.R',
    'observation_diagnostics.R', 'refine_candidate.R', 'run_gllvm_check.py',
    'run_grid.py', 'run_refinement.py', 'run_sensitivity.py', 'run_smoke.py',
    'sensitivity_11.R', 'summarise_grid.R', 'test_grid.R',
    'test_public_privacy.R', 'test_selected_ordination_export.R',
    'test_ordination_public_assets.py', 'ORDINATION-README.md',
)
dogs14_results = (
    'source_manifest.csv', 'score_audit.csv', 'score_by_year.csv',
    'rank_grid_refined.csv', 'refinement_attempts.csv',
    'rank_change_summary.csv', 'rank_trait_indices.csv',
    'rank_pairwise_comparison.csv', 'observation_screen_summary.csv',
    'trait_residual_screen.csv',
    'suite11_change_summary.csv', 'suite11_trait_indices.csv',
    'suite11_pairwise_comparison.csv', 'model_canonical_loadings.csv',
    'ordination_shared_covariance_matrices.csv', 'ordination_source_manifest.csv',
    'model_correlation_matrices.csv', 'model_covariance_matrices.csv',
    'model_trait_indices.csv', 'gllvm_point_checks.csv',
    'selected_fixed_effects.csv',
)
dogs14_downloads = DOWNLOADS / 'dogs14'
for name in dogs14_scripts:
    copy(ROOT / 'analysis/dogs14' / name, dogs14_downloads / name)
for name in dogs14_results:
    source = ROOT / 'analysis/dogs14/results' / name
    copy(source, dogs14_downloads / name)
    # RESULTS.md uses links relative to its original location in the analysis
    # directory. Mirror the tables below results/ so the downloaded record
    # keeps those links functional too.
    copy(source, dogs14_downloads / 'results' / name)

# Replace historically copied scripts with the scripts that generated the
# available-response result. This makes copy/paste teaching code agree with
# the displayed 464-period figures and tables.
bootstrap = DOWNLOADS / 'bootstrap'
bootstrap.mkdir(parents=True, exist_ok=True)
for old in ('22_gllvm_refit_timing_smoke.R', '23_campaign_common.R',
            '24_glmm_campaign_shard.R', '25_aggregate_glmm_campaign.R',
            '26_gllvm_paired_concordance.R', '27_totoro_campaign.sh',
            '29_release_interval_tables.R'):
    path = bootstrap / old
    if path.exists():
        path.unlink()
for source in (ROOT / 'analysis/bootstrap_helpers.R',
               ROOT / 'analysis/21_bootstrap_uncertainty.R',
               ROOT / 'analysis/35_totoro_available_response_campaign.sh',
               ROOT / 'analysis/36_aggregate_available_response_campaign.R',
               ROOT / 'analysis/tests/test_bootstrap_helpers.R',
               ROOT / 'analysis/tests/test_red_knots_available_response.R'):
    copy(source, bootstrap / source.name)
# These two Markdown records already live at their public destination.

campaign = ROOT / 'analysis/results/bootstrap/campaign-available-response-20260921-final'
receipt = bootstrap / 'available-response'
if receipt.exists():
    rmtree(receipt)
for source in campaign.glob('*.csv'):
    copy(source, receipt / source.name)
# Dogs were not reanalysed in this red-knot revision. Keep its existing
# intervals separate and labelled as dog-only, so they cannot be mistaken for
# the available-response red-knot campaign.
dog_source = ROOT / 'analysis/results/bootstrap/campaign-20260908-r45-deadfix/intervals'
dog_target = bootstrap / 'dogs-legacy'
if dog_target.exists():
    rmtree(dog_target)
for source in (dog_source / 'dogs_correlation_intervals.csv', dog_source / 'dogs_trait_intervals.csv'):
    copy(source, dog_target / source.name)

for run_name in ('pilot-20260921T183822.819668-9954', 'smoke-20260921T182822.854237-98388'):
    run = ROOT / 'analysis/results/bootstrap' / run_name
    target = bootstrap / run_name
    if target.exists():
        rmtree(target)
    for source in run.glob('*.csv'):
        copy(source, target / source.name)
    copy(run / 'manifest.json', target / 'manifest.json')

# Bundle the present teaching/analysis record, excluding private empirical
# inputs, cached fits and superseded bootstrap campaigns.
def include(path: Path) -> bool:
    rel = path.relative_to(ROOT)
    if ('charr' in path.name.lower() and rel.parts[0] != 'tutorial') or path.name in {
        '22_gllvm_refit_timing_smoke.R', '23_campaign_common.R',
        '24_glmm_campaign_shard.R', '25_aggregate_glmm_campaign.R',
        '26_gllvm_paired_concordance.R', '27_totoro_campaign.sh', '29_release_interval_tables.R'}:
        return False
    if withheld(rel) or any(part in {'MS', 'cache', '_site', '.quarto', '__pycache__'} for part in rel.parts):
        return False
    if rel.parts[:3] == ('analysis', 'results', 'bootstrap'):
        allowed = {'campaign-available-response-20260921-final',
                   'pilot-20260921T183822.819668-9954',
                   'smoke-20260921T182822.854237-98388'}
        return len(rel.parts) >= 4 and rel.parts[3] in allowed
    return True

files = [ROOT / 'README.md']
for directory in ('analysis', 'tutorial', 'tools'):
    files.extend(path for path in (ROOT / directory).rglob('*') if path.is_file() and include(path))
with ZipFile(OUTPUT, 'w', compression=ZIP_DEFLATED) as archive:
    for source in sorted(set(files)):
        rel = source.relative_to(ROOT)
        public(source)
        archive.write(source, rel.as_posix())
with ZipFile(OUTPUT) as archive:
    if archive.testzip() is not None:
        raise RuntimeError('Corrupt reproducibility ZIP')
    names = archive.namelist()
    assert 'analysis/01_freeze_data.R' in names
    assert 'analysis/36_aggregate_available_response_campaign.R' in names
    assert not any(name.startswith('MS/') or '/cache/' in name or withheld(Path(name)) for name in names)
    assert all(f'analysis/dogs14/{name}' in names for name in dogs14_scripts)
    assert all(f'analysis/dogs14/results/{name}' in names for name in dogs14_results)
print(f'BUNDLE_PASS: {len(files)} files; tutorial inputs and public analysis records')
