---
toc: false
---

# Deferred full bootstrap campaign

This is a reviewed, unexecuted framework for the conditional bootstrap. It
uses the current source-locked 20-replicate pilot at
`analysis/results/bootstrap/pilot-20260908T063457.648164-46370` as the frozen
seed-table and hash record. Each primary shard refuses to fit if the declared
inputs no longer match that record. If a correction changes a frozen source,
the pilot must be rerun and its new manifest reviewed before this framework can
be used.

## Frozen inputs and provenance

Before any remote directory or worker is created, the launcher verifies the
runtime and two source contracts. The frozen pilot remains the lock for the
scientific inputs: R 4.6.0, `glmmTMB` 1.1.14, the retained model/data hashes,
and the seed table. The separate
`analysis/results/bootstrap/campaign-executor-lock-20260908.sha256` lock binds
the six actual campaign executors (the common utilities, both primary routes,
the paired route, shared capacity guard and launcher). R 4.6.0 and `glmmTMB` 1.1.14 come from the
frozen pilot manifest. `gllvmTMB` 0.7.1 comes from the separately retained
`analysis/results/software_versions.txt`, whose SHA-256 and parsed value are
bound by the campaign-specific
`analysis/results/bootstrap/campaign-runtime-contract-20260907.json` lock.
The current timing smoke has its own source-locked manifest and records its
timing-only boundary. It remains separate from the pilot and is not represented
as paired-concordance or interval evidence.
Every canonical shard checkpoint retains its checked runtime receipt. Resume
and both aggregators independently require that receipt to match the same
contract and source-lock receipt, so a later matching aggregator cannot conceal
a shard produced under another covariance parameterisation or executor source.
The primary aggregate also carries its R and `glmmTMB` receipt and the executor
lock digest into `glmm_provenance.csv`; the paired phase validates them before
it uses the primary target grids.

## Primary bootstrap and interval gates

The fixed design has 2,000 nominal generated data sets for each example. Every
primary and retry attempt remains in its shard ledger. At most one acceptable
fit is selected for each nominal data set. Each nominal draw also has a retained
simulator receipt: its frozen seed, response-vector SHA-256 digest, fresh B/W
variation and finite-draw covariance diagnostics. The diagnostics are not a
refit-selection rule. The canonical shard state is an atomically replaced RDS
checkpoint, including the runtime receipt; CSV ledgers are regenerated from it,
so an interrupted receipt write cannot create duplicate nominal attempts on
resume.

The aggregator independently checks the exact reconstructed seed table,
checkpoint runtime receipts and 1:2,000 non-overlapping coverage, then
recomputes eligibility from raw convergence, recorded finite-objective and
finite-gradient status, engine identity, boundary status, structural-matrix,
target-grid and simulator receipts. It rejects a missing or contradictory
attempt-health field rather than inferring it silently. It writes a fresh, immutable aggregation outcome directory
and a provenance receipt binding the selected target and simulator ledgers to
their checksums. It refuses to reuse a directory containing an earlier success
or withholding outcome.

The conditional 95% percentile intervals are written only when both examples
have at least 1,500 accepted nominal data sets and when endpoints from the
prespecified first 1,500 accepted draws agree with all accepted draws from the
completed 2,000-nominal-data-set design. Exactly 1,500 accepted refits meet the
usable-draw threshold but do not establish endpoint stability because there is
no post-checkpoint accepted draw; the aggregation then writes a withholding
record. The predeclared tolerance is 0.025 for correlations, correlation contrasts, repeatability and
communalities; covariance endpoints use five percent of the full-draw IQR,
with a floor of `1e-8`. A failure writes denominators, endpoint receipts and an
explicit withholding file, never an interval-success file.

## Paired implementation check

The paired `gllvmTMB` phase regenerates the exact first 100 data sets per
example using the same frozen seeds. Before any target comparison, it verifies
that its response-vector digest is identical to the retained `glmmTMB`
simulator receipt and checks the selected-target provenance checksum and seed
identity. It retains exactly one raw attempt, simulator receipt and paired
status row per nominal data set, including failures. Each attempt records its
engine, raw optimizer code, objective, gradient, recorded finite-status fields,
boundary status and whether a Hessian result was actually available; an
unavailable Hessian remains unknown rather than being labelled as passed. It also retains the selected `glmmTMB` target grids,
simulator receipts and provenance used by the comparison. At aggregation,
the paired phase independently reconstructs selected-fit eligibility, verifies
the response digests, validates every target grid and rebuilds the displayed
differences from the two retained grids. It does not generate a second
interval. If either example retains no validated paired target grid, the
aggregate writes a per-example withholding receipt and does not report paired
concordance as passed; any available comparison reports its retained
denominators.

## Approval-gated launch

After explicit user approval, use these commands from the repository root:

```sh
bash analysis/27_totoro_campaign.sh --dry-run
bash analysis/27_totoro_campaign.sh --approve-campaign --capacity-check \
  --remote-root=/absolute/path/to/gllvm_integration
bash analysis/27_totoro_campaign.sh --approve-campaign --launch \
  --remote-root=/absolute/path/to/gllvm_integration \
  --campaign-id=campaign-YYYYMMDD
```

## Resource safeguards

The dry run makes no network call. The launcher resolves the repository root
from the extracted bundle; if it is launched elsewhere, set `CAMPAIGN_ROOT` to
that root. The read-only capacity command and launch both require
`CAMPAIGN_TOTORO_SOCKET` to name an existing Totoro ControlMaster socket,
disable authentication fallback and refuse an absent or stale socket rather
than opening a new one. The public launcher deliberately embeds neither a
personal account name nor a socket path.
They check source/runtime locks, the literal 150-core account cap, a rounded-up
one-second sample of the account's CPU time, machine load and available memory
before creating an outcome directory. The CPU sampler tracks each PID and its
Linux start time, and withholds capacity if the observed process set changes
during the sample. The launch records that capacity receipt, worker exit
statuses and the remote Git revision. It uses 24 dog and eight
red-knot primary shards, each single-threaded with `OPENBLAS_NUM_THREADS=1`.
This gives 32 workers and a planned 40 GiB allocation plus an 8 GiB memory reserve.
During the primary phase, a one-second sampled guard records the summed
`VmRSS` of the exact direct `Rscript` worker PIDs, identified by PID and Linux
start time. Unreadable or changed process identity writes a timestamped
withholding receipt and prevents the campaign from advancing; it never sends a
signal to a stored PID. A measured sum above 40 GiB writes a breach receipt and
signals only workers whose PID and start time are revalidated immediately
before each signal; the launcher then reaps every worker and records its exit
status. This is a conservative sampled circuit breaker rather than a
cgroup-level or instantaneous memory cap. It covers the current direct-worker
design and must be upgraded if a shard later launches child processes.
Immediately before the later paired `gllvmTMB` phase, it repeats the
source/runtime and live-capacity checks for its 12 workers and appends both
receipts to the outcome. The measured pilot implies roughly 30--40 minutes of
wall time on this allocation; this remains an estimate, not a completed
campaign.
