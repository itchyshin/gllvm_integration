# Conditional-uncertainty preparation

## 1. Scope

This record covers preparation and independent checking of a conditional
parametric-bootstrap campaign for the four-trait red-knot and dog examples. It
does not report bootstrap intervals, coverage, a simulation study, or a
completed remote campaign.

## 2. Frozen target

The retained pilot at
`analysis/results/bootstrap/pilot-20260907T224453.047000-20884/` fixes the
rows, trait order, Gaussian mean models, rank-one-plus-diagonal B/W covariance
structure, seeds, point-fit hashes and target definitions. The campaign targets
total B/W covariance and correlation, repeatability, B/W communality, and
within-replicate B-minus-W correlation contrasts.

The campaign additionally fixes its executable runtime before fitting. R 4.6.0
and `glmmTMB` 1.1.14 are read from the frozen pilot manifest. `gllvmTMB` 0.7.1
is read from the separately retained `analysis/results/software_versions.txt`,
whose SHA-256 and parsed version are bound by the campaign-specific
`analysis/results/bootstrap/campaign-runtime-contract-20260907.json` lock.
The paired timing smoke did not create a software manifest. The remote launcher
refuses a mismatch before it creates output or workers; each shard checkpoint
records the checked versions, and resume and aggregation independently require
the same receipt. The primary aggregate transfers its checked R and `glmmTMB`
versions with the target-grid provenance; the paired phase rejects a tampered
or incompatible primary runtime before it refits a data set.

The campaign now also has an executor-specific SHA-256 lock at
`analysis/results/bootstrap/campaign-executor-lock-20260907.sha256`. It covers
the common utilities, both primary components, the paired component, the shared
capacity guard and the Totoro launcher. Each worker stores the checked combined source receipt in its
canonical checkpoint; both aggregators reject a missing or mismatched receipt.
The primary provenance record carries the executor-lock digest into the paired
check.

## 3. Bounded evidence already earned

The repaired pilot attempted 20 nominal generated data sets for each example.
It retained 50 raw calls: 40 accepted nominal refits, plus ten red-knot primary
calls retained before successful BFGS retries. The five-replicate-per-example
`gllvmTMB` timing smoke is a separate engineering check only. The valid pilot verification
command is:

```sh
Rscript analysis/21_bootstrap_uncertainty.R --verify \
  --run-dir=analysis/results/bootstrap/pilot-20260907T224453.047000-20884
```

## 4. Campaign safeguards

The planned primary phase has 2,000 nominal generated data sets per example.
Every generated response receives a frozen-seed and SHA-256 receipt. The
primary aggregator independently reconstructs selected fit eligibility from
raw optimizer, objective, gradient, structural matrix and complete target-grid
ledgers. It writes percentile intervals only with at least 1,500 accepted
nominal refits per example and a prespecified endpoint-stability check from the
first 1,500 accepted refits against all accepted refits from the 2,000-nominal
design. Exactly 1,500 accepted refits are not enough to demonstrate stability:
the campaign retains the outcome but withholds intervals until at least one
post-checkpoint accepted refit is available.

The paired `gllvmTMB` phase is a 100-data-set-per-example (200 total)
implementation concordance check, not a second interval calculation. It
requires exact regenerated responses, one retained raw attempt and status row
per nominal data set, full target grids and reconstruction of every displayed
difference from the retained grids. Unavailable Hessian evidence is recorded
as unavailable, never passed.

## 5. Tests run

```text
BOOTSTRAP_PIPELINE_PASS
BOOTSTRAP_CAMPAIGN_FRAMEWORK_PASS
bootstrap structural extractor regression: PASS
```

The framework regression includes interrupted-CSV resume recovery, frozen RNG
identity, nominal-order preservation across failed attempts, unavailable
Hessian handling, stale-output refusal, missing pair/attempt rejection,
runtime-version mismatch, missing source-lock rejection, missing-checkpoint
rejection and tampered primary-runtime provenance rejection, and a synthetic
accepted paired target-grid reconstruction. It does not fit a campaign model or
contact Totoro.

## 6. Independent review

An independent audit verified the Gaussian B/W generator, covariance
reconstruction, seed handling, failure retention and conditional-interval
boundary. It found three pre-launch protocol gaps: an obsolete 1,000-draw
stability checkpoint, executor scripts outside the source lock, and no live
capacity prerequisite. Those repairs were independently rechecked: the
1,500-accepted-draw rule is enforced, all six campaign executors are covered
by the source lock and synchronized public downloads, and the launcher uses a
fail-closed PID-and-start-time CPU capacity guard through an existing
ControlMaster socket. The recheck passed. A separate visual audit confirmed
that the rebuilt red-knot and Charr tutorial pages use declared structural
covariance extraction rather than numerical block heuristics. No live capacity
snapshot or remote campaign was run as part of either review.

## 7. Runtime and memory estimate

The current source-locked pilot forecasts 37,981 serial seconds for the primary campaign
(about 10 hours 33 minutes). The planned partition is 24 dog and eight
red-knot single-threaded workers, followed by up to 12 paired `gllvmTMB`
workers. The observed one-process smoke footprint was about 0.62 GiB; 1.25 GiB
per worker is deliberately planning headroom, making the proposed primary
allocation 40 GiB. The resulting expected wall time is about 30--40 minutes,
subject to live capacity and actual failure rates.

## 8. Approval gate

The full run has not been launched. It needs explicit user authorization,
followed by a live Totoro capacity check. The launcher requires
`--approve-campaign` with either `--capacity-check` or `--launch`; both routes
reuse only an existing ControlMaster socket and the launch repeats the capacity
check immediately before it creates output or workers. The shared capacity
guard samples CPU ticks by PID and start time, withholding capacity if the
observed process set changes during its one-second sample. The dry-run mode
makes no network call.

## 9. Current reader-facing boundary

The manuscript and website remain point-only. Tutorial text explains that a
future interval would be conditional on the frozen rows, traits, rank, mean
model, Gaussian response scale and retained-refit rule. It does not claim
frequentist coverage or general performance.

## 10. Privacy and publication

`MS/` remains ignored and untracked. The checked redacted public bundle and
rendered Pages artifact retain code, aggregate point summaries, non-row-level
figures, pilot receipts and the unexecuted campaign framework. They deliberately
withhold raw empirical inputs and empirical row-level derivatives, as verified
by `python3 tools/test_public_bundle_policy.py`. The current redacted tutorial
release at `22eaed2` was pushed and deployed successfully in GitHub Actions run
34189727498. Live checks returned HTTP 200 for the homepage, Downloads page,
diagnostics page and current pilot manifest, and HTTP 404 for the formerly public
`downloads/data/dogs.csv` path.
Repository source-tree visibility is a separate access-control boundary; the
GitHub repository was observed private immediately before deployment. No
campaign, Overleaf synchronization or manuscript submission occurred.

## 11. Next action

If approved, run:

```sh
bash analysis/27_totoro_campaign.sh --approve-campaign --capacity-check \
  --remote-root=/absolute/path/to/gllvm_integration
bash analysis/27_totoro_campaign.sh --approve-campaign --launch \
  --remote-root=/absolute/path/to/gllvm_integration \
  --campaign-id=campaign-YYYYMMDD
```

Then aggregate into a fresh outcome directory. If either example fails the
usable-draw or endpoint-stability gate, retain its denominators and failure
receipts and keep all manuscript/tutorial interval claims withheld.
