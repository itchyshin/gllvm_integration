# Bootstrap uncertainty pipeline

`21_bootstrap_uncertainty.R` refits the frozen four-trait red-knot and dog
Gaussian glmmTMB models to datasets generated from their accepted B/W point
covariances. It uses explicit Gaussian B/W draws because that simulation target
is inspectable; it does not use `simulate.glmmTMB`.

Run only the bounded checks approved for this slice:

```sh
Rscript analysis/21_bootstrap_uncertainty.R --smoke
Rscript analysis/21_bootstrap_uncertainty.R --pilot
Rscript analysis/21_bootstrap_uncertainty.R --verify
```

Each invocation retains a new `analysis/results/bootstrap/{smoke|pilot}-*/`
directory. `attempts.csv` records every attempted refit, including errors.
`targets.csv` contains only structurally valid fitted attempts and includes B/W
covariances and correlations, repeatability, c2B/c2W, and B-minus-W correlation
contrasts. The machine-readable names `c2B` and `c2W` encode
\(c_{B,t}^2\) and \(c_{W,t}^2\), respectively. `manifest.json` records frozen hashes, rank, controls, targets,
L'Ecuyer seed policy, and the measured full-campaign forecast. The sensitivity
point refits and the dog lag-one B-conditional, W-unsubtracted residual check are retained beside
each bounded run. No confidence interval is fabricated by these smoke/pilot
artifacts; a 2,000-replicate campaign is deliberately not executed here.

The repaired bounded memory observation is retained in
`analysis/results/bootstrap/MEMORY-OBSERVATION.md`. It measured a peak memory
footprint of about 0.62 GiB for the one-process smoke pipeline and reserves
1.25 GiB per worker for a later campaign, including headroom. This operational
estimate does not replace the approval or live-capacity gate.

An eligible refit has convergence code zero, finite objective and gradient, a
gradient at most 0.01, valid declared-term matrices, and valid target ranges.
Hessian status is recorded but is not this eligibility gate; a non-positive-
definite Hessian is never labelled as passed. A red-knot primary fit that is
ineligible receives one retained BFGS retry initialized from its primary
parameter list. Both routes remain in `attempts.csv`; only eligible attempt IDs
can appear in `targets.csv`.

The generator conditions on the frozen observation schedule, conditional
temporal independence across occasions, and B/W covariance constancy across
the retained occasions and conditions. `attempts.csv` is the attempted-call
denominator; `targets.csv` uses at most one eligible call per nominal
dataset-replicate. Any future bootstrap interval remains conditional on those
choices and does not establish nominal coverage; that needs a repeated
simulation study. The B-conditional, W-unsubtracted dog lag-one diagnostic is
descriptive only and is not evidence of temporal dependence without a
fitted-null calibration.

Finite-sample B/W covariance recovery is retained in `attempts.csv` as a
diagnostic of each generated draw. It never causes a redraw or rejection: doing
so would truncate the intended Gaussian bootstrap distribution. Sensitivity
scope is limited to stored B/W covariance, correlation, and repeatability
comparisons; it does not provide sensitivity confidence intervals or a
temporal-dependence conclusion.

In the primary `glmmTMB` `attempts.csv`, `boundary_status` concerns only the
minimum **total** B or W trait variance. The paired `gllvmTMB` ledger instead
uses `near_zero_unique_component` when its matrix check finds a small unique
variance; `not_evaluated` means that the matrices could not be reconstructed.
The component-level `near_zero_unique_component` field in `matrix_checks.csv`
records the same unique-variance issue at matrix-row resolution. Read the
engine, boundary label and matrix checks together before describing a refit as
away from covariance boundaries.
