# Frozen empirical analysis specification

Frozen from the supplied source files on 2026-09-06 before fitting.  This is
an instructional, descriptive Gaussian analysis; it does not provide a new
simulation study or calibrated uncertainty claim.

## Shared model and estimands

For individual `i`, occasion `j`, trait `t`, and measured covariate `p`, the
matched models use the manuscript notation

\[
y_{ijt}=\mu_t+\sum_{p=1}^{P}\beta_{tp}x_{ijp}+u_{it}+e_{ijt},\quad
\mathbf{u}_i\sim\mathcal{MVN}(\mathbf{0},\boldsymbol{\Sigma}_B),\quad
\mathbf{e}_{ij}\sim\mathcal{MVN}(\mathbf{0},\boldsymbol{\Sigma}_W),
\]

with rank-one-plus-diagonal covariance at both levels,
\[
\boldsymbol{\Sigma}_B=\boldsymbol{\Lambda}_B\boldsymbol{\Lambda}_B^\mathsf{T}+\boldsymbol{\Psi}_B,
\qquad
\boldsymbol{\Sigma}_W=\boldsymbol{\Lambda}_W\boldsymbol{\Lambda}_W^\mathsf{T}+\boldsymbol{\Psi}_W.
\]
The primary
quantities are the total between-individual and within-occasion covariance
matrices, their correlations, and trait-specific repeatability
\(R_t=(\boldsymbol{\Sigma}_B)_{tt}/[(\boldsymbol{\Sigma}_B)_{tt}+(\boldsymbol{\Sigma}_W)_{tt}]\).  This is an
adjusted covariance model, not a random-slope or reaction-norm model.

The two engines use the identical long rows, standardisation, Gaussian
likelihood, rank (`d_B = d_W = 1`), and fixed-effect design.  `glmmTMB` uses
an `rr(0 + trait | group, d = 1)` term plus a declared diagonal source at
each level. Red knots use a matching `diag(0 + trait | group)` term at both
levels with `dispformula = ~ 0`; dogs and charr use that `diag()` term at B
and trait-specific Gaussian dispersion (`dispformula = ~ 0 + trait`) for the
W diagonal. `gllvmTMB` uses `latent(0 + trait | group, d = 1, unique = TRUE)` at each
level.  Both start with ML; no REML result is substituted for the planned ML
comparison.

The implementation follows the two-level Gaussian model and extractors in
`gllvmTMB`'s local `vignettes/articles/behavioural-syndromes.Rmd` (accessed
2026-09-06), especially its equations for $\boldsymbol{\Sigma}_B$, $\boldsymbol{\Sigma}_W$, and\nrepeatability.  Cross-engine matrix comparisons use the B/W latent-plus-unique
components (`link_residual = "none"` for gllvmTMB): gllvmTMB's separate tiny
Gaussian epsilon convention is not folded into those components.  Agreement
is reported numerically and assessed at a maximum absolute covariance
difference below `1e-4`, rather than as bit-for-bit equality. Raw latent
loading signs are intentionally not compared.

## Red knots

Source: `data/bird/knot_data.csv`, documented by
`data/bird/RedKnotData_ReadMe_20260306.txt` (Mathot, 2026-03-06).  The source
has 464 records and 58 ring-number (`RNR`) levels.  The planned response set
is `mass`, `gizzard`, `BMR_W`, and `exploration`.  Rows complete for all four traits are
retained (the executed audit records the exact count); the values are centred
and scaled trait by trait on those retained rows, with no transformation.  The
raw file contains two exact-zero exploration values. One occurs in a retained
complete row; the other has missing `BMR_W` and is excluded by the declared
complete-case rule. The retained zero is neither transformed nor replaced.

`individual = RNR`; `occasion = interaction(RNR, year, replicate)`.  The
fixed design is `0 + trait + trait:year + trait:diet`, so both study year and
diet are adjusted trait specifically.  `age`, `sex`, chamber, and the
partially observed activity/feeding measures are outside this focused example.
The source documents mass at the exploration observation but BMR from a
separate measurement; this occasion is therefore a within-period identifier,
not a guarantee that all four responses were simultaneous.  The rank-one plus
diagonal representation has eight covariance parameters versus ten in an
unstructured four-trait covariance; it is a prescribed teaching rank, not a
data-driven declaration of one biological syndrome axis.

## Arctic charr

Source: `data/fish/Data.xlsx`, documented by `data/fish/README.md`.  The
source has 2,370 rows.  Before fitting, the local composite candidate
`Indiv:Treatment:Morph:Tank` is checked: it has 1,185 levels, each with exactly
one `A` and one `B` record.  Because 336 raw `Indiv` labels occur in more than
one such composite, the composite is the analysis `individual` identifier;
`occasion = interaction(composite, Replicate)` is unique within it.  It is a
local analysis identity rule pending source-owner confirmation before any
publication.

The planned response set is `log1p(Velocity)`, raw `Exit.time`, and
`log(Ang.vel)`, each then centred and scaled trait by trait.  The transformations
are explicit: `Velocity` includes 50 true zeros, so `log1p` preserves them;
`Ang.vel` is strictly positive when recorded and its absolute sample skew falls
from 1.201 to 0.235 after logging.  Raw `Exit.time` has lower absolute skew
(0.780) than `log1p(Exit.time)` (1.014), so it remains on the supplied scale.
The analysis never silently logs, replaces, or deletes a boundary value.  `Dtot`
is excluded because its raw correlation with `Velocity` is 0.962.  `Center.duration`
is excluded because 502/2,370 values are exactly zero, and `Shelter.duration`
because 49/2,370 values are exactly 1,200 seconds.  `Exit.time` ranges to
1,198.3 seconds with no exact 1,200-second values in this extract.  Missing
`Ang.vel` values determine the complete-row analysis set.

The fixed design is
`0 + trait + trait:Treatment + trait:Morph + trait:Tmean`.  Thus the fitted
covariances are adjusted for treatment, morph, and trait-specific mean
temperature effects (`Tmean` is centred and scaled after the complete-case
filter); they do not estimate treatment-specific covariance or
individual reaction-norm slopes.  With three traits, rank-one plus diagonal is
a prescribed covariance representation, not evidence of parameter savings or
selected biological dimensionality.

## Dogs

Source: the repository copy `analysis/data/dogs.csv` (SHA-256
`6990e9aa38751a0e19836bfdc3192579685de51d56fcda1dac3c2b8fe3fbecac`), made
from the supplied local Santi extract and identified in the project record as
the Swafford et al. (2023) Behaviour Data Commons extract, DOI
`10.62291/UBOQ4994`.  The local extract contains 900
complete repeated records: 100 `subject_id` values measured at each
`year_in_study = 0, ..., 8`.  These are retained as records, not averaged to
one row per dog.

The four illustrative bounded composite scores are `score_trainability`,
`score_chasing`, `score_excitability`, and
`score_attachment_attention_seeking`.  Their exact-zero counts are 0, 25, 14,
and 2 respectively.  They remain on their supplied score scale and are
centred and scaled trait by trait; Gaussian use is an approximation for this
teaching example, not a claim that bounded composites have an exact Gaussian
sampling distribution.  The response selection avoids the much larger zero
heaps in owner-directed aggression (820/900) and stranger-directed fear
(723/900).

`individual = subject_id`; `occasion = interaction(subject_id, year_in_study)`.
The fixed mean design is `0 + trait + trait:year_in_study`: each score has its
own intercept and linear time trend.  The rank-one-plus-diagonal B/W covariance
model is the same matched ML Gaussian structure described above. In
`glmmTMB`, the B diagonal is a `diag()` random-effect term; the equivalent W
diagonal is trait-specific Gaussian dispersion (`dispformula = ~ 0 + trait`),
combined with `rr(0 + trait | occasion, d = 1)`. Thus the fitted W covariance
is \(\boldsymbol{\Sigma}_W\), with the shared component
\(\boldsymbol{\Lambda}_W\boldsymbol{\Lambda}_W^\mathsf{T}\) and a
diagonal unique component \(\boldsymbol{\Psi}_W\). This is the same
marginal target as the `gllvmTMB` `latent(..., unique = TRUE)` term. It adjusts
mean trajectories but is not a random-slope model and does not make a random
cohort-sampling claim from this supplied extract.

## Interpretation boundary

The output is a point-description of these datasets.  Optimiser,
gradient, Hessian, and boundary diagnostics accompany every fit, but they do
not establish interval coverage or causal mechanisms.  The within-occasion
matrix includes short-term state, unmeasured context, and measurement error.
