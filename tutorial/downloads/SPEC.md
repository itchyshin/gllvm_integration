# Frozen empirical analysis specification

Frozen from the supplied source files on 2026-09-06 before fitting.  This is
an instructional, descriptive Gaussian analysis; it does not provide a new
simulation study or calibrated uncertainty claim.

## Shared model and estimands

For individual `i`, occasion `j`, trait `t`, and measured covariate `p`, the
matched models use the manuscript notation

$$
y_{ijt}=\mu_t+\sum_{p=1}^{P}\beta_{tp}x_{ijp}+u_{it}+e_{ijt},\quad
\mathbf{u}_i\sim\mathcal{MVN}(\mathbf{0},\boldsymbol{\Sigma}_B),\quad
\mathbf{e}_{ij}\sim\mathcal{MVN}(\mathbf{0},\boldsymbol{\Sigma}_W),
$$

with rank-one-plus-diagonal covariance at both levels,
$$
\boldsymbol{\Sigma}_B=\boldsymbol{\Lambda}_B\boldsymbol{\Lambda}_B^\mathsf{T}+\boldsymbol{\Psi}_B,
\qquad
\boldsymbol{\Sigma}_W=\boldsymbol{\Lambda}_W\boldsymbol{\Lambda}_W^\mathsf{T}+\boldsymbol{\Psi}_W.
$$
The primary
quantities are the total between-individual and within-occasion covariance
matrices, their correlations, and trait-specific repeatability
$R_t=(\boldsymbol{\Sigma}_B)_{tt}/[(\boldsymbol{\Sigma}_B)_{tt}+(\boldsymbol{\Sigma}_W)_{tt}]$.  This is an
adjusted covariance model, not a random-slope or reaction-norm model.

The two engines use the identical long rows, standardisation, Gaussian
likelihood, rank (`d_B = d_W = 1`), and fixed-effect design.  `glmmTMB` uses
an `rr(0 + trait | group, d = 1)` term plus a declared diagonal source at
each level. Red knots use a matching `diag(0 + trait | group)` term at both
levels with `dispformula = ~ 0`; dogs use that `diag()` term at B
and trait-specific Gaussian dispersion (`dispformula = ~ 0 + trait`) for the
W diagonal. `gllvmTMB` uses `latent(0 + trait | group, d = 1, unique = TRUE)` at each
level.  Both start with ML; no REML result is substituted for the planned ML
comparison.

The implementation follows the two-level Gaussian model and extractors in
`gllvmTMB`'s local `vignettes/articles/behavioural-syndromes.Rmd` (accessed
2026-09-06), especially its equations for $\boldsymbol{\Sigma}_B$, $\boldsymbol{\Sigma}_W$, and repeatability.  Cross-engine matrix comparisons use the B/W latent-plus-unique
components (`link_residual = "none"` for gllvmTMB): gllvmTMB's separate tiny
Gaussian epsilon convention is not folded into those components.  Agreement
is reported numerically and assessed at a maximum absolute covariance
difference below `1e-4`, rather than as bit-for-bit equality. Raw latent
loading signs are intentionally not compared.

## Red knots

Source: `tutorial/data/red-knots-original.csv`, documented by
`data/bird/RedKnotData_ReadMe_20260306.txt` (Mathot, 2026-03-06). The source
has 464 periods from 58 ring-number (`RNR`) levels. The response set is
`mass`, `gizzard`, `BMR_W`, and `exploration`. Body mass, gizzard mass and
exploration were observed in every period; BMR was observed in 387 periods and
is missing in 77, mostly in year 0. Each trait is centred and scaled from its
observed values. No BMR measurement is filled in and no period is discarded
because BMR is unavailable.

`individual = RNR`; `occasion = interaction(RNR, year, replicate)`. The fixed
design is `0 + trait + trait:year + trait:diet`, so study year and diet are
adjusted trait specifically. The available-response likelihood uses every
observed trait value but does not model why BMR is missing. Its interpretation
therefore assumes that, after the observed design and repeated-measures
structure are considered, the unobserved BMR values do not differ
systematically because they are missing. The public audit records aggregate
missingness by year and diet and the hash of the fixed response mask; row-level
identifiers remain private.

`age`, `sex`, chamber, and the partially observed activity/feeding measures are
outside this focused example. The source documents mass at the exploration
observation but BMR from a separate measurement; this occasion is therefore a
within-period identifier, not a guarantee that all four responses were
simultaneous. The rank-one plus diagonal representation has eight covariance
parameters versus ten in an unstructured four-trait covariance; it is a
prescribed teaching rank, not a data-driven declaration of one biological
syndrome axis.

## Dogs

Source: the bundled modified copy `tutorial/data/dogs-modified.csv` (SHA-256
`28d226dfc29dc88ceca644ba5570b32789c3df98835fabf7698be91ebd7664c1`), made
from the supplied local Santi extract and identified in the project record as
the Swafford et al. (2023) Behaviour Data Commons extract, DOI
`10.62291/UBOQ4994`. The exported file replaces source identifiers with
randomized `dog_id` labels and replaces exact dates with study year. It contains
900 complete repeated records: 100 `dog_id` values measured at each
`study_year = 0, ..., 8`. These are retained as records, not averaged to one
row per dog.

The four illustrative bounded composite scores are `score_trainability`,
`score_chasing`, `score_excitability`, and
`score_attachment_attention_seeking`.  Their exact-zero counts are 0, 25, 14,
and 2 respectively.  They remain on their supplied score scale and are
centred and scaled trait by trait; Gaussian use is an approximation for this
teaching example, not a claim that bounded composites have an exact Gaussian
sampling distribution.  The response selection avoids the much larger zero
heaps in owner-directed aggression (820/900) and stranger-directed fear
(723/900).

`individual = dog_id`; `occasion = interaction(dog_id, study_year)`.
The fixed mean design is `0 + trait + trait:year_in_study`: each score has its
own intercept and linear time trend.  The rank-one-plus-diagonal B/W covariance
model is the same matched ML Gaussian structure described above. In
`glmmTMB`, the B diagonal is a `diag()` random-effect term; the equivalent W
diagonal is trait-specific Gaussian dispersion (`dispformula = ~ 0 + trait`),
combined with `rr(0 + trait | occasion, d = 1)`. Thus the fitted W covariance
is $\boldsymbol{\Sigma}_W$, with the shared component
$\boldsymbol{\Lambda}_W\boldsymbol{\Lambda}_W^\mathsf{T}$ and a
diagonal unique component $\boldsymbol{\Psi}_W$. This is the same
marginal target as the `gllvmTMB` `latent(..., unique = TRUE)` term. It adjusts
mean trajectories but is not a random-slope model and does not make a random
cohort-sampling claim from this supplied extract.

## Interpretation boundary

The output is a point-description of these datasets.  Optimiser,
gradient, Hessian, and boundary diagnostics accompany every fit, but they do
not establish interval coverage or causal mechanisms.  The within-occasion
matrix includes short-term state, unmeasured context, and measurement error.
