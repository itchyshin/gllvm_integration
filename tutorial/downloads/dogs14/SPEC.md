# Fourteen-score repeated-dog model: frozen statistical target

The source is the bundled modified file `tutorial/data/dogs-modified.csv`. It
has one annual record for each of 100 dogs in study years 0–8. Fourteen
composite scores are present on all 900 records. The file contains randomized
opaque `dog_id` labels and `study_year`; source identifiers, exact dates and the
private identifier mapping are excluded. `score_energy ` has a trailing space
in the source header; the fitting script trims headers only after confirming
that this does not create duplicate names.

For dog $i$, study year $j$, and score $t$, the working Gaussian model is

\[
z_{ijt}=\beta_{0t}+\beta_{1t}j+u_{it}+e_{ijt},\qquad
\mathbf u_i\sim N(0,\Sigma_B),\quad
\mathbf e_{ij}\sim N(0,\Sigma_W).
\]

Each score is standardised using its mean and sample standard deviation across
the same 900 annual records. The 12,600 score values, their order, scaling, and
the score-specific linear year formula is held fixed for every rank candidate;
its coefficients are re-estimated in every fit.
There is no averaging over years. The fitted covariance target is

\[
\Sigma_B=\Lambda_B\Lambda_B^\mathsf T+\Psi_B,
\qquad
\Sigma_W=\Lambda_W\Lambda_W^\mathsf T+\Psi_W.
\]

The two ranks $d_B,d_W\in\{0,1,2,3\}$ vary independently. Rank zero means a
zero shared matrix at that level. In `glmmTMB`, B uses `rr()` plus `diag()`
(or only `diag()` when $d_B=0$); W uses `rr()` plus **one** trait-specific
Gaussian dispersion diagonal (or only that diagonal when $d_W=0$). Adding an
occasion-level `diag()` to this W model would count its unique variance twice.
In installed `glmmTMB` 1.1.14, Gaussian `betadisp` is log residual standard
deviation: `sigma.glmmTMB()` returns `exp(betadisp)`, so the diagonal variance
is `exp(betadisp)^2`. This was checked against the installed implementation and
`predict(type = "disp")` before interpreting the fitted W matrices.
`gllvmTMB` will be checked using `latent(..., unique = TRUE)` at both levels.
Cross-engine comparison is on reconstructed covariance matrices, since loading
signs and rotations are arbitrary.

For score $t$, the declared summaries are the two covariance and correlation
matrices, $R_t=\Sigma_{B,tt}/(\Sigma_{B,tt}+\Sigma_{W,tt})$,
$c^2_{B,t}=(\Lambda_B\Lambda_B^\mathsf T)_{tt}/\Sigma_{B,tt}$, and
$c^2_{W,t}=(\Lambda_W\Lambda_W^\mathsf T)_{tt}/\Sigma_{W,tt}$. A direct
between-minus-within contrast for scores $t,u$ is
$\rho_{B,tu}-\rho_{W,tu}$. These are conditional on the score-specific year
mean model and the Gaussian observation model.

Rank zero is an independent-score covariance at that level, rather than an
empty or missing level. The strongly zero-heavy scores require a separate
observation-model judgement before this fit can be promoted to the manuscript.
Healthy numerical optimisation alone cannot settle that judgement.

The smoke script runs `(0,0)`, `(1,1)`, and `(3,3)` in separate single-threaded
processes, each capped at five minutes. Private fit objects and logs are held
under ignored `analysis/cache/dogs14/`. A 16-fit grid or bootstrap needs a
separate measured forecast and a gate review.
