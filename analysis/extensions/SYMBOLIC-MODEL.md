# Random slopes: symbolic model and teaching simulation

## A — aim

This is a worked, simulated reaction-norm example.  It illustrates how an
individual intercept--slope covariance changes the among-individual variance,
covariance, and repeatability at a measured temperature.  Its small recovery
grid is an illustration of finite-sample instability, not a performance study,
calibration result, or minimum-sample-size rule.

## D — data-generating model

For individual `i`, repeat `j`, and (in the multivariate extension) trait `t`,
write `x_ij = temperature_ij - x_ref`.  The univariate model is

$$
y_{ij} = beta_0 + beta_1 x_{ij} + b_{0i} + b_{1i}x_{ij} + e_{ij},
\qquad
\begin{pmatrix}b_{0i}\\b_{1i}\end{pmatrix}
\sim N(0,\Sigma_B),\quad e_{ij}\sim N(0,\sigma_e^2).
$$

The intercept is the expected response at the declared reference `x = 0`, not
an average at an unspecified temperature.  The random-effect covariance is
unstructured:

$$
\Sigma_B = \begin{pmatrix}\tau_{00}&\tau_{01}\\
\tau_{01}&\tau_{11}\end{pmatrix}.
$$

For three traits, stack each trait's intercept and slope in a vector `u_i` and
use `u_i ~ N(0, Sigma_B)`.  The code generates a rank-one-plus-diagonal
six-by-six `Sigma_B`, which matches the displayed `gllvmTMB::latent(...,
d = 1, unique = TRUE)` teaching fit.  It separately generates a rank-one-plus-
diagonal session covariance `Sigma_W`.

Changing the reference from `x` to `x - c` transforms an individual intercept
to `b_0 + c b_1`.  Therefore its variance and its covariance with the slope
change.  A diagonal intercept--slope covariance at one reference is a
restriction at that reference, not an invariant biological fact. The
univariate model estimates the full intercept--slope covariance. The
multivariate model estimates shared covariance but imposes zero unique
intercept--slope covariance at the declared reference. Recentring transforms
the unique intercept to s_u + c s_b and creates unique covariance c S_b;
retaining diagonal uniqueness after recentring generally changes the model.

## E — targets

At a temperature `x`, the univariate among-individual variance and
repeatability are

$$
V_B(x)=\tau_{00}+2x\tau_{01}+x^2\tau_{11},\qquad
R(x)=\frac{V_B(x)}{V_B(x)+\sigma_e^2}.
$$

For two traits `a` and `b`, let `A(x)` select each trait's intercept plus `x`
times its slope.  Their among-individual covariance at `x` is the corresponding
entry of `A(x) Sigma_B A(x)^T`; add `Sigma_W` only when the target includes
same-session within-individual covariance.

## M — fitted methods

The univariate model is fitted with the public `glmmTMB` formula
`value ~ temp_c + (1 + temp_c | individual)`.  The multivariate extension uses
the public Gaussian long-format `gllvmTMB` random-regression syntax
`latent(0 + trait + (0 + trait):temp_c | individual, d = 1, unique = TRUE)`
plus a session-level `latent(0 + trait | session_id, d = 1, unique = TRUE)`.

## P — displayed quantities

The saved artifacts display observed reaction norms, fitted pointwise
repeatability and covariance curves, and the distribution of an estimated
univariate intercept--slope correlation across a 2 by 2 design grid.  Each
recovery cell has 12 seeds.  No aggregate MCSE is reported because the grid is
not used to estimate performance; the lesson retains every fit status and does
not claim coverage, bias, or a universal design threshold.
