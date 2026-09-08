# Random slopes: symbolic model and teaching simulation

## A - aim

This is a worked, simulated reaction-norm example. It illustrates how
individual intercept--slope covariance changes between-individual variance,
covariance, and repeatability at a measured temperature. Its small recovery
grid illustrates finite-sample instability; it is not a performance study,
calibration result, or minimum-sample-size rule.

## D - data-generating model

For individual \(i\), occasion \(j\), and trait \(t\), let
\(\mathrm{temp}_{ij}\) be a centred temperature covariate. The manuscript's
random-slope extension is

$$
y_{ijt}=\mu_t+\beta_{t,\mathrm{temp}}\,\mathrm{temp}_{ij}
+u_{it}+b_{it}\,\mathrm{temp}_{ij}+e_{ijt}.
$$

The term \(u_{it}\) is the between-individual intercept deviation for trait
\(t\), \(b_{it}\) is its between-individual temperature-slope deviation, and
\(e_{ijt}\) is the complete within-individual, occasion-level deviation. Thus
the expected reaction norm conditional on those deviations is

$$
\mathbb{E}(y_{ijt}\mid\mathrm{temp}_{ij},u_{it},b_{it})
=(\mu_t+u_{it})+
(\beta_{t,\mathrm{temp}}+b_{it})\,\mathrm{temp}_{ij}.
$$

For several traits, \(\mathbf{u}_i\), \(\mathbf{b}_i\), and
\(\mathbf{e}_{ij}\) are the respective intercept, slope, and occasion-level
vectors. The augmented between-individual coefficient vector is

$$
\mathbf{b}_{B,i} =
\begin{pmatrix}
\mathbf{u}_i\\
\mathbf{b}_i
\end{pmatrix}.
$$

A reduced-rank representation uses

$$
\mathbf{b}_{B,i}=
\boldsymbol{\Lambda}_B\mathbf{z}_{B,i}+\mathbf{s}_{B,i},
\qquad
\boldsymbol{\Sigma}^{(\mathrm{aug})}_B
=\mathrm{Var}(\mathbf{b}_{B,i})
=\boldsymbol{\Lambda}_B\boldsymbol{\Lambda}_B^\mathsf{T}
+\boldsymbol{\Psi}_B,
$$

where \(\boldsymbol{\Psi}_B\) is diagonal. At the within-individual level,

$$
\mathbf{e}_{ij}=
\boldsymbol{\Lambda}_W\mathbf{z}_{W,ij}+\mathbf{s}_{W,ij},
\qquad
\boldsymbol{\Sigma}_W=
\boldsymbol{\Lambda}_W\boldsymbol{\Lambda}_W^\mathsf{T}
+\boldsymbol{\Psi}_W.
$$

The teaching script generates a rank-one-plus-diagonal augmented B covariance
and a rank-one-plus-diagonal W covariance. Its R object called Sigma_B is the
augmented covariance; in manuscript notation it is
\(\boldsymbol{\Sigma}^{(\mathrm{aug})}_B\). This is the covariance represented
by the displayed gllvmTMB latent random-regression fit.

Changing the reference from \(\mathrm{temp}\) to
\(\mathrm{temp}'=\mathrm{temp}-c\) transforms the unique intercept component
as \(\mathbf{s}'_u=\mathbf{s}_u+c\mathbf{s}_b\). Therefore
\(\mathrm{Cov}(\mathbf{s}'_u,\mathbf{s}_b)=c\boldsymbol{\Psi}_b\): retaining a
diagonal unique covariance after recentering generally changes the model.
Choose and report the reference before fitting.

## E - targets

For one trait, define

$$
\mathbf{G}_t =
\begin{pmatrix}
\mathrm{Var}(u_{it}) & \mathrm{Cov}(u_{it},b_{it})\\
\mathrm{Cov}(b_{it},u_{it}) & \mathrm{Var}(b_{it})
\end{pmatrix},
\qquad
\mathbf{g}(\mathrm{temp})=(1,\mathrm{temp})^\mathsf{T}.
$$

The temperature-specific between-individual variance and repeatability are

$$
\mathrm{Var}(u_{it}+b_{it}\,\mathrm{temp})
=\mathbf{g}(\mathrm{temp})^\mathsf{T}
\mathbf{G}_t\mathbf{g}(\mathrm{temp}),
$$

$$
R_t(\mathrm{temp}) =
\frac{\mathrm{Var}(u_{it}+b_{it}\,\mathrm{temp})}
{\mathrm{Var}(u_{it}+b_{it}\,\mathrm{temp})+
(\boldsymbol{\Sigma}_W)_{tt}}.
$$

For several traits, let \(\mathbf{A}(\mathrm{temp})\) select each intercept
plus \(\mathrm{temp}\) times its slope. The among-individual covariance among
traits at that temperature is

$$
\boldsymbol{\Sigma}_B(\mathrm{temp}) =
\mathbf{A}(\mathrm{temp})\boldsymbol{\Sigma}^{(\mathrm{aug})}_B
\mathbf{A}(\mathrm{temp})^\mathsf{T}.
$$

The within-individual covariance \(\boldsymbol{\Sigma}_W\) is added only if
the target includes same-occasion within-individual variation.

## M - fitted methods

The univariate model is fitted with the public glmmTMB formula
value ~ temp_c + (1 + temp_c | individual). The multivariate extension uses
the public Gaussian long-format gllvmTMB random-regression syntax
latent(0 + trait + (0 + trait):temp_c | individual, d = 1, unique = TRUE)
plus a session-level
latent(0 + trait | session_id, d = 1, unique = TRUE).

## P - displayed quantities

The saved artifacts display observed reaction norms, fitted pointwise
repeatability and covariance curves, and the distribution of an estimated
univariate intercept--slope correlation across a 2 by 2 design grid. Each
recovery cell has 12 seeds. No aggregate MCSE is reported because the grid is
not used to estimate performance; the lesson retains every fit status and does
not claim coverage, bias, or a universal design threshold.
