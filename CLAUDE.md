# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Repository layout

This repo contains two distinct kinds of R code that should not be confused:

- `gllvm2lev/` — a **self-contained R package** (has `DESCRIPTION`, `NAMESPACE`, `R/`, `tests/`, `vignettes/`, `data/`, `data-raw/`, `demo/`, `man/`). This is the deliverable. All new development of the modelling toolkit happens here.
- Top-level `R/`, `data/` — **exploratory / research scripts** (`demo.R`, `example*.R`, `sim*.R`, `test*.R`, `functional/` with TMB C++ source, `misc/`, `round_1/` simulation pipeline with shell scripts for cluster runs). These are *not* part of the package and are not sourced by it. Do not treat the top-level `R/` as package source.

The top-level `gllvm_integration.Rproj` is the RStudio project root for browsing both.

## Working on the `gllvm2lev` package

All package commands must be run from inside `gllvm2lev/`.

```r
# Install dev deps once
# install.packages(c("devtools", "testthat", "roxygen2", "glmmTMB"))

devtools::load_all()        # load package for interactive use
devtools::document()        # regenerate NAMESPACE + man/ from roxygen
devtools::test()            # run full testthat suite
devtools::test(filter = "fit")   # run only tests matching pattern
devtools::check()           # full R CMD check (slow)

# Run a single test file
testthat::test_file("tests/testthat/test-fit.R")

# Build vignettes
devtools::build_vignettes()
```

Package uses **testthat 3** (`Config/testthat/edition: 3`) — prefer snapshot tests and self-sufficient expectations. Shared fixtures live in `tests/testthat/helper-fixtures.R`.

## Architecture of `gllvm2lev`

The package fits a **two-level factor-analytic covariance model** for multivariate repeated-measures trait data. The core decomposition at each level (between-individual `B` and within-individual `W`) is:

```
Sigma = Lambda Lambda' + S    (Lambda: T x d loadings, S: diagonal uniquenesses)
```

`glmmTMB` is the estimation backend. The package wraps it, adds a structured result class, and provides derived summaries.

**Call graph (read these files in this order to understand the pipeline):**

1. `R/formula.R` — `.make_formula()` builds a `glmmTMB` formula that uses `rr(... | id, d = k)` for the rank-`k` latent part and `diag(... | id)` for the diagonal residuals at each level. This is the bridge between user-facing arguments (`d_B`, `d_W`, column names) and glmmTMB's random-effects DSL.
2. `R/fit.R` — `fit_twolevel()` is the primary user entry point. Validates inputs, calls `.make_formula()`, runs `glmmTMB::glmmTMB()`, and wraps the result in an S3 object of class `"gllvm2lev"`.
3. `R/extract.R` — internal helpers that pull the factor loading matrices out of the TMB report via `fit$obj$env$report(fit$fit$parfull)$fact_load`. This is the documented route; `fact_load` entries are emitted in formula order, with `diag()` terms producing 0×0 matrices that must be skipped. Any rework of extraction must preserve this mapping.
4. `R/summaries.R` + `R/summary_method.R` — compute and format repeatability, communality, and correlation matrices at both levels. `summary.gllvm2lev()` is the user-facing method.
5. `R/bootstrap.R` — parametric bootstrap CIs built on top of `simulate.gllvm2lev`.
6. `R/rank_select.R` — `select_rank()` fits a grid over `(d_B, d_W)` with ML (not REML) and compares via AIC/BIC.
7. `R/simulate.R` — `simulate_twolevel()` generates synthetic data under the model; used by examples, vignettes, and tests.
8. `R/plot.R` — S3 `plot` methods for `gllvm2lev` and `summary.gllvm2lev` (loadings and correlation heatmaps; optional ggplot2/plotly).
9. `R/data.R` — roxygen docs for bundled datasets (`redknots`, `charr`; coyote is the most recent addition). Actual `.rda` files live under `data/`; regeneration scripts under `data-raw/`.

**Key invariants worth preserving:**

- `REML = TRUE` is the default for inference but must be `FALSE` when the model will be passed to `select_rank()` (AIC/BIC comparison across different random-effects structures requires ML).
- `d = 0` means "diagonal only at that level" — `.make_formula()` drops the `rr()` term entirely in that case.
- Trait column must be a factor; observation ID must be nested within individual ID.
- S3 methods listed in `NAMESPACE` (`AIC`, `BIC`, `coef`, `confint`, `logLik`, `plot`, `print`, `summary`, `as.data.frame.summary.gllvm2lev`) are the stable API surface.

## Data

Package datasets under `gllvm2lev/data/`:

- `redknots` — 58 red knots, 6 behavioural/physiological traits, cross-over diet experiment (Kok 2019, Mathot 2020).
- `charr` — arctic charr behavioural + morphological traits (Dellinger 2023).
- `coyote` — added in the most recent commit on `main`; see `data-raw/` for the prep script.

Each has a prep script under `data-raw/prepare_<name>.R`.

Separately, top-level `data/` contains raw exploratory datasets (`bird/`, `fish/`, `Prospective Datasets/`) that have not been folded into the package.

## Top-level exploratory code

- `R/demo.R`, `R/example1.R`, `R/example2.R` — illustrative scripts, often the fastest way to see end-to-end usage against real data.
- `R/sim1.R`–`R/sim3.R`, `R/truth_cor_com.R` — one-off simulation experiments.
- `R/functional/` — a prototype TMB C++ implementation (`site_trait_lvm.cpp`) of a site × trait LVM, independent of the `gllvm2lev` package.
- `R/round_1/` — a batch simulation pipeline with numbered driver scripts (`0_setup_scenario_grid.R` → `5_extract_estimates.R`) and SLURM submission scripts (`parallel_sim_job.sh`, `submit_array.sh`). Treat as historical research artefacts, not production code.

## Git / branching

Work happens on `claude/*` feature branches off `main`. The package rename (`traitglmm` → `gllvm2lev`) and most package-side development lives on `claude/jolly-bouman`; `main` receives merges from there via PRs. When picking a base for new work, branch from `main` unless continuing an existing `claude/*` line.

## Shared operating contract

@AGENTS.md

## Preparation correction — 2026-09-06

The earlier coyote package-data description above is stale: the package currently contains charr and redknots data; coyote is a raw prospective dataset. Verify source metadata before analysis. The manuscript/tutorial scope and software choices are pending in `docs/dev-log/preparation.md`; the earlier package-only deliverable statement does not settle that scope. New Codex branches use `codex/` unless the user requests another name.
