# Behavioural syndromes and trait integration

A practical guide to separating associations between individuals from associations within individuals using generalised linear latent variable models.

The companion tutorial is a Quarto website in `tutorial/`. Its core examples use repeated red-knot and dog observations, with matched `glmmTMB` and `gllvmTMB` workflows. Additional lessons cover Arctic charr, censored house-sparrow latencies, and explicitly simulated random slopes and recovery.

From the repository root:

```sh
# Reproduce the empirical analyses and their saved outputs.
Rscript analysis/run_all.R

# Reproduce the optional simulated reaction-norm lesson.
Rscript analysis/extensions/random-slopes.R --mode=all

# Build and preview the website from saved results.
python3 tools/build_companion_bundle.py
quarto render tutorial
quarto preview tutorial
```

Read `analysis/SPEC.md` for data definitions, estimation settings and interpretation limits. `analysis/results/acceptance.csv` and `engine_comparison.csv` record the selected fits and their cross-package agreement. The tutorials provide the code, output, diagnostics and interpretation together; rendering the website does not refit models.

The existing `gllvm2lev/` package and historical scripts are separate from these tutorial workflows. Manuscript sources and PDFs are maintained locally and excluded from Git.
