# Behavioural syndromes and trait integration

A practical guide to separating associations between individuals from associations within individuals using generalised linear latent variable models.

The companion tutorial is a Quarto website in `tutorial/`. Its core examples use repeated red-knot and dog observations, with matched `glmmTMB` and `gllvmTMB` workflows. Additional lessons cover Arctic charr, censored house-sparrow latencies, and single-realisation simulated random slopes for teaching.

Use R with `glmmTMB`, `gllvmTMB`, `readxl`, `ggplot2`, `jsonlite` and `MASS` installed. The recorded reference environment is R 4.6.0, glmmTMB 1.1.14 and gllvmTMB 0.7.1. This is a version record, not a locked software environment: `pak::pak("itchyshin/gllvmTMB")` installs the repository's current development build and does not recreate the recorded 0.7.1 source state. Newer builds may differ. Installation guidance (run in R):

```r
install.packages(c("glmmTMB", "readxl", "ggplot2", "jsonlite", "MASS", "knitr", "rmarkdown", "pak"))
# Installs the current development build; it is not a historical 0.7.1 source pin.
pak::pak("itchyshin/gllvmTMB")
```

The development package may need the R compilation tools for your operating system. Install Quarto separately to render the website; its R-backed table chunks use knitr and rmarkdown. These rendering tools are not needed for the model fits. The website's Start page explains the learning routes and environment checks.

From the repository root:

```sh
# After obtaining authorised empirical inputs at the documented paths, reproduce the analyses and saved outputs.
Rscript analysis/run_all.R

# Reproduce the optional single-realisation reaction-norm lesson.
Rscript analysis/extensions/random-slopes.R --mode=all

# Recreate every additional teaching and diagnostic figure with ggplot2.
Rscript tutorial/figures/make-input-previews.R
Rscript tutorial/figures/make-house-sparrow-latency-figure.R
Rscript tutorial/figures/make-red-knot-variance-shares.R
Rscript tutorial/make-marginal-diagnostics.R
Rscript tools/render_teaching_diagram.R

# Refresh downloadable artifacts, then build and preview the website.
python3 tools/build_companion_bundle.py
quarto render tutorial
quarto preview tutorial
```

Read `analysis/SPEC.md` for data definitions, estimation settings and interpretation limits. `analysis/results/acceptance.csv` and `engine_comparison.csv` record the selected fits and their cross-package agreement. The tutorials provide the code, output, diagnostics and interpretation together; rendering the website does not refit models. The tracked public source tree, tutorial, and reproducibility bundle withhold raw empirical inputs because their access, reuse, and provenance boundaries differ by source; see `tutorial/downloads/DATA-AVAILABILITY.md` before attempting an empirical rerun.

The existing `gllvm2lev/` package and historical scripts are separate from these tutorial workflows. Manuscript sources and PDFs are maintained locally and excluded from Git.
