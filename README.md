# Behavioural syndromes and trait integration

A practical guide to separating associations between individuals from associations within individuals using generalised linear latent variable models.

[Read the tutorial](https://itchyshin.github.io/gllvm_integration/) or [download the reproducibility ZIP](https://itchyshin.github.io/gllvm_integration/downloads/reproduction.zip). The main examples follow nine Arctic charr behaviours and ten dog behaviour scores through matched `glmmTMB` and `gllvmTMB` workflows. The six-trait red-knot example and simulated random slopes are extensions.

The three teaching datasets are included in `tutorial/data/`. The dog extract uses randomized IDs. See [data sources and acknowledgements](tutorial/data/README.md).

Use R with `glmmTMB`, `gllvmTMB`, `readxl`, `ggplot2`, `jsonlite` and `MASS` installed. The recorded reference environment is R 4.6.0, glmmTMB 1.1.14 and gllvmTMB 0.7.1. This is a version record, not a locked software environment: `pak::pak("itchyshin/gllvmTMB")` installs the repository's current development build and does not recreate the recorded 0.7.1 source state. Newer builds may differ. Installation guidance (run in R):

```r
install.packages(c("glmmTMB", "readxl", "ggplot2", "patchwork", "ggrepel", "digest", "jsonlite", "MASS", "knitr", "rmarkdown", "pak"))
# Installs the current development build; it is not a historical 0.7.1 source pin.
pak::pak("itchyshin/gllvmTMB")
```

The development package may need the R compilation tools for your operating system. Install Quarto separately to render the website; its R-backed table chunks use knitr and rmarkdown. These rendering tools are not needed for the model fits. The website's Start page explains the learning routes and environment checks.

Unzip the download, then run these commands from the folder containing `tutorial/` and `analysis/`:

```sh
Rscript --vanilla tutorial/data/prepare-charr.R
Rscript --vanilla tutorial/data/prepare-dogs.R
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R charr
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R dogs
```

These commands prepare the two main datasets and recalculate the reported intervals from retained bootstrap draws. For fresh point fits and figure scripts, follow the [Data and code page](https://itchyshin.github.io/gllvm_integration/downloads.html).

The older `analysis/run_all.R` pipeline uses separate source files that are outside the tutorial download. Use the commands above for the tutorial examples.

Manuscript sources and PDFs are maintained locally and excluded from Git.
