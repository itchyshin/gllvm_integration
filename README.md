# Behavioural syndromes and trait integration

A practical guide to separating associations between individuals from associations within individuals using generalised linear latent variable models.

[Read the tutorial](https://itchyshin.github.io/gllvm_integration/) or [download the reproducibility ZIP](https://itchyshin.github.io/gllvm_integration/downloads/reproduction.zip). The main examples follow five Arctic charr behaviours and ten dog behaviour scores through multivariate mixed models. The six-trait red-knot example and simulated random slopes are extensions.

The three teaching datasets are included in `tutorial/data/`. The dog extract uses randomized IDs. See the [three dataset codebooks](tutorial/data/README.md#codebooks) and [data sources and acknowledgements](tutorial/data/README.md).

Use R with `readxl` and `digest` to prepare the datasets, and install `glmmTMB` for the first Charr fit. The Dogs fit and the own-data bootstrap also use the experimental `gllvmTMB` package. Install the tested 0.9.1 source build in a fresh R session:

```r
install.packages(c("readxl", "digest", "glmmTMB", "pak"))
pak::pak("itchyshin/gllvmTMB@79f276a56ed3c2c48fadc38c96e6e0feb514a668")
packageVersion("gllvmTMB")
```

The [software record](tutorial/downloads/software_versions.txt) lists the earlier versions used for archived fits. To redraw the figures, install `ggplot2`, `patchwork` and `ggrepel`. The optional displayed tables use `knitr`.
The development package may need the R compilation tools for your operating system. Install Quarto separately to render the website; its R-backed table chunks use knitr and rmarkdown. These rendering tools are not needed for the model fits. The website's Start page explains the learning routes and environment checks.

Unzip the download, then run these commands from the folder containing `tutorial/` and `analysis/`:

```sh
Rscript --vanilla tutorial/data/prepare-charr.R
Rscript --vanilla tutorial/data/prepare-dogs.R
Rscript --vanilla tutorial/data/prepare-red-knots.R
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R charr
Rscript --vanilla tutorial/downloads/bootstrap/main-examples/summarise-draws.R dogs
```

These commands prepare the three datasets and recalculate the reported intervals from retained bootstrap draws. For fresh point fits and figure scripts, follow the [Data and code page](https://itchyshin.github.io/gllvm_integration/downloads.html).

Manuscript sources and PDFs are maintained locally and excluded from Git.
