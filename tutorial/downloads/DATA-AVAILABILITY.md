# Data availability and acquisition

## Public-release boundary

This tutorial publishes the scripts, frozen specifications, aggregate result
tables, and non-row-level figure sources used to explain the analyses. It does
not distribute the raw empirical input files or empirical row-level residual
derivatives. Their local presence during development is not evidence that they
may be redistributed. They are withheld from the tracked public source tree,
the public site, and the reproducibility archive because their source records
do not all grant public redistribution.

The expected locations below are retained in the code so that a reader who has
obtained an authorised copy can reproduce the preparation steps. Before doing
so, confirm the source's current access and reuse terms, preserve its citation,
and compare the file structure and row accounting with the public data audits.

| Example | Expected relative input | Source record and reader action |
|---|---|---|
| Red knots | `data/bird/knot_data.csv` | The local file combines two component records. The Kok et al. (2019) gizzard/exploration component is archived at Dryad, DOI [10.5061/dryad.dn28cn6](https://doi.org/10.5061/dryad.dn28cn6), under CC0. The Mathot et al. (2020) body-mass, BMR, activity and feeding component is publicly described at [OSF `uswk7`](https://osf.io/uswk7/), but its record has no explicit licence metadata. The compiled file is therefore withheld: request an authorised copy from the data holder or original study contact and retain both source citations with any reuse. |
| Dogs | `analysis/data/dogs.csv` | The project record identifies a Swafford et al. (2023) Behaviour Data Commons extract, DOI [10.62291/UBOQ4994](https://doi.org/10.62291/UBOQ4994). Qualified academic users must agree to the Foundation's [data-use terms](https://datacommons.morrisanimalfoundation.org/faq/what-are-terms-data-use-agreement). Its public summary says publication rights are not restricted, while requesting Foundation acknowledgement and a pre-publication manuscript review; read and follow the agreement itself before reuse. The summary is not a public redistribution licence for the raw rows. Obtain an authorised copy through the Data Commons and do not re-host the raw file in a repository or Zenodo archive. |

## Before an empirical rerun

1. Obtain the exact source file through an authorised route and preserve its
   citation and any licence or data-use conditions.
2. Create the parent directory in a clean clone if needed, then put the file
   at the expected relative path without changing its columns or identifiers.
3. Run the preparation script and compare its row counts, trait choices, and
   diagnostics with the published result tables.
4. If the supplied file differs from the one described by this tutorial, treat
   the resulting analysis as a new run and report the difference rather than
   silently replacing the displayed outputs.

This restriction does not withhold the tutorial's executable code, aggregate
point summaries, bootstrap records, or aggregate covariance, correlation, and
repeatability figures. The fourteen-score dog lesson also shows score-level
percentages of zero responses; the figure contains aggregate percentages only,
not individual dog records or scores. Empirical row-level response-distribution
plots and row-level diagnostic figures remain local.
