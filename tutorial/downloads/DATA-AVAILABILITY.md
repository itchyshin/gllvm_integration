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
| Dogs | `analysis/data/dogs.csv` | The project record identifies a Swafford et al. (2023) Behaviour Data Commons extract, DOI [10.62291/UBOQ4994](https://doi.org/10.62291/UBOQ4994). The Foundation requires qualified academic users to agree to its [data-use agreement](https://datacommons.morrisanimalfoundation.org/faq/what-are-terms-data-use-agreement), which sets publication and permitted-use conditions; it is not a public redistribution licence. Use that route for an authorised copy and do not re-host the raw rows in a repository or Zenodo archive. |
| Arctic charr | `data/fish/Data.xlsx` | Dellinger et al. (2025), DOI [10.1016/j.anbehav.2025.123077](https://doi.org/10.1016/j.anbehav.2025.123077), deposited the official source at Dryad, DOI [10.5061/dryad.xgxd254q2](https://doi.org/10.5061/dryad.xgxd254q2), under CC0. This local workbook remains withheld until it is re-downloaded from Dryad and its checksum and contents are verified against the retained analysis. The local composite identifier is an analysis rule, not an assertion about biological identity. |
| House sparrows | `data/Prospective Datasets/House Sparrows 2023/1-s2.0-S0376635723000955-mmc1.xlsx` | The workbook is associated with Kimball and Lattin (2023), DOI [10.1016/j.beproc.2023.104913](https://doi.org/10.1016/j.beproc.2023.104913). Obtain it through the article's supplementary-material route only after checking the current terms. |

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
point summaries, bootstrap engineering records, or aggregate covariance,
correlation, and repeatability figures. Empirical response-distribution and
row-level diagnostic figures remain local until the relevant checks are done.
