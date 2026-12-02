# Inputs for Figure 4

These files are the minimum inputs used by `../make-figure-4.R` to redraw the
ten-score dog ordination, communality, and repeatability panels. The figure
shows between-dog conditional scores (100 rows) and within-dog conditional
scores (900 rows) from the selected three-axis model. Dog identifiers and
fitted model objects are not included. Score rows at the two levels were
shuffled independently after export; no source-record order is retained. The
score rows are still derived from
the dog data and should be treated as pseudonymous study data; this repository
copy is a private review artifact until the Foundation's prepublication review
is complete.

Loadings and conditional scores were exported after separate orthogonal
varimax rotations of the between- and within-dog loading matrices. The figure
uses the corresponding rotated loadings and scores. Each arrow is the loading
multiplied by five, matching the figure convention. Number labels refer to the
trait key. These two-dimensional panels are projections of a three-axis fit.

Communality and repeatability values and their pointwise percentile limits are
aggregate summaries of the archived parametric-bootstrap campaign. The plot
script reads those summaries; it does not reproduce the bootstrap. Each table
retains 1,095 paired refits. The intervals are conditional on the selected
model and numerical retention rule. Their nominal coverage has not been
validated.

| File | Contents | SHA-256 |
|---|---|---|
| `dogs-figure4-scores-id-free.csv` | 100 between-dog and 900 within-dog conditional score rows, with no dog ID column and independently shuffled row order by level | `2f54734225beced6375c2851718f1f6c09b57a59b04c0cafa52d5e985a5fd58b` |
| `dogs-figure4-loadings.csv` | Three rotated loading axes for each trait at both levels | `8fb6382e71e8b6ec489f6fd45f6e57a51f328c3b1d41259e274ee5a409591762` |
| `dogs-figure4-trait-key.csv` | Numeric labels, internal trait codes and readable trait names | `75790c63a093d850e8eb3b1379d23d24550cdd7cd4e17f3125a49da955c8c143` |
| `dogs-figure4-communalities.csv` | Point estimates and paired-bootstrap limits by trait and level | `6d1e37079f475e3653261afe9c2d400fffa571b1492c442a452c7f3ece357593` |
| `dogs-figure4-repeatability.csv` | Point estimates and paired-bootstrap limits by trait | `5a361b5a37154943da067bf7a481b6083f965f2488568541afc5d544e3ed751c` |

The scores and loadings are derived from the author-review 3/3 point fit. The
stored extraction receipt records positive Hessian checks, exact covariance
reconstruction after rotation, and close agreement between `glmmTMB` and
`gllvmTMB` shared covariance matrices. This gallery plot uses the recorded
`glmmTMB` score/loading representation. It does not independently refit either
package.

The local provenance replay compared these bundled inputs with the author-
review assets by SHA-256. Source hashes were: score-coordinate object
`7b2921669ca8d3b357b50453822eb38a45e5c16b49aea08fb39396ce72a7452b`, loading
table `8fb6382e71e8b6ec489f6fd45f6e57a51f328c3b1d41259e274ee5a409591762`,
extraction receipt
`f397860e4fc5ec5fc3381ae8900cce2c8487871e82bf2dcf3054e1a514306164`, and
trait key `5e4d1de8b1b64039c79a4cb9c2dcd9136165c7a6d5c631d3c77b8d599134d84a`.

The bundled dog data and derived outputs require the citation, acknowledgment,
funding statement and prepublication review described in
[`tutorial/downloads/DATA-AVAILABILITY.md`](../../DATA-AVAILABILITY.md).
