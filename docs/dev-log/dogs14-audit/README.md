# Fourteen-score dog source and data audit

Status: S0 inventory, completed 2026-09-22. This report contains source pointers and aggregate counts only; it contains no dog identifiers, dates, or raw records. The authorised extract remains local and ignored.

## Authoritative manuscript source

The editing source supplied for this task is `/Users/z3437171/.codex/attachments/4c27c541-6896-46f6-9229-13a24dc57728/Pasted text.txt` (SHA-256 `e75388ab1e845006c677c9b2b5665a91c9c1b315556d3a9b0d0364c3282687ef`) together with `/Users/z3437171/Downloads/GLLVMs_for_Behavioural_Syndromes_2.pdf` (SHA-256 `36f4d328f2e02c43247ea98d3c9514701d48d24110424bfd6f1b0d65265b4be5`). The text and PDF agree on the current four-score dog example and its reported values. The attached source is a single-file manuscript; the PDF renders the dog subsection as Section 3.2, Table 3 and Figure 3.

The local modular working copy is `MS/revision-2026-09-07/main.tex` plus `dogs-example.tex`, `dogs-results.tex` and `dogs-caveats.tex`. It is assembled from inputs and has a different surrounding context from the supplied single-file source. Do not use it as the authority for this revision. Preserve the supplied wording outside the dog subsection and only revise the summary, rank-choice pointer, practical-considerations sentence and figure references if the new dog result requires it. Mark changed manuscript prose with `\rev{}`. `MS/` is private and ignored; no manuscript file belongs in a public commit.

### Current dog passages and dependencies in the supplied source

| Location in supplied text | Current content | Consequence of a 14-score result |
|---|---|---|
| Lines 122 and 150 | Summary and introduction mention the four-trait dog contrast (chasing repeatability 0.73 and communality 0.11). | Revisit only the dog-specific summary claim if new qualified results replace it. |
| Lines 539–541 | Worked-examples overview states the examples use four traits illustratively, points readers to an online 14-trait example, and references the random-slope appendix. | Update the four-trait rationale and link only once the online 14-score lesson exists. |
| Lines 592–600 | Dog subsection describes 100 dogs, 900 annual rows, selects four scores, gives their zero counts, says the 14-score version is online, and states score-specific linear year effects and rank one. | Replace this specifically if the 14-score analysis passes its rank and observation-model gates; retain the red-knot section and the paper's mathematical core. |
| Lines 604–605, 611–644 | Four-score dog interpretation, dog table, and `figure3-dogs.pdf` / `fig:dogs` correlation figure. | Replace estimates and references together; do not mix four-score estimates with new rank or interval results. |
| Lines 647 onward | Practical considerations include Gaussian approximation, temporal residual dependence and limits on interpretation. | Reconcile these caveats with the 14-score diagnostics, without removing relevant existing limits. |

The manuscript's existing dog figure reference is `figure3-dogs.pdf`, label `fig:dogs`; the table is label `tab:dogs`. The current discussion refers to Figures 1–3 elsewhere; renumber or rename only after compiling the authoritative single-file manuscript and checking all cross-references. Existing local modular dog files also reference `figure3-dogs.pdf`; that is a separate assembly and should not silently overwrite the supplied one-file source.

## Data freeze and observed support

Input: ignored local file `analysis/data/dogs.csv`; SHA-256 `6990e9aa38751a0e19836bfdc3192579685de51d56fcda1dac3c2b8fe3fbecac`. This matches the checksum hard-coded in `analysis/10_freeze_dogs.R`. The current file has 900 rows, 100 distinct `subject_id` values, exactly nine records per dog, study years 0 through 8 with 100 records each, and no duplicate dog-by-year keys. All 14 composite scores are observed in every row: 12,600 observed score values. `record_date` is present in the source but is not part of the stated analysis key or mean model.

`trait-audit.csv` records score order, source column, readable label, observed count, zero count and zero percentage. `nonzero-by-year.csv` contains aggregate non-zero counts by year and score (126 cells). It contains no individual-level information. Every score has at least one non-zero observation in every year. The two sparsest scores still have few positive observations per year: owner-directed aggression ranges from 3 to 14 positive records out of 100 per year; stranger-directed fear ranges from 14 to 27. Thus the Gaussian working model has a substantial mass at zero for some scores, and rank stability or optimizer success alone cannot settle whether its interpretation is useful.

The three largest exact-zero proportions are owner-directed aggression (91.1%), stranger-directed fear (80.3%) and dog rivalry (73.2%). These are observed data features, not a prespecified automatic exclusion threshold. Inspect their distributions and influence on B and W conclusions during the observation-model gate.

## Tutorial consistency inventory before the new lesson

The current online tutorial has a single website configuration at `tutorial/_quarto.yml`. The existing `tutorial/dogs.qmd` is an executable-looking but saved-output-based four-score lesson; it currently says that rank one is prescribed and does not compare ranks. It reports four-score tables, figures, fixed effects and intervals. Keep it as the first dog fit as specified in the plan, then add a distinct 14-score chapter.

| Surface | Current state | Required consistency update for the new lesson |
|---|---|---|
| `tutorial/index.qmd` | Describes eleven chapters, four-score Dogs lesson, and model-building route. | Add the 14-score chapter and explain its role after rank choice. Update lesson counts and paths. |
| `tutorial/_quarto.yml` | Sidebar and navbar list dogs and complexity but no 14-score chapter. | Add one link in the requested learning order: after rank choice and before the reaction-norm extension; keep navigation consistent across sidebar and navbar. |
| `tutorial/preparation.qmd` | Reports only four dog scores in its data summary. | Add 14-score counts and explain zero support, keeping restricted data acquisition/withholding language intact. |
| `tutorial/dogs.qmd` | Complete four-score paired `glmmTMB`/`gllvmTMB` teaching fit and results. | Preserve as the introductory small example; add an explicit next-step link to the 14-score rank lesson. |
| `tutorial/complexity.qmd` | Teaches a generic small rank grid; code example uses ranks 0–1, with conceptual rank 0–3 table. | Link the empirical 14-score rank selection and make clear the two levels are selected separately. |
| `tutorial/diagnostics.qmd` and `tutorial/uncertainty.qmd` | General checks and conditional intervals, principally calibrated to existing red-knot/four-score outputs. | Add or link 14-score diagnostics and explain rank-conditional uncertainty; do not imply intervals cover rank selection. |
| `tutorial/ordination.qmd` | General ordination explanation. | Link B and W selected-model dog ordinations; state axes can differ by level and sign/rotation has no direct interpretation. |
| `tutorial/downloads.qmd` | Lists current four-score outputs and protected input policy. | Add only regenerated 14-score scripts, aggregate outputs, figures, ledgers, and source acquisition instructions; do not publish `dogs.csv`. |
| `tutorial/report-reproduce.qmd` | Reports the current four-score fit and commands. | Add reproducible 14-score workflow and audit/reporting language while preserving the four-score commands. |

The existing figure/code design in the Ortega overview is a layout reference only. Its described workflow averages repeated dog years and models only between-dog structure, so it is not evidence or a substitute for this two-level analysis.

## Scope and open analysis gates

This source/data audit does not establish which ranks are supported, whether a 14-score Gaussian working model gives a defensible interpretation, whether the fit is numerically healthy, or whether conditional intervals are stable. The next steps are the planned 3-model bounded smoke, all 16 separate `(d_B, d_W)` candidates with failures retained, and observation-model review. Only after those gates can the manuscript promotion decision be made. No bootstrap was run as part of this audit.

## Provenance

Aggregates were computed from the local ignored dog input on 2026-09-22 with base R. The source hash and row/key checks were verified directly; the score counts are in the two adjacent CSVs. The supplied manuscript and PDF hashes are recorded above. This audit does not copy the raw data or derive dog-specific summaries.
