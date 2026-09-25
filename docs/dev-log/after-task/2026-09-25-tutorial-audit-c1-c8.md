## 1. Goal

Apply the eight tutorial fixes (C1 to C8) from the 2026-09-24 manuscript-versus-tutorial audit. Manuscript files, model fits and bootstrap outputs were out of scope.

## 2. Implemented

- C1: `dogs.qmd` no longer says the dog contrasts are not interval-backed. It now points to the complete interval table and names the one contrast whose interval excludes zero (excitability and attachment/attention seeking, 0.308; 0.114, 0.490).
- C2: `BOOTSTRAP-CAMPAIGN.md` gains a dog section: 8 September 2026, Totoro, R 4.5.3, glmmTMB 1.1.14, 1,993 of 2,000 refits retained, endpoint check passed for every reported target, five trainability covariance endpoints unstable and unreported. It explains that `dogs-legacy/` means carried over unchanged, not superseded. The folder was not renamed, because `tools/build_companion_bundle.py`, three pages and existing public links use that path. The `dogs.qmd` sentence now states the denominator it points to.
- C3: `dogs-fourteen.qmd` uses $y_{ijt}=\mu_t+\beta_t x_{ij}+u_{it}+e_{ijt}$ and defines each symbol; `ordination.qmd` uses $\boldsymbol\mu+\mathbf B\mathbf x_{ij}$, as in the manuscript.
- C4: `framework.qmd` gains a section on phenotypic correlation: $\boldsymbol\Sigma_P$, $\mathbf C_P$, the $r_P$ decomposition, the Figure 1 values, and two illustrative pairs showing that the weights need not sum to one.
- C5: `random-slopes.qmd` gains marginalised repeatability, the three Appendix B communalities (intercept, focal temperature, marginalised) and sex-specific communality. It states that the downloadable script does not compute them. The tutorial writes $\boldsymbol\Psi$ where Appendix B writes $\mathbf S$, following the main text.
- C6: `index.qmd` states that `gllvmTMB` is experimental and serves as the matched implementation check.
- C7: dog table headers now read "Within-dog communality" and "Within dogs".
- C8: `red-knots.qmd` describes the source experiments, cites Kok et al. (2019) and Mathot et al. (2020), and defines exploration as the proportion of observation time spent active. `dogs.qmd` names C-BARQ and the Golden Retriever Lifetime Study.

## 3a. Decisions and Rejected Alternatives

Did not rename `dogs-legacy/` (see C2). For C5, added definitions rather than new computed values, because computing them means changing and rerunning the extension script and its outputs. Did not cite `swafford2023behavior`: the 2026-09-23 reference ledger marks its author list as unresolved, and the page already links the dataset DOI. The exploration definition comes from the manuscript text; the raw `exploration` values lie in [0, 0.883], which fits a proportion, but no source codebook in the repository confirms it.

## 4. Files Touched

`tutorial/{dogs,dogs-fourteen,framework,index,ordination,random-slopes,red-knots}.qmd`, `tutorial/references.bib`, `tutorial/downloads/bootstrap/BOOTSTRAP-CAMPAIGN.md`, `tools/tutorial-audit/check_references.py` (citation set extended with DOI and issue assertions), and this note.

## 5. Checks Run

- `quarto render` of the full site: no warnings, about 24 s.
- `check_references.py --verify`: REFERENCE_AUDIT_PASS (5 entries, 5 citations).
- `check_consistency.py --verify`: CONSISTENCY_AUDIT_PASS.
- `check_rendered_links.py --verify`: RENDERED_LINKS_PASS (27 pages, 1,727 fragments).
- Served the site locally and inspected the new maths on the framework and random-slopes pages.
- `slop_check.py` on the four most edited files: 0 findings, 0 em dashes.

## 6. Tests of the Tests

The reference checker failed first, as designed, because the citation set changed. I then extended it with the verified DOIs. The visual check caught a long inline formula that ran off the page at narrow width; it is now display maths.

## 7a. Issue Ledger

C1 to C8 addressed. `tools/check_manuscript_tutorial_notation.py` fails before any check runs because it reads `tutorial/charr.qmd`, which is also absent on `main`. This is a pre-existing fault and was not changed.

## 8. Consistency Audit

The dog counts in the new campaign section match `analysis/results/bootstrap/campaign-20260908-r45-deadfix/endpoint_stability.csv` (1,993 accepted draws; 5 of 92 dog rows unstable) and `docs/dev-log/jae-completion/COMPLETION.md` (2,000 raw calls, R 4.5.3). The C1 claim was checked against all six contrast intervals in the dog table.

## 9. What Did Not Go Smoothly

A relative path to `slop_check.py` failed again; absolute paths fixed it. The first draft of C6 said `gllvmTMB` was not on CRAN, which I had not verified, so I removed it.

## 10. Known Residuals

Changes are committed on `claude/tutorial-audit-c1-c8` but not pushed or deployed. The five manuscript-side B items, the A items and the D items remain the author's.

## 11. Team Learning

When a checker keeps a closed list, extend it with the same evidence the ledger used (here, DOIs), not just the new key names.

## 12. Cross-Product Coverage

Covers the tutorial pages and the campaign note named above. This does NOT cover the manuscript, the red-knot interval table suggested in B5, fresh fits, or the live Pages deployment.
