## 1. Goal

Add the package's stated citation consistently to the private manuscript and the public behavioural-syndrome tutorial.

## 2. Implemented

Added the `gllvmtmb2026` manual entry from the package citation page. The private manuscript cites it in the worked-examples implementation sentence, marked with the manuscript's violet `\\rev{}` convention. The public tutorial cites it where its `latent(..., unique = TRUE)` construction is explained and gives `glmmTMB`, its `rr()` extension, and `gllvmTMB` parallel citations where the matched implementations are introduced.

## 3a. Decisions and Rejected Alternatives

The tutorial has one shared bibliography rather than repeating a full bibliographic entry on every page. Its introduction and framework give readers a citation at the places where they choose and understand the two matched implementations. Downloads stays focused on inputs, code, retained outputs, and reproducibility. The manuscript retains `glmmTMB` as the primary empirical implementation and describes `gllvmTMB` as the matched companion implementation.

## 4. Files Touched

- ignored `MS/revision-2026-09-07/main.tex` and `references.bib`
- `tutorial/references.bib`, `_quarto.yml`, `index.qmd`, `framework.qmd`, and `downloads.qmd`
- phase snapshot and this report

## 5. Checks Run

- `latexmk -pdf -interaction=nonstopmode main.tex`: PASS; 19-page private PDF
- visual inspection of the revised worked-examples page: citation readable and violet revision marker has no collision
- native `quarto render`: PASS; 24 sources rendered
- rendered HTML scan: package citation and bibliography present on Start, Framework, and Downloads pages
- Start-page/sidebar inventory check: PASS; 13 teaching chapters agree, including Ordination
- `git diff --check`: PASS
- `python3 tools/verify_completion.py --check privacy`: PASS

## 6. Tests of the Tests

The source citation key is resolved by both BibTeX and Quarto's bibliography processor. The rendered PDF and HTML were inspected, so a source-level key without a visible reference would not pass this check. The site verifier extracts the sidebar chapter set and Start-page lesson links, then requires the same ordered set and chapter count; an isolated temporary copy with Ordination removed from the Start-page list is rejected.

## 7a. Issue Ledger

Resolved: the tutorial had package mentions but lacked the package's formal citation. An initial Downloads-page citation note was removed because it gave one engine undue prominence; the manuscript and tutorial now cite `gllvmTMB` alongside the `glmmTMB` implementation and its reduced-rank extension. The cross-product audit also found that the Start-page lesson inventory omitted the Ordination extension already present in the sidebar. The inventory, count, model-building route, and README are now aligned, and the site verifier fails when they diverge.

Deferred: the separate, source-locked paired `gllvmTMB` bootstrap concordance run and broader methodological validation remain separate work.

## 8. Consistency Audit

Both products identify the software as: Nakagawa (2026), *gllvmTMB: Fit Multivariate Models from Wide Response Data*, R package version 0.7.1, with the package website URL. The public site has no manuscript material; `MS/` remains ignored.

## 9. What Did Not Go Smoothly

The sandboxed Quarto launcher cannot probe macOS hardware. Rendering through the native environment succeeded and is the retained build evidence.

## 10. Known Residuals

The citation describes an R package and a methods paper in preparation. It does not imply that the package's separate methodological validation or the paired bootstrap concordance campaign is complete.

## 11. Team Learning

When a tutorial presents more than one implementation, its first technical explanation and its download/reuse page should cite each implementation explicitly.

## 12. Cross-Product Coverage

Covers the authorial manuscript and public tutorial citation record. It does not change empirical results, uncertainty estimates, data permissions, submission state, or package capabilities.
