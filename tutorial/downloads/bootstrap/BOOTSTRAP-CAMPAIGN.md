---
toc: false
---

# Available-response red-knot bootstrap: retained outcome

This record accompanies the red-knot worked example. It records the computation that produced its conditional percentile intervals. It is not a coverage study and it does not validate the missingness assumption.

## What was fitted

The analysis retained 464 periods from 58 birds and 1,779 observed responses: 464 body-mass, 464 gizzard-mass, 387 basal-metabolic-rate, and 464 exploration values. The 77 missing basal-metabolic-rate cells were retained as missing in every simulated and refitted data set. The model did not impute them or model why they were absent.

The primary model was a Gaussian `glmmTMB` rank-one `rr() + diag()` covariance model at both the bird and occasion levels, with `dispformula = ~ 0`. Each generated data set used fresh between-bird and within-period Gaussian variation, then restored the exact observed-response mask before refitting. An eligible draw required convergence code zero, finite objective and gradient, gradient at most 0.01, a computed positive-definite Hessian, and successful covariance reconstruction.

## Retained campaign receipt

The current common-policy campaign combines three independent L'Ecuyer seed streams run on Totoro. It generated 3,300 simulated data sets and retained 2,196 Hessian-qualified refits. The complete receipt, selected target draws, all optimizer attempts, source-mask hashes, and failure ledger are downloadable from the companion bundle.

The 95% percentile intervals describe the distribution among these retained refits conditional on the fitted Gaussian model, trait set, rank, mean model, observation schedule, response mask, and numerical eligibility rule. They do **not** establish nominal frequentist coverage, demonstrate that missing BMR is ignorable, or identify a biological mechanism.

## Endpoint check

The stated endpoint check compared interval limits from the first 1,500 qualified refits with all retained refits. It passed for every reported correlation, B-minus-W contrast, repeatability, covariance, and between-level communality entry. The upper limit for within-individual body-mass communality did not meet that check. Its interval remains in the machine-readable ledger for transparency, but it should not be used for inference.

The point fit, interval inputs, full failure ledger, and endpoint calculation are separate files so readers can audit them without rerunning the campaign. The paired `gllvmTMB` work remains an implementation check, not a competing primary interval analysis.

## Dog bootstrap: retained outcome

The dog intervals in the worked example and in the manuscript's Table 2 come from an earlier campaign, run on Totoro on 8 September 2026 under R 4.5.3 and `glmmTMB` 1.1.14. The dog model and data did not change in the later red-knot revision, so this campaign was not rerun. Its two interval ledgers sit in the `dogs-legacy/` folder. Here "legacy" means *carried over unchanged from the earlier campaign*, not superseded: these are the current dog intervals.

The campaign generated 2,000 simulated dog data sets from the fitted rank-one `rr() + diag()` model and retained 1,993 refits that passed the eligibility rule. The endpoint check compared the first 1,500 retained refits with all 1,993. It passed for every reported correlation, B-minus-W contrast, repeatability and communality. Five ancillary covariance endpoints, all involving trainability, did not meet it; they are not reported on the tutorial pages.

As for red knots, these 95% percentile intervals are conditional on the fitted Gaussian model, the four selected scores, their standardisation, the linear year adjustment, the prescribed rank and the retained-refit rule. They are not a coverage result.
