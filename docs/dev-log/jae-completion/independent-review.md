# Independent scientific review — retained receipt

Reviewer: Rose, explicit Astra scientific-review lane, 2026-09-06. Root records the returned verdicts here; this is not a self-review claim.

The main local-draft review found no scientific blocker after the stated corrections. It independently checked all eight manuscript table rows against the selected CSVs at three decimals, reconstructed repeatability within 6.2e-16, and checked core cross-engine covariance differences below4.5e-6. The random-slope centring/crossing/reference qualifications and retained simulation warning denominators were confirmed.

The review identified a final stale download label: model_diagnostics.csv contains historical initial fits, not all selected fits. Root labelled it historical and directs readers to acceptance.csv for the current selected diagnostic verdicts.

A separate review of the new empirical diagnostic script confirmed the fixed-effect marginal means, sqrt(VB+VW) scaling and dependent-descriptive interpretation. All12084 residual rows were finite; the QQ figure supported the BMR upper-tail, dog-chasing compressed-tail and charr exit-time asymmetry descriptions. It identified R subset data-masking in the dataset filter. Root replaced the filter with explicit covs$ columns and regenerated the figures/CSV. Current numerical outputs were unaffected because the trait sets are distinct.

Review boundaries: these checks establish numerical health, accurate transfer and appropriate descriptive qualifications. They do not validate Gaussian adequacy, temporal independence, interval calibration or causal interpretation. Submission and owner decisions remain outside the local checked-draft verdict.
