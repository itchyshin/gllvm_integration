# Charr reader-code QA — 2026-09-06

Scope: `tutorial/charr.qmd` only.

The literal workbook-preparation code was executed without fitting: it verified one
`A` and one `B` record for every derived composite key and produced 2,312 retained
records, 1,184 composite identities, and 6,936 rows in `charr_long`.

The covariance-extraction code was executed against the accepted cached fits (no
refit): `charr_glmmTMB_W_dispersion.rds` and
`charr_gllvmTMB_nlminb_multistart3.rds`. It reproduced between-unit correlations
of -0.735, -0.825, and +0.681 and repeatabilities of 0.257, 0.302, and 0.289.
The largest matched total-covariance differences were below `5e-6` at both
levels. The full input and plot scripts were left as display-only expandable code;
no website render was run in this QA pass.
