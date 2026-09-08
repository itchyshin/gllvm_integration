# Superseded bootstrap artifacts

All smoke and pilot directories created before the generator correction on
2026-09-08 are retained for audit only. They used the incorrect row-vector
eigen factor `V sqrt(D)`, whose draw covariance is `D` rather than
`V D V'`; they are invalid for scientific use, forecast use, or interval
calculation.

This includes `pilot-20260907T182540.813770-18935` and all preceding
`smoke-*` directories. The repaired driver writes a new schema-version-3
manifest with covariance-recovery, acceptance-grid, memory-observation, and
seed-table evidence. No historical artifact is deleted.
