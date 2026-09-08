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

`pilot-20260907T191133.878232-88257` used the repaired generator, but its
source lock predates the later declared-W-dispersion correction that made the
Charr extractor consistent with the frozen specification. It is retained for
audit, but the campaign guard intentionally refuses to combine it with the
current source state. The current valid pilot is
`pilot-20260907T224453.047000-20884`; it has 20 nominal generated data sets
per example, 50 retained raw calls, and 40 accepted nominal refits. It is
engineering evidence only, not an interval or coverage result.
