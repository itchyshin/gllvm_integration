# Superseded bootstrap artifacts

The directory timestamps are not evidence-status labels: they use local time,
whereas the manifests record UTC time and frozen hashes. All superseded smoke
and pilot directories are retained for audit only.

`pilot-20260907T182540.813770-18935` and its preceding `smoke-*` directories
used the incorrect row-vector eigen factor `V sqrt(D)`, whose draw covariance
is `D` rather than `V D V'`. They are invalid for scientific use, forecast use,
or interval calculation. The repaired driver writes a schema-version-3
manifest with covariance-recovery, acceptance-grid, memory-observation, and
seed-table evidence.

`pilot-20260907T184921.990597-54637` and
`pilot-20260907T191133.878232-88257` used the repaired generator, but their
frozen specifications and point-fit hashes do not match the current campaign
state. The latter also predates the declared-W-dispersion correction that made
the Charr extractor consistent with the frozen specification. Both are
audit-only; the campaign guard intentionally refuses to combine either with
the current source state. No historical artifact is deleted. The current valid
pilot is
`pilot-20260907T224453.047000-20884`; it has 20 nominal generated data sets
per example, 50 retained raw calls, and 40 accepted nominal refits. It is
engineering evidence only, not an interval or coverage result.
