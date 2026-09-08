# Superseded bootstrap artifacts

Directory timestamps are not evidence-status labels: directories use local
time, whereas manifests record UTC time and frozen hashes. Superseded
directories are retained for audit only and must not be used for a campaign,
an interval calculation, or a runtime estimate.

## Current bounded engineering records

The current source-locked pilot is
pilot-20260908T063457.648164-46370. It uses schema version 4, retains 50 raw
calls for 20 nominal generated data sets per example, and has 40 eligible
refits. Its simulate-refit receipt, target grids, source hashes, and measured
forecast are engineering evidence only; they do not provide intervals or
coverage evidence.

The current separately retained gllvmTMB timing receipt is
gllvm_timing_smoke-20260908T064527.700833-63323. It has ten completed timing
calls and an explicit timing-only boundary. It is not a paired concordance
result and is not an interval calculation.

## Retained historical records

Pilot-20260907T182540.813770-18935 and its preceding smoke directories used an
incorrect row-vector eigen factor V sqrt(D), whose draw covariance is D rather
than V D V transpose. They are invalid for scientific use, forecast use, or
interval calculation.

Pilot-20260907T184921.990597-54637 and
pilot-20260907T191133.878232-88257 used the repaired generator but their
frozen specifications and point-fit hashes do not match the current campaign
state. The latter also predates the declared W-dispersion correction. The
former current pilot, pilot-20260907T224453.047000-20884, and the subsequent
smoke and pilot directories through pilot-20260908T061550.090859-24447 are
superseded by the final schema-4 source and data hash contract.

The earlier gllvmTMB timing receipts are likewise retained only for audit
because they predate the final six-file frozen contract. The directory
gllvm_timing_smoke-20260908T064242.788971-58343 is a failed partial run: its
driver stopped at a manifest syntax error before a manifest could be written.
It contains no usable timing evidence.

No historical artifact is deleted. The current records above, the immutable
source locks, and the explicit approval gate are the only retained inputs to a
future full campaign.
