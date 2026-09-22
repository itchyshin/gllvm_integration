#!/usr/bin/env python3
"""First-pass 4 x 4 rank grid, retaining every attempt and fit receipt.

The smoke receipt establishes the runtime forecast.  This script has an
overall 25-minute fitting budget and a three-minute per-candidate cap.  If
the measured runtime overruns the forecast, it stops before another fit.
"""

import csv
import datetime as dt
import os
import pathlib
import subprocess
import sys
import time


ROOT = pathlib.Path(__file__).resolve().parents[2]
STAMP = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
OUT = ROOT / "analysis" / "cache" / "dogs14" / f"grid-{STAMP}"
OUT.mkdir(parents=True, exist_ok=False)
SCRIPT = ROOT / "analysis" / "dogs14" / "fit_candidate.R"
PER_FIT_LIMIT = 180
OVERALL_LIMIT = 25 * 60
env = os.environ.copy()
env.update(
    OPENBLAS_NUM_THREADS="1",
    OMP_NUM_THREADS="1",
    MKL_NUM_THREADS="1",
    VECLIB_MAXIMUM_THREADS="1",
    RCPP_PARALLEL_NUM_THREADS="1",
)

rows = []
start_all = time.monotonic()
for d_b in range(4):
    for d_w in range(4):
        remaining = OVERALL_LIMIT - (time.monotonic() - start_all)
        if remaining < 15:
            print("Overall grid budget reached; remaining candidates are unattempted.", flush=True)
            break
        label = f"B{d_b}_W{d_w}"
        command = ["Rscript", str(SCRIPT), str(d_b), str(d_w), str(OUT)]
        start = time.monotonic()
        try:
            result = subprocess.run(
                command,
                cwd=ROOT,
                env=env,
                capture_output=True,
                text=True,
                timeout=min(PER_FIT_LIMIT, remaining),
                check=False,
            )
            status = "exited" if result.returncode == 0 else "error"
            code = result.returncode
            stdout, stderr = result.stdout, result.stderr
        except subprocess.TimeoutExpired as exc:
            status, code = "timeout", ""
            stdout, stderr = exc.stdout or b"", exc.stderr or b""
            if isinstance(stdout, bytes):
                stdout = stdout.decode("utf-8", errors="replace")
            if isinstance(stderr, bytes):
                stderr = stderr.decode("utf-8", errors="replace")
        elapsed = time.monotonic() - start
        (OUT / f"{label}.stdout.log").write_text(stdout)
        (OUT / f"{label}.stderr.log").write_text(stderr)
        row = dict(
            candidate=label,
            d_B=d_b,
            d_W=d_w,
            status=status,
            exit_code=code,
            elapsed_seconds=round(elapsed, 3),
            limit_seconds=PER_FIT_LIMIT,
            receipt_exists=(OUT / f"{label}.receipt.rds").exists(),
            fit_exists=(OUT / f"{label}.fit.rds").exists(),
        )
        rows.append(row)
        with (OUT / "attempts.csv").open("w", newline="") as handle:
            writer = csv.DictWriter(handle, fieldnames=list(row))
            writer.writeheader()
            writer.writerows(rows)
        print(f"{label}: {status} after {elapsed:.1f} s", flush=True)
    else:
        continue
    break

print(f"Grid output: {OUT}", flush=True)
complete = len(rows) == 16 and all(r["status"] == "exited" for r in rows)
if complete:
    (OUT.parent / "latest-grid-path.txt").write_text(str(OUT) + "\n")
sys.exit(0 if complete else 1)
