#!/usr/bin/env python3
"""Time-limited, single-threaded smoke fits for the 14-score dog grid."""

import csv
import datetime as dt
import os
import pathlib
import subprocess
import sys
import time


ROOT = pathlib.Path(__file__).resolve().parents[2]
STAMP = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
OUT = ROOT / "analysis" / "cache" / "dogs14" / f"smoke-{STAMP}"
OUT.mkdir(parents=True, exist_ok=False)
SCRIPT = ROOT / "analysis" / "dogs14" / "fit_candidate.R"
LIMIT_SECONDS = 300
env = os.environ.copy()
env.update(
    OPENBLAS_NUM_THREADS="1",
    OMP_NUM_THREADS="1",
    MKL_NUM_THREADS="1",
    VECLIB_MAXIMUM_THREADS="1",
    RCPP_PARALLEL_NUM_THREADS="1",
)

rows = []
for d_b, d_w in ((0, 0), (1, 1), (3, 3)):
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
            timeout=LIMIT_SECONDS,
            check=False,
        )
        status = "exited" if result.returncode == 0 else "error"
        return_code = result.returncode
        stdout, stderr = result.stdout, result.stderr
    except subprocess.TimeoutExpired as exc:
        status = "timeout"
        return_code = ""
        stdout = exc.stdout or b""
        stderr = exc.stderr or b""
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
        exit_code=return_code,
        elapsed_seconds=round(elapsed, 3),
        limit_seconds=LIMIT_SECONDS,
        receipt_exists=(OUT / f"{label}.receipt.rds").exists(),
        fit_exists=(OUT / f"{label}.fit.rds").exists(),
    )
    rows.append(row)
    with (OUT / "attempts.csv").open("w", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(row))
        writer.writeheader()
        writer.writerows(rows)
    print(f"{label}: {status} after {elapsed:.1f} s", flush=True)

print(f"Smoke output: {OUT}", flush=True)
sys.exit(0 if all(row["status"] == "exited" for row in rows) else 1)
