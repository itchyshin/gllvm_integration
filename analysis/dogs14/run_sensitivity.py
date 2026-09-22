#!/usr/bin/env python3
"""Single-threaded, capped 11-score matched-rank sensitivity fit."""

import datetime as dt
import os
import pathlib
import subprocess
import sys
import time


ROOT = pathlib.Path(__file__).resolve().parents[2]
if len(sys.argv) != 2:
    raise SystemExit("Usage: run_sensitivity.py grid-directory")
source = pathlib.Path(sys.argv[1]).resolve() / "B3_W3.fit.rds"
if not source.is_file():
    raise SystemExit(f"Missing B3_W3 source fit: {source}")
stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
out = ROOT / "analysis" / "cache" / "dogs14" / f"sensitivity11-{stamp}"
out.mkdir(parents=True, exist_ok=False)
limit = 180
env = os.environ.copy()
env.update(
    OPENBLAS_NUM_THREADS="1", OMP_NUM_THREADS="1", MKL_NUM_THREADS="1",
    VECLIB_MAXIMUM_THREADS="1",
)
command = ["Rscript", str(ROOT / "analysis" / "dogs14" / "sensitivity_11.R"), str(source), str(out)]
start = time.monotonic()
try:
    result = subprocess.run(command, cwd=ROOT, env=env, text=True,
                            capture_output=True, timeout=limit, check=False)
    status = "exited" if result.returncode == 0 else "error"
    stdout, stderr = result.stdout, result.stderr
except subprocess.TimeoutExpired as exc:
    status = "timeout"
    stdout, stderr = exc.stdout or b"", exc.stderr or b""
    if isinstance(stdout, bytes):
        stdout = stdout.decode("utf-8", errors="replace")
    if isinstance(stderr, bytes):
        stderr = stderr.decode("utf-8", errors="replace")
elapsed = time.monotonic() - start
(out / "stdout.log").write_text(stdout)
(out / "stderr.log").write_text(stderr)
(out / "process.txt").write_text(
    f"status={status}\nelapsed_seconds={elapsed:.3f}\ntimeout_seconds={limit}\n"
)
print(f"11-score sensitivity: {status} after {elapsed:.1f} sec; output {out}", flush=True)
if stdout:
    print(stdout, flush=True)
if stderr:
    print(stderr, file=sys.stderr, flush=True)
sys.exit(0 if status == "exited" else 1)
