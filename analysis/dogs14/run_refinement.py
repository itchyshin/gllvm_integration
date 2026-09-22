#!/usr/bin/env python3
"""Process-capped alternative-optimizer fit for one rank candidate."""

import argparse
import datetime as dt
import os
import pathlib
import subprocess
import sys
import time


ROOT = pathlib.Path(__file__).resolve().parents[2]
parser = argparse.ArgumentParser()
parser.add_argument("grid_dir", type=pathlib.Path)
parser.add_argument("candidate")
parser.add_argument("--input-file", type=pathlib.Path, default=None)
parser.add_argument("--seed", type=int, default=20260922)
parser.add_argument("--jitter", type=float, default=0)
parser.add_argument("--optimizer", choices=("BFGS", "nlminb"), default="BFGS")
parser.add_argument("--timeout", type=int, default=180)
args = parser.parse_args()
if not args.candidate.startswith("B") or "_W" not in args.candidate:
    parser.error("Candidate must be a Bx_Wy label.")
if args.timeout <= 0 or args.jitter < 0:
    parser.error("Timeout must be positive and jitter nonnegative.")
source = args.input_file if args.input_file is not None else args.grid_dir / f"{args.candidate}.fit.rds"
if not source.is_file():
    parser.error(f"Missing fitted input: {source}")
stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
out = ROOT / "analysis" / "cache" / "dogs14" / (
    f"refine-{stamp}-{args.candidate}-{args.optimizer}-seed{args.seed}-jitter{args.jitter:g}"
)
out.mkdir(parents=True, exist_ok=False)
label = f"{args.candidate}-{args.optimizer}-seed{args.seed}-jitter{args.jitter:g}"
command = [
    "Rscript",
    str(ROOT / "analysis" / "dogs14" / "refine_candidate.R"),
    str(source),
    str(out),
    label,
    str(args.seed),
    str(args.jitter),
    args.optimizer,
]
env = os.environ.copy()
env.update(
    OPENBLAS_NUM_THREADS="1",
    OMP_NUM_THREADS="1",
    MKL_NUM_THREADS="1",
    VECLIB_MAXIMUM_THREADS="1",
)
start = time.monotonic()
try:
    result = subprocess.run(
        command, cwd=ROOT, env=env, text=True, capture_output=True,
        timeout=args.timeout, check=False,
    )
    status = "exited" if result.returncode == 0 else "error"
    stdout, stderr = result.stdout, result.stderr
except subprocess.TimeoutExpired as exc:
    status = "timeout"
    stdout, stderr = exc.stdout or b"", exc.stderr or b""
    if isinstance(stdout, bytes):
        stdout = stdout.decode("utf-8", errors="replace")
    if isinstance(stderr, bytes):
        stderr = stderr.decode("utf-8", errors="replace")
seconds = time.monotonic() - start
(out / "stdout.log").write_text(stdout)
(out / "stderr.log").write_text(stderr)
(out / "process.txt").write_text(
    f"candidate={args.candidate}\nseed={args.seed}\njitter_sd={args.jitter}\n"
    f"optimizer={args.optimizer}\n"
    f"status={status}\nelapsed_seconds={seconds:.3f}\n"
    f"timeout_seconds={args.timeout}\n"
)
print(f"{label}: {status} after {seconds:.1f} sec; output {out}", flush=True)
if stdout:
    print(stdout, flush=True)
if stderr:
    print(stderr, file=sys.stderr, flush=True)
sys.exit(0 if status == "exited" else 1)
