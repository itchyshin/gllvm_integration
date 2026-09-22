#!/usr/bin/env python3
"""Five-minute, single-threaded local paired point fit, with retained logs."""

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
parser.add_argument("d_B", type=int)
parser.add_argument("d_W", type=int)
parser.add_argument("--optimizer", choices=("nlminb", "BFGS"), default="nlminb")
parser.add_argument("--timeout", type=int, default=300)
args = parser.parse_args()
if args.timeout <= 0 or args.timeout > 300:
    parser.error("Point check timeout must be 1–300 seconds.")
grid = args.grid_dir.resolve()
stamp = dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")
out = ROOT / "analysis" / "cache" / "dogs14" / f"gllvm-point-{stamp}-B{args.d_B}_W{args.d_W}-{args.optimizer}"
out.mkdir(parents=True, exist_ok=False)
env = os.environ.copy()
env.update(OPENBLAS_NUM_THREADS="1", OMP_NUM_THREADS="1", MKL_NUM_THREADS="1",
           VECLIB_MAXIMUM_THREADS="1")
command = ["Rscript", str(ROOT / "analysis" / "dogs14" / "gllvm_point_check.R"),
           str(grid), str(args.d_B), str(args.d_W), str(out), args.optimizer]
start = time.monotonic()
try:
    result = subprocess.run(command, cwd=ROOT, env=env, capture_output=True,
                            text=True, timeout=args.timeout, check=False)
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
    f"status={status}\nelapsed_seconds={elapsed:.3f}\ntimeout_seconds={args.timeout}\n"
    f"optimizer={args.optimizer}\n"
)
print(f"gllvmTMB point B{args.d_B}_W{args.d_W}: {status} after {elapsed:.1f} sec; {out}")
if stdout:
    print(stdout)
if stderr:
    print(stderr, file=sys.stderr)
sys.exit(0 if status == "exited" else 1)
