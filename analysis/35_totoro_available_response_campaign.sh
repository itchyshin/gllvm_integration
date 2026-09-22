#!/usr/bin/env bash
# Launch the red-knot available-response bootstrap on Totoro.  This runner is
# intentionally separate from the archived two-dataset complete-case campaign.
set -euo pipefail

workers=32
host="${TOTORO_HOST:-snakagaw@totoro.biology.ualberta.ca}"
socket="${TOTORO_SOCKET:-}"
remote_root=""
campaign_id=""
replicates=2000
seed_master=20260907
launch=0
approve=0

for arg in "$@"; do
  case "$arg" in
    --approve-campaign) approve=1 ;;
    --launch) launch=1 ;;
    --remote-root=*) remote_root="${arg#*=}" ;;
    --campaign-id=*) campaign_id="${arg#*=}" ;;
    --replicates=*) replicates="${arg#*=}" ;;
    --seed-master=*) seed_master="${arg#*=}" ;;
    --dry-run) ;;
    *) printf 'Unknown argument: %s\n' "$arg" >&2; exit 2 ;;
  esac
done

if (( ! launch )); then
  printf 'NO_REMOTE_CALL: add --approve-campaign --launch with a remote root and campaign id.\n'
  exit 0
fi
if (( ! approve )) || [[ -z "$remote_root" || "$remote_root" != /* || -z "$campaign_id" || "$campaign_id" == *'/'* ]]; then
  printf 'Refusing launch: explicit approval, absolute remote root, and slash-free campaign id are required.\n' >&2
  exit 2
fi
[[ "$replicates" =~ ^[1-9][0-9]*$ && "$replicates" -le 2000 ]] || { printf 'Replicates must be an integer in 1:2000.\n' >&2; exit 2; }
[[ "$seed_master" =~ ^[0-9]+$ ]] || { printf 'Seed master must be a positive integer.\n' >&2; exit 2; }
if [[ -z "$socket" || ! -S "$socket" ]]; then
  printf 'Refusing launch: TOTORO_SOCKET must name a live existing ControlMaster socket.\n' >&2
  exit 2
fi

root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)"
partition_check() {
  local i start end total=0
  for ((i=0; i<workers; ++i)); do
    start=$((i * replicates / workers + 1)); end=$(((i + 1) * replicates / workers))
    (( start <= end )) || return 1
    printf 'red_knots %d:%d\n' "$start" "$end"
    total=$((total + end - start + 1))
  done
  (( total == replicates ))
}

partition_check >/dev/null
ssh -S "$socket" -O check "$host" >/dev/null

# Copy the exact working analysis state, including private raw data and frozen
# fits, to a fresh private Totoro directory. Manuscript and rendered site files
# are excluded; this copy is compute-only and is not a public deployment.
tar -C "$root" --exclude='MS' --exclude='tutorial/_site' \
  --exclude='analysis/results/bootstrap' -czf - . |
  ssh -S "$socket" -o BatchMode=yes -o PasswordAuthentication=no \
    -o KbdInteractiveAuthentication=no -o PubkeyAuthentication=no "$host" \
    "set -e; test ! -e '$remote_root' || { echo REMOTE_ROOT_EXISTS >&2; exit 2; }; mkdir -p '$remote_root'; tar -xzf - -C '$remote_root'"

ssh -S "$socket" -o BatchMode=yes -o PasswordAuthentication=no \
  -o KbdInteractiveAuthentication=no -o PubkeyAuthentication=no "$host" \
  "bash -s -- '$remote_root' '$campaign_id' '$workers' '$replicates' '$seed_master'" <<'REMOTE'
set -euo pipefail
root="$1"; campaign="$2"; workers="$3"; replicates="$4"; seed_master="$5"
cd "$root"
export OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 MKL_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1
Rscript -e 'stopifnot(requireNamespace("glmmTMB", quietly=TRUE), requireNamespace("jsonlite", quietly=TRUE)); cat("RUNTIME_PASS ", R.version.string, " glmmTMB=", as.character(packageVersion("glmmTMB")), "\n", sep="")'
base="analysis/results/bootstrap/$campaign"
mkdir -p "$base/shards"
printf 'dataset,label,start,end,pid,exit_status\n' > "$base/worker_status.csv"

declare -a pids=() labels=()
cleanup() {
  local pid
  for pid in "${pids[@]:-}"; do kill "$pid" 2>/dev/null || true; done
  for pid in "${pids[@]:-}"; do wait "$pid" 2>/dev/null || true; done
}
trap cleanup HUP INT TERM
for ((i=0; i<workers; ++i)); do
  start=$((i * replicates / workers + 1)); end=$(((i + 1) * replicates / workers))
  label="$(printf 'red-knots-%02d' "$i")"
  out="$base/shards/$label"
  Rscript analysis/21_bootstrap_uncertainty.R --campaign-shard --datasets=red_knots --start="$start" --end="$end" --seed-master="$seed_master" --output-dir="$out" >"$base/$label.log" 2>&1 &
  pids+=("$!"); labels+=("$label,$start,$end")
done
status=0
for ((i=0; i<${#pids[@]}; ++i)); do
  if wait "${pids[$i]}"; then code=0; else code=$?; status=1; fi
  printf 'red_knots,%s,%s,%s,%s\n' "${labels[$i]//,/,}" "${pids[$i]}" "$code" >> "$base/worker_status.csv"
done
(( status == 0 )) || { printf 'CAMPAIGN_WORKER_FAILURE\n' >&2; exit 1; }
printf 'CAMPAIGN_SHARDS_PASS campaign=%s workers=%s\n' "$campaign" "$workers"
REMOTE

printf 'TOTORO_CAMPAIGN_COMPLETE remote_root=%s campaign=%s\n' "$remote_root" "$campaign_id"
