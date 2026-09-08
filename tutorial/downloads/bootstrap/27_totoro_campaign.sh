#!/usr/bin/env bash
# Reviewed launcher for the user-approved campaign only.  It is a no-op until
# both --approve-campaign and --launch are present; --dry-run never calls ssh.
set -euo pipefail

usage() {
  printf '%s\n' "Usage: bash analysis/27_totoro_campaign.sh --dry-run"
  printf '%s\n' "   or: bash analysis/27_totoro_campaign.sh --approve-campaign --launch --remote-root=/absolute/path --campaign-id=NAME [--host=totoro]"
}

approve=0; launch=0; dry_run=0; host="totoro"; remote_root=""; campaign_id=""
for arg in "$@"; do
  case "$arg" in
    --approve-campaign) approve=1 ;;
    --launch) launch=1 ;;
    --dry-run) dry_run=1 ;;
    --host=*) host="${arg#*=}" ;;
    --remote-root=*) remote_root="${arg#*=}" ;;
    --campaign-id=*) campaign_id="${arg#*=}" ;;
    --help|-h) usage; exit 0 ;;
    *) printf 'Unknown argument: %s\n' "$arg" >&2; usage >&2; exit 2 ;;
  esac
done

range_check() {
  local n="$1" chunks="$2" label="$3" i start end total=0
  local -a seen
  for ((i=1; i<=n; ++i)); do seen[i]=0; done
  for ((i=0; i<chunks; ++i)); do
    start=$((i * n / chunks + 1)); end=$(((i + 1) * n / chunks))
    (( start <= end )) || { printf 'Empty %s partition\n' "$label" >&2; return 1; }
    printf '%s %d:%d\n' "$label" "$start" "$end"
    for ((j=start; j<=end; ++j)); do ((seen[j]+=1)); ((total+=1)); done
  done
  (( total == n )) || return 1
  for ((i=1; i<=n; ++i)); do (( seen[i] == 1 )) || return 1; done
}

partition_check() {
  range_check 2000 24 "dogs" >/dev/null
  range_check 2000 8 "red_knots" >/dev/null
  range_check 100 6 "gllvm_dogs" >/dev/null
  range_check 100 6 "gllvm_red_knots" >/dev/null
  printf 'CAMPAIGN_PARTITION_PASS primary_workers=32 gllvm_workers=12 memory_per_worker_gib=1.25 primary_memory_cap_gib=40\n'
}

if (( dry_run )); then
  partition_check
  range_check 2000 24 "dogs"
  range_check 2000 8 "red_knots"
  range_check 100 6 "gllvm_dogs"
  range_check 100 6 "gllvm_red_knots"
  printf '%s\n' 'NO_REMOTE_CALL: dry-run validates only deterministic partitions.'
  exit 0
fi

if (( !approve || !launch )); then
  printf '%s\n' 'NOOP: no remote call. Both --approve-campaign and --launch are required.'
  usage
  exit 0
fi
if [[ -z "$remote_root" || -z "$campaign_id" || "$remote_root" != /* || "$remote_root" == *"'"* || "$campaign_id" == *"/"* ]]; then
  printf '%s\n' 'Refusing launch: provide a quote-free absolute --remote-root and slash-free --campaign-id.' >&2
  exit 2
fi

# This is the only ssh call in this file. It executes only after the two
# explicit flags above, uses at most 32 primary workers and then at most 12
# gllvmTMB workers, and pins OpenBLAS to one thread per worker. ssh sends its
# command as one remote shell string, so quote the *remote* positional values
# explicitly; local argv quoting alone would split a path containing spaces.
printf -v remote_command 'bash -s -- %q %q' "$remote_root" "$campaign_id"
ssh "$host" "$remote_command" <<'REMOTE'
set -euo pipefail
root="$1"; campaign="$2"
cd "$root"
Rscript - <<'RUNTIME'
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))
frozen <- campaign_load_frozen(root)
runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB"))
cat("CAMPAIGN_RUNTIME_PASS ", paste(names(runtime), runtime, sep = "=", collapse = " "), "\n", sep = "")
RUNTIME
export OPENBLAS_NUM_THREADS=1
export OMP_NUM_THREADS=1
base="analysis/results/bootstrap/${campaign}"
mkdir -p "$base/glmm-shards" "$base/gllvm-shards"
launch_glmm() {
  local dataset="$1" start="$2" end="$3" name="$4"
  mkdir -p "$base/glmm-shards/$name"
  Rscript analysis/24_glmm_campaign_shard.R --dataset="$dataset" --start="$start" --end="$end" --output-dir="$base/glmm-shards/$name" --execute >"$base/glmm-shards/$name/worker.log" 2>&1 &
}
for ((i=0; i<24; ++i)); do start=$((i * 2000 / 24 + 1)); end=$(((i + 1) * 2000 / 24)); launch_glmm dogs "$start" "$end" "dogs-$(printf '%02d' "$i")"; done
for ((i=0; i<8; ++i)); do start=$((i * 2000 / 8 + 1)); end=$(((i + 1) * 2000 / 8)); launch_glmm red_knots "$start" "$end" "red-knots-$(printf '%02d' "$i")"; done
wait
Rscript analysis/25_aggregate_glmm_campaign.R --input-dir="$base/glmm-shards" --output-dir="$base/glmm-aggregate"
launch_gllvm() {
  local dataset="$1" start="$2" end="$3" name="$4"
  mkdir -p "$base/gllvm-shards/$name"
  Rscript analysis/26_gllvm_paired_concordance.R --mode=shard --dataset="$dataset" --start="$start" --end="$end" --output-dir="$base/gllvm-shards/$name" --glmm-targets="$base/glmm-aggregate/accepted_targets.csv" --glmm-simulator-receipts="$base/glmm-aggregate/simulator_receipts.csv" --glmm-provenance="$base/glmm-aggregate/glmm_provenance.csv" --execute >"$base/gllvm-shards/$name/worker.log" 2>&1 &
}
for ((i=0; i<6; ++i)); do start=$((i * 100 / 6 + 1)); end=$(((i + 1) * 100 / 6)); launch_gllvm dogs "$start" "$end" "dogs-$(printf '%02d' "$i")"; done
for ((i=0; i<6; ++i)); do start=$((i * 100 / 6 + 1)); end=$(((i + 1) * 100 / 6)); launch_gllvm red_knots "$start" "$end" "red-knots-$(printf '%02d' "$i")"; done
wait
Rscript analysis/26_gllvm_paired_concordance.R --mode=aggregate --input-dir="$base/gllvm-shards" --output-dir="$base/gllvm-aggregate"
REMOTE
