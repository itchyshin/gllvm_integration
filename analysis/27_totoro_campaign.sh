#!/usr/bin/env bash
# Reviewed launcher for the deferred campaign. It is inert until an explicit
# approval flag is paired with either a read-only capacity check or a launch.
set -euo pipefail

# The public download can live at analysis/, tutorial/downloads/, or
# tutorial/downloads/bootstrap/. Resolve the extracted project root without
# embedding a personal account or server path. A user who keeps the launcher
# elsewhere can set CAMPAIGN_ROOT explicitly.
resolve_script_root() {
  local script_dir candidate
  script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
  for candidate in "${CAMPAIGN_ROOT:-}" "$PWD" "$script_dir" "$script_dir/.." "$script_dir/../.." "$script_dir/../../.."; do
    [[ -n "$candidate" && -d "$candidate" ]] || continue
    candidate="$(cd -- "$candidate" && pwd -P)" || continue
    if [[ -f "$candidate/analysis/campaign_capacity_common.sh" && -f "$candidate/analysis/results/bootstrap/campaign-executor-lock-20260908.sha256" ]]; then
      printf '%s\n' "$candidate"
      return 0
    fi
  done
  return 1
}

if ! script_root="$(resolve_script_root)"; then
  printf '%s\n' 'Refusing to run: extract reproduction.zip or set CAMPAIGN_ROOT to its project root.' >&2
  exit 2
fi
readonly SCRIPT_ROOT="$script_root"
readonly TOTORO_HOST="${CAMPAIGN_TOTORO_HOST:-totoro}"
readonly TOTORO_SOCKET="${CAMPAIGN_TOTORO_SOCKET:-}"
readonly TOTORO_R_LIBS="${CAMPAIGN_TOTORO_R_LIBS:-}"
readonly TOTORO_CORE_CAP=150
readonly PRIMARY_WORKERS=32
readonly PAIRED_WORKERS=12
readonly PRIMARY_MEMORY_GIB=40
readonly SYSTEM_MEMORY_RESERVE_GIB=8
readonly -a SSH_REUSE=(
  -T
  -o "ControlPath=${TOTORO_SOCKET}"
  -o ControlMaster=no
  -o ControlPersist=no
  -o BatchMode=yes
  -o PasswordAuthentication=no
  -o KbdInteractiveAuthentication=no
  -o PubkeyAuthentication=no
  -o ConnectTimeout=15
)

usage() {
  printf '%s\n' "Usage: bash analysis/27_totoro_campaign.sh --dry-run"
  printf '%s\n' "   or: bash analysis/27_totoro_campaign.sh --self-test-capacity"
  printf '%s\n' "   or: bash analysis/27_totoro_campaign.sh --approve-campaign --capacity-check --remote-root=/absolute/path"
  printf '%s\n' "   or: bash analysis/27_totoro_campaign.sh --approve-campaign --launch --remote-root=/absolute/path --campaign-id=NAME"
}

approve=0; launch=0; capacity_check=0; dry_run=0; self_test_capacity=0; remote_root=""; campaign_id=""
for arg in "$@"; do
  case "$arg" in
    --approve-campaign) approve=1 ;;
    --launch) launch=1 ;;
    --capacity-check) capacity_check=1 ;;
    --dry-run) dry_run=1 ;;
    --self-test-capacity) self_test_capacity=1 ;;
    --remote-root=*) remote_root="${arg#*=}" ;;
    --campaign-id=*) campaign_id="${arg#*=}" ;;
    --help|-h) usage; exit 0 ;;
    *) printf 'Unknown argument: %s\n' "$arg" >&2; usage >&2; exit 2 ;;
  esac
done

range_check() {
  local n="$1" chunks="$2" label="$3" i j start end total=0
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
  (( PRIMARY_WORKERS == 32 && PAIRED_WORKERS == 12 && PRIMARY_WORKERS <= TOTORO_CORE_CAP && PAIRED_WORKERS <= TOTORO_CORE_CAP )) || {
    printf '%s\n' 'Invalid fixed worker plan.' >&2; return 1;
  }
  range_check 2000 24 "dogs" >/dev/null
  range_check 2000 8 "red_knots" >/dev/null
  range_check 100 6 "gllvm_dogs" >/dev/null
  range_check 100 6 "gllvm_red_knots" >/dev/null
  printf 'CAMPAIGN_PARTITION_PASS primary_workers=%d gllvm_workers=%d memory_per_worker_gib=1.25 primary_memory_cap_gib=%d core_cap=%d\n' \
    "$PRIMARY_WORKERS" "$PAIRED_WORKERS" "$PRIMARY_MEMORY_GIB" "$TOTORO_CORE_CAP"
}

check_local_executor_lock() {
  (
    cd "$SCRIPT_ROOT"
    shasum -a 256 -c analysis/results/bootstrap/campaign-executor-lock-20260908.sha256
  )
}

check_reusable_socket() {
  if [[ -z "$TOTORO_SOCKET" || ! -S "$TOTORO_SOCKET" ]]; then
    printf '%s\n' 'CAPACITY_WITHHELD: no live Totoro ControlMaster socket is configured; set CAMPAIGN_TOTORO_SOCKET to an existing socket. No connection attempted.' >&2
    return 75
  fi
  if ! ssh -S "$TOTORO_SOCKET" -O check "$TOTORO_HOST" >/dev/null 2>&1; then
    printf '%s\n' 'CAPACITY_WITHHELD: the existing Totoro ControlMaster socket is not usable; no new connection attempted.' >&2
    return 75
  fi
}

# The local and remote launch paths source exactly the same guard. This makes
# the no-network self-test exercise the numerical and process-identity rules
# that a remote capacity admission will use.
source "$SCRIPT_ROOT/analysis/campaign_capacity_common.sh"

if (( self_test_capacity )); then
  if (( approve || launch || capacity_check || dry_run )) || [[ -n "$remote_root" || -n "$campaign_id" ]]; then
    printf '%s\n' 'Refusing mixed self-test and execution flags.' >&2
    exit 2
  fi
  campaign_capacity_self_test
  campaign_cpu_sampler_self_test
  campaign_rss_guard_self_test
  printf '%s\n' 'CAPACITY_GATE_SELF_TEST_PASS'
  exit 0
fi

if (( dry_run )); then
  if (( approve || launch || capacity_check )); then
    printf '%s\n' 'Refusing mixed dry-run and execution flags.' >&2
    exit 2
  fi
  check_local_executor_lock
  partition_check
  range_check 2000 24 "dogs"
  range_check 2000 8 "red_knots"
  range_check 100 6 "gllvm_dogs"
  range_check 100 6 "gllvm_red_knots"
  printf '%s\n' 'NO_REMOTE_CALL: dry-run validates source lock and deterministic partitions only.'
  exit 0
fi

if (( launch && capacity_check )); then
  printf '%s\n' 'Choose either --capacity-check or --launch; launch repeats the capacity check itself.' >&2
  exit 2
fi
if (( !launch && !capacity_check )); then
  printf '%s\n' 'NOOP: no remote call. Use --dry-run, or provide explicit approval with a capacity check or launch.'
  usage
  exit 0
fi
if (( !approve )); then
  printf '%s\n' 'NO_REMOTE_CALL: explicit --approve-campaign is required before a live Totoro capacity check or launch.'
  exit 0
fi
if [[ -z "$remote_root" || "$remote_root" != /* || "$remote_root" == *"'"* ]]; then
  printf '%s\n' 'Refusing remote action: provide a quote-free absolute --remote-root.' >&2
  exit 2
fi
if (( launch )) && [[ -z "$campaign_id" || "$campaign_id" == *"/"* || "$campaign_id" == *"'"* ]]; then
  printf '%s\n' 'Refusing launch: provide a quote-free, slash-free --campaign-id.' >&2
  exit 2
fi
if (( capacity_check )) && [[ -n "$campaign_id" ]]; then
  printf '%s\n' 'A read-only capacity check does not accept --campaign-id.' >&2
  exit 2
fi
if [[ -n "$TOTORO_R_LIBS" && ( "$TOTORO_R_LIBS" != /* || "$TOTORO_R_LIBS" == *"'"* || "$TOTORO_R_LIBS" == *$'\n'* ) ]]; then
  printf '%s\n' 'Refusing remote action: CAMPAIGN_TOTORO_R_LIBS must be a quote-free absolute path.' >&2
  exit 2
fi

# Validate the local reviewed executor files before attaching to Totoro. The
# remote block repeats this check before it creates an output directory or
# starts a worker. This is a source-drift guard, not a supply-chain signature.
check_local_executor_lock
partition_check
check_reusable_socket

mode="capacity"
if (( launch )); then mode="launch"; fi
printf -v remote_command 'bash -s -- %q %q %q %q' "$remote_root" "$campaign_id" "$mode" "$TOTORO_R_LIBS"
ssh "${SSH_REUSE[@]}" "$TOTORO_HOST" "$remote_command" <<'REMOTE'
set -euo pipefail
root="$1"; campaign="$2"; mode="$3"; r_libs="$4"
readonly TOTORO_CORE_CAP=150
readonly PRIMARY_WORKERS=32
readonly PAIRED_WORKERS=12
readonly PRIMARY_MEMORY_GIB=40
readonly SYSTEM_MEMORY_RESERVE_GIB=8
if [[ -n "$r_libs" ]]; then export R_LIBS="$r_libs"; fi
cd "$root"

# Check source and runtime before any campaign directory or worker exists.
# This function is called again immediately before the paired phase, because
# the several-hour primary phase must not make a past preflight stand in for a
# current one.
check_source_runtime() {
  shasum -a 256 -c analysis/results/bootstrap/campaign-executor-lock-20260908.sha256
  Rscript - <<'RUNTIME'
root <- normalizePath(getwd(), mustWork = TRUE)
source(file.path(root, "analysis", "bootstrap_helpers.R"))
source(file.path(root, "analysis", "23_campaign_common.R"))
frozen <- campaign_load_frozen(root)
source_lock <- campaign_source_lock(root, frozen)
runtime <- campaign_check_runtime(root, frozen, c("R", "glmmTMB", "gllvmTMB"))
cat("CAMPAIGN_SOURCE_LOCK_PASS executor_lock_sha256=", campaign_executor_lock_sha256(root), "\n", sep = "")
cat("CAMPAIGN_RUNTIME_PASS ", paste(names(runtime), runtime, sep = "=", collapse = " "), "\n", sep = "")
RUNTIME
}

# Source the identical, executor-locked guard that passed the local tests.
# It rejects missing, newly observed or identity-changed processes rather than
# calculating CPU use from changing aggregate PID sets.
source "$root/analysis/campaign_capacity_common.sh"

initial_runtime_receipt="$(check_source_runtime)"
printf '%s\n' "$initial_runtime_receipt"
primary_capacity_receipt="$(campaign_capacity_snapshot primary "$PRIMARY_WORKERS")"
printf '%s\n' "$primary_capacity_receipt"

if [[ "$mode" == "capacity" ]]; then
  printf '%s\n' 'CAPACITY_CHECK_ONLY_PASS: no campaign directory or worker was created.'
  exit 0
fi

export OPENBLAS_NUM_THREADS=1
export OMP_NUM_THREADS=1
export MKL_NUM_THREADS=1
export VECLIB_MAXIMUM_THREADS=1
base="analysis/results/bootstrap/${campaign}"
mkdir -p "$base/glmm-shards" "$base/gllvm-shards"
executor_lock_sha256="$(shasum -a 256 analysis/results/bootstrap/campaign-executor-lock-20260908.sha256 | awk '{print $1}')"
git_head="$(git rev-parse HEAD 2>/dev/null || printf 'not-a-git-checkout')"
printf 'executor_lock_sha256=%s\ngit_head=%s\n' "$executor_lock_sha256" "$git_head" > "$base/capacity_receipt.txt"
printf '%s\n' "$initial_runtime_receipt" > "$base/preflight_receipts.txt"
printf '%s\n' "$primary_capacity_receipt" >> "$base/capacity_receipt.txt"
rss_guard_receipt="$base/rss_guard_receipts.tsv"
rss_guard_pid=""
rss_guard_identity=""
primary_rss_guard_status=0
printf 'phase\tlabel\tpid\texit_status\n' > "$base/worker_exit_status.tsv"
declare -a worker_pids=() worker_labels=() worker_identities=() primary_worker_identities=()
cleanup_workers() {
  local pid
  if [[ -n "${rss_guard_pid:-}" ]]; then
    [[ -z "${rss_guard_identity:-}" ]] || campaign_rss_guard_terminate_workers "$rss_guard_identity"
    wait "$rss_guard_pid" 2>/dev/null || true
    rss_guard_pid=""
    rss_guard_identity=""
  fi
  campaign_rss_guard_terminate_workers "${worker_identities[@]:-}"
  for pid in "${worker_pids[@]:-}"; do
    [[ "$pid" =~ ^[1-9][0-9]*$ ]] || continue
    wait "$pid" 2>/dev/null || true
  done
  worker_pids=(); worker_labels=(); worker_identities=()
}
# A disconnect or interrupt must not strand the background refits on a shared
# machine. Ordinary worker failures still follow the retained exit-status path
# below; this trap handles the interruption/error paths between those waits.
trap 'cleanup_workers; exit 130' HUP INT TERM
trap 'cleanup_workers' EXIT
launch_glmm() {
  local dataset="$1" start="$2" end="$3" name="$4" pid identity
  mkdir -p "$base/glmm-shards/$name"
  Rscript analysis/24_glmm_campaign_shard.R --dataset="$dataset" --start="$start" --end="$end" --output-dir="$base/glmm-shards/$name" --execute >"$base/glmm-shards/$name/worker.log" 2>&1 &
  pid="$!"
  worker_pids+=("$pid"); worker_labels+=("$name")
  identity="$(campaign_rss_guard_capture_identity "$pid")" || return $?
  worker_identities+=("$identity")
  primary_worker_identities+=("$identity")
}
wait_workers() {
  local phase="$1" i status=0 any_failed=0
  for ((i=0; i<${#worker_pids[@]}; ++i)); do
    status=0
    wait "${worker_pids[$i]}" || status=$?
    printf '%s\t%s\t%s\t%s\n' "$phase" "${worker_labels[$i]}" "${worker_pids[$i]}" "$status" >> "$base/worker_exit_status.tsv"
    (( status == 0 )) || any_failed=1
  done
  if [[ "$phase" == "primary" && -n "${rss_guard_pid:-}" ]]; then
    if wait "$rss_guard_pid"; then
      primary_rss_guard_status=0
    else
      primary_rss_guard_status=$?
    fi
    rss_guard_pid=""
    rss_guard_identity=""
  fi
  worker_pids=(); worker_labels=(); worker_identities=()
  (( primary_rss_guard_status == 0 && any_failed == 0 ))
}
for ((i=0; i<24; ++i)); do start=$((i * 2000 / 24 + 1)); end=$(((i + 1) * 2000 / 24)); launch_glmm dogs "$start" "$end" "dogs-$(printf '%02d' "$i")"; done
for ((i=0; i<8; ++i)); do start=$((i * 2000 / 8 + 1)); end=$(((i + 1) * 2000 / 8)); launch_glmm red_knots "$start" "$end" "red-knots-$(printf '%02d' "$i")"; done
if (( ${#primary_worker_identities[@]} != PRIMARY_WORKERS )); then
  printf '%s\n' 'RSS_GUARD_WITHHELD: the primary worker identity set was incomplete.' >&2
  cleanup_workers
  exit 75
fi
if campaign_rss_guard_init_receipt "$rss_guard_receipt"; then
  campaign_rss_guard_loop primary "$rss_guard_receipt" 1 "${primary_worker_identities[@]}" &
  rss_guard_pid="$!"
  if rss_guard_identity="$(campaign_rss_guard_capture_identity "$rss_guard_pid")"; then
    :
  else
    primary_rss_guard_status=$?
    cleanup_workers
    exit "$primary_rss_guard_status"
  fi
else
  primary_rss_guard_status=$?
  cleanup_workers
  exit "$primary_rss_guard_status"
fi
if ! wait_workers primary; then
  if (( primary_rss_guard_status != 0 )); then
    printf '%s\n' 'CAMPAIGN_PRIMARY_RSS_GUARD_FAILURE: primary phase was withheld; workers were reaped; see rss_guard_receipts.tsv and worker_exit_status.tsv.' >&2
    exit "$primary_rss_guard_status"
  fi
  printf '%s\n' 'CAMPAIGN_PRIMARY_WORKER_FAILURE: all primary workers were reaped; see worker_exit_status.tsv and worker.log files.' >&2
  exit 1
fi
Rscript analysis/25_aggregate_glmm_campaign.R --input-dir="$base/glmm-shards" --output-dir="$base/glmm-aggregate"
launch_gllvm() {
  local dataset="$1" start="$2" end="$3" name="$4" pid identity
  mkdir -p "$base/gllvm-shards/$name"
  Rscript analysis/26_gllvm_paired_concordance.R --mode=shard --dataset="$dataset" --start="$start" --end="$end" --output-dir="$base/gllvm-shards/$name" --glmm-targets="$base/glmm-aggregate/accepted_targets.csv" --glmm-simulator-receipts="$base/glmm-aggregate/simulator_receipts.csv" --glmm-provenance="$base/glmm-aggregate/glmm_provenance.csv" --execute >"$base/gllvm-shards/$name/worker.log" 2>&1 &
  pid="$!"
  worker_pids+=("$pid"); worker_labels+=("$name")
  identity="$(campaign_rss_guard_capture_identity "$pid")" || return $?
  worker_identities+=("$identity")
}
# The paired check starts after primary fitting and aggregation, so refresh the
# reviewed source/runtime receipt and live capacity at the actual launch time.
paired_runtime_receipt="$(check_source_runtime)"
printf '%s\n' "$paired_runtime_receipt"
printf '%s\n' "$paired_runtime_receipt" >> "$base/preflight_receipts.txt"
paired_capacity_receipt="$(campaign_capacity_snapshot paired "$PAIRED_WORKERS")"
printf '%s\n' "$paired_capacity_receipt"
printf '%s\n' "$paired_capacity_receipt" >> "$base/capacity_receipt.txt"
for ((i=0; i<6; ++i)); do start=$((i * 100 / 6 + 1)); end=$(((i + 1) * 100 / 6)); launch_gllvm dogs "$start" "$end" "dogs-$(printf '%02d' "$i")"; done
for ((i=0; i<6; ++i)); do start=$((i * 100 / 6 + 1)); end=$(((i + 1) * 100 / 6)); launch_gllvm red_knots "$start" "$end" "red-knots-$(printf '%02d' "$i")"; done
if ! wait_workers paired; then
  printf '%s\n' 'CAMPAIGN_PAIRED_WORKER_FAILURE: all paired workers were reaped; see worker_exit_status.tsv and worker.log files.' >&2
  exit 1
fi
Rscript analysis/26_gllvm_paired_concordance.R --mode=aggregate --input-dir="$base/gllvm-shards" --output-dir="$base/gllvm-aggregate"
REMOTE
