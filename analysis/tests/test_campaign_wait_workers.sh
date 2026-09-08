#!/usr/bin/env bash
# A no-fit, no-network Bash-5 regression test for prompt primary-guard
# reaping. Totoro uses Bash 5.2; macOS's system Bash is older and reports a
# deliberate skip because it cannot exercise wait -n -p.
set -euo pipefail

if (( BASH_VERSINFO[0] < 5 )); then
  printf '%s\n' 'CAMPAIGN_WAIT_WORKERS_TEST_SKIP: requires Bash 5 for wait -n -p.'
  exit 0
fi

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
root="$(cd -- "$script_dir/../.." && pwd -P)"
tmpdir="$(mktemp -d "${TMPDIR:-/tmp}/campaign-wait-workers.XXXXXX")"
trap 'rm -rf -- "$tmpdir"' EXIT

TOTORO_CORE_CAP=150
PRIMARY_MEMORY_GIB=40
SYSTEM_MEMORY_RESERVE_GIB=8
CAMPAIGN_RSS_GUARD_TERMINATE_GRACE_SECONDS=0
source "$root/analysis/campaign_capacity_common.sh"

base="$tmpdir/campaign"
mkdir -p "$base"
worker_exit_status="$base/worker_exit_status.tsv"
printf 'phase\tlabel\tpid\texit_status\n' > "$worker_exit_status"
kill_log="$tmpdir/kill.log"

campaign_rss_guard_kill() {
  local signal="$1" pid="$2"
  printf '%s\t%s\n' "$signal" "$pid" >> "$kill_log"
  kill "-$signal" "$pid" 2>/dev/null || true
}

# The exact-identity worker is safe to stop after the guard withholds. The
# deliberately mismatched identity must not be signalled and exits naturally.
sleep 3 &
correct_worker="$!"
sleep 1 &
mismatched_worker="$!"
correct_identity="$(campaign_rss_guard_capture_identity "$correct_worker")"
mismatched_identity="${mismatched_worker}:999999999"
worker_pids=("$correct_worker" "$mismatched_worker")
worker_labels=("correct" "mismatched")
worker_identities=("$correct_identity" "$mismatched_identity")
primary_rss_guard_status=0
rss_guard_identity=""
( exit 75 ) &
rss_guard_pid="$!"

started="$(date +%s)"
set +e
campaign_wait_workers_and_guard primary
result="$?"
set -e
elapsed=$(( $(date +%s) - started ))

[[ "$result" -eq 75 ]] || {
  printf 'Expected withheld primary guard status 75, got %s.\n' "$result" >&2
  exit 1
}
(( elapsed < 3 )) || {
  printf 'Guard failure took %s seconds; it waited for the long worker.\n' "$elapsed" >&2
  exit 1
}
grep -Fx $'TERM\t'"$correct_worker" "$kill_log" >/dev/null
if grep -Fq "$mismatched_worker" "$kill_log"; then
  printf '%s\n' 'A worker with a mismatched start-time identity was signalled.' >&2
  exit 1
fi
awk -F '\t' -v pid="$correct_worker" '$3 == pid { found = 1 } END { exit !found }' "$worker_exit_status"
awk -F '\t' -v pid="$mismatched_worker" '$3 == pid { found = 1 } END { exit !found }' "$worker_exit_status"

printf '%s\n' 'CAMPAIGN_WAIT_WORKERS_TEST_PASS'
