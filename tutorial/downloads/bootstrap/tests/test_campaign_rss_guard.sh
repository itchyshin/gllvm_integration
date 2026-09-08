#!/usr/bin/env bash
# A no-fit, no-network regression test for the primary campaign RSS guard.
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)"
resolve_project_root() {
  local candidate parent
  candidate="$script_dir"
  while :; do
    if [[ -f "$candidate/analysis/campaign_capacity_common.sh" ]]; then
      printf '%s\n' "$candidate"
      return 0
    fi
    parent="$(cd -- "$candidate/.." && pwd -P)"
    [[ "$parent" != "$candidate" ]] || break
    candidate="$parent"
  done
  return 1
}
if ! root="$(resolve_project_root)"; then
  printf '%s\n' 'Could not locate an extracted project root containing analysis/campaign_capacity_common.sh.' >&2
  exit 2
fi
tmpdir="$(mktemp -d "${TMPDIR:-/tmp}/campaign-rss-guard.XXXXXX")"
trap 'rm -rf -- "$tmpdir"' EXIT

mkdir -p "$tmpdir/bin" "$tmpdir/proc"
printf '#!/usr/bin/env bash\nprintf network-called > %q\nexit 99\n' "$tmpdir/network-called" > "$tmpdir/bin/ssh"
printf '#!/usr/bin/env bash\nprintf fit-called > %q\nexit 99\n' "$tmpdir/fit-called" > "$tmpdir/bin/Rscript"
chmod 700 "$tmpdir/bin/ssh" "$tmpdir/bin/Rscript"
export PATH="$tmpdir/bin:$PATH"

TOTORO_CORE_CAP=150
PRIMARY_MEMORY_GIB=40
SYSTEM_MEMORY_RESERVE_GIB=8
CAMPAIGN_PROC_ROOT="$tmpdir/proc"
CAMPAIGN_RSS_GUARD_TERMINATE_GRACE_SECONDS=0
source "$root/analysis/campaign_capacity_common.sh"

make_worker() {
  local pid="$1" rss_kib="$2" start_time="$3"
  mkdir -p "$CAMPAIGN_PROC_ROOT/$pid"
  printf 'Name:\tworker\nVmRSS:\t%s kB\n' "$rss_kib" > "$CAMPAIGN_PROC_ROOT/$pid/status"
  printf '%s (worker) S 0 0 0 0 0 0 0 0 0 0 100 20 0 0 0 0 0 0 %s\n' "$pid" "$start_time" > "$CAMPAIGN_PROC_ROOT/$pid/stat"
}

# 20 GiB plus 20 GiB plus one KiB must cross the 40 GiB primary allocation.
# These fake PIDs are never processes on this host; the test substitutes only
# /proc reads and records the termination requests instead of signalling them.
make_worker 701 $((20 * 1024 * 1024)) 7001
make_worker 702 $((20 * 1024 * 1024 + 1)) 7002
identities=(
  "$(campaign_rss_guard_capture_identity 701)"
  "$(campaign_rss_guard_capture_identity 702)"
)
receipt="$tmpdir/rss_guard_receipts.tsv"
campaign_rss_guard_init_receipt "$receipt"
kill_log="$tmpdir/kill.log"
campaign_rss_guard_kill() {
  local signal="$1" pid="$2"
  printf '%s\t%s\n' "$signal" "$pid" >> "$kill_log"
}

set +e
campaign_rss_guard_loop primary "$receipt" 1 "${identities[@]}"
guard_status=$?
set -e
[[ "$guard_status" -eq 75 ]] || {
  printf 'Expected unsafe aggregate RSS to be rejected with 75, got %s.\n' "$guard_status" >&2
  exit 1
}
[[ ! -e "$tmpdir/network-called" && ! -e "$tmpdir/fit-called" ]] || {
  printf '%s\n' 'RSS guard self-test attempted network or a fit.' >&2
  exit 1
}
[[ "$(sed -n '1p' "$receipt")" == $'timestamp_utc\tphase\tactive_workers\taggregate_rss_kib\tlimit_kib\tstatus\tdetail' ]] || {
  printf '%s\n' 'RSS guard receipt header was not retained.' >&2
  exit 1
}
awk -F '\t' 'NR == 2 { exit !($1 != "" && $2 == "primary" && $3 == 2 && $4 == 41943041 && $5 == 41943040 && $6 == "BREACH") } END { if (NR < 2) exit 1 }' "$receipt" || {
  printf '%s\n' 'RSS guard did not retain the timestamped aggregate breach receipt.' >&2
  exit 1
}
grep -Fx $'TERM\t701' "$kill_log" >/dev/null
grep -Fx $'TERM\t702' "$kill_log" >/dev/null
grep -Fx $'KILL\t701' "$kill_log" >/dev/null
grep -Fx $'KILL\t702' "$kill_log" >/dev/null

# An unreadable initial stat record must preserve its 75 status rather than
# turning into a successful empty identity.
mkdir -p "$CAMPAIGN_PROC_ROOT/703"
printf 'Name:\tworker\nVmRSS:\t1 kB\n' > "$CAMPAIGN_PROC_ROOT/703/status"
set +e
bad_initial_identity="$(campaign_rss_guard_capture_identity 703)"
bad_initial_status=$?
set -e
[[ "$bad_initial_status" -eq 75 && -z "$bad_initial_identity" ]] || {
  printf '%s\n' 'Unreadable initial stat capture was not rejected without an identity.' >&2
  exit 1
}

# A runtime-unreadable record withholds the phase and retains a receipt, but
# does not signal a stored PID. Only a measured RSS breach may signal a PID
# after immediately revalidating its start-time identity.
make_worker 704 1 7004
unreadable_identity="$(campaign_rss_guard_capture_identity 704)"
rm -f -- "$CAMPAIGN_PROC_ROOT/704/status"
unreadable_receipt="$tmpdir/unreadable-rss-guard.tsv"
campaign_rss_guard_init_receipt "$unreadable_receipt"
kill_count_before="$(awk 'END { print NR + 0 }' "$kill_log")"
set +e
campaign_rss_guard_loop primary "$unreadable_receipt" 1 "$unreadable_identity"
unreadable_status=$?
set -e
[[ "$unreadable_status" -eq 75 ]] || {
  printf 'Unreadable worker did not withhold the campaign: status=%s.\n' "$unreadable_status" >&2
  exit 1
}
awk -F '\t' 'NR == 2 { exit !($2 == "primary" && $6 == "WITHHELD" && $7 == "unreadable_rss") } END { if (NR < 2) exit 1 }' "$unreadable_receipt" || {
  printf '%s\n' 'Unreadable worker did not retain a withheld RSS receipt.' >&2
  exit 1
}
[[ "$(awk 'END { print NR + 0 }' "$kill_log")" == "$kill_count_before" ]] || {
  printf '%s\n' 'Unreadable RSS accounting incorrectly signalled a stored PID.' >&2
  exit 1
}

# A normal worker completion can occur after a prior /proc check. Once its
# directory is gone, RSS sampling must classify that state as completion rather
# than an unreadable accounting record. The full loop records COMPLETE when no
# tracked worker remains.
make_worker 707 1 7007
completed_identity="$(campaign_rss_guard_capture_identity 707)"
rm -rf -- "$CAMPAIGN_PROC_ROOT/707"
set +e
campaign_rss_guard_status_file_available "$CAMPAIGN_PROC_ROOT/707"
completed_status=$?
set -e
[[ "$completed_status" -eq 1 ]] || {
  printf '%s\n' 'A disappeared worker status file was not classified as normal completion.' >&2
  exit 1
}
completed_receipt="$tmpdir/completed-rss-guard.tsv"
campaign_rss_guard_init_receipt "$completed_receipt"
campaign_rss_guard_loop primary "$completed_receipt" 1 "$completed_identity"
awk -F '\t' 'NR == 2 { exit !($2 == "primary" && $3 == 0 && $4 == 0 && $6 == "COMPLETE" && $7 == "no_live_workers") } END { if (NR < 2) exit 1 }' "$completed_receipt" || {
  printf '%s\n' 'A normally completed worker was not recorded as complete RSS monitoring.' >&2
  exit 1
}

# A Linux zombie (Z) or dead (X) task has already released memory, but can
# retain a /proc directory until its parent reaps it. It therefore has no
# VmRSS record and must be treated as normal completion rather than an
# unreadable live worker.
mkdir -p "$CAMPAIGN_PROC_ROOT/708"
printf 'Name:\tworker\nState:\tZ (zombie)\n' > "$CAMPAIGN_PROC_ROOT/708/status"
printf '708 (worker) Z 0 0 0 0 0 0 0 0 0 0 100 20 0 0 0 0 0 0 7008\n' > "$CAMPAIGN_PROC_ROOT/708/stat"
set +e
campaign_rss_guard_proc_rss_kib 708
zombie_status=$?
set -e
[[ "$zombie_status" -eq 1 ]] || {
  printf '%s\n' 'A zombie worker was not classified as completed.' >&2
  exit 1
}

mkdir -p "$CAMPAIGN_PROC_ROOT/709"
printf 'Name:\tworker\nState:\tX (dead)\n' > "$CAMPAIGN_PROC_ROOT/709/status"
printf '709 (worker) X 0 0 0 0 0 0 0 0 0 0 100 20 0 0 0 0 0 0 7009\n' > "$CAMPAIGN_PROC_ROOT/709/stat"
set +e
campaign_rss_guard_proc_rss_kib 709
dead_status=$?
set -e
[[ "$dead_status" -eq 1 ]] || {
  printf '%s\n' 'A dead worker was not classified as completed.' >&2
  exit 1
}

# A PID whose start-time no longer matches is likewise withheld without any
# signal; it could now identify an unrelated process.
make_worker 705 1 7005
changed_identity="$(campaign_rss_guard_capture_identity 705)"
printf '705 (worker) S 0 0 0 0 0 0 0 0 0 0 100 20 0 0 0 0 0 0 7006\n' > "$CAMPAIGN_PROC_ROOT/705/stat"
changed_receipt="$tmpdir/changed-rss-guard.tsv"
campaign_rss_guard_init_receipt "$changed_receipt"
kill_count_before="$(awk 'END { print NR + 0 }' "$kill_log")"
set +e
campaign_rss_guard_loop primary "$changed_receipt" 1 "$changed_identity"
changed_status=$?
set -e
[[ "$changed_status" -eq 75 ]] || {
  printf 'Changed worker identity did not withhold the campaign: status=%s.\n' "$changed_status" >&2
  exit 1
}
awk -F '\t' 'NR == 2 { exit !($2 == "primary" && $6 == "WITHHELD" && $7 == "identity_changed") } END { if (NR < 2) exit 1 }' "$changed_receipt" || {
  printf '%s\n' 'Changed worker identity did not retain a withheld RSS receipt.' >&2
  exit 1
}
[[ "$(awk 'END { print NR + 0 }' "$kill_log")" == "$kill_count_before" ]] || {
  printf '%s\n' 'Changed worker identity incorrectly signalled a stored PID.' >&2
  exit 1
}

# The positive (within-allocation) sample is also fail-closed: if its receipt
# cannot be retained, the guard withholds the phase rather than treating a
# missing audit row as a successful sample. It must not signal the worker.
make_worker 706 1 7006
receipt_write_identity="$(campaign_rss_guard_capture_identity 706)"
receipt_write_receipt="$tmpdir/receipt-write-failure.tsv"
campaign_rss_guard_init_receipt "$receipt_write_receipt"
kill_count_before="$(awk 'END { print NR + 0 }' "$kill_log")"
campaign_rss_guard_write_receipt() { return 75; }
set +e
campaign_rss_guard_loop primary "$receipt_write_receipt" 1 "$receipt_write_identity"
receipt_write_status=$?
set -e
[[ "$receipt_write_status" -eq 75 && "${CAMPAIGN_RSS_GUARD_FAILURE_CLASS:-}" == "WITHHELD" ]] || {
  printf '%s\n' 'A failed PASS receipt write did not withhold the campaign.' >&2
  exit 1
}
[[ "$(awk 'END { print NR + 0 }' "$kill_log")" == "$kill_count_before" ]] || {
  printf '%s\n' 'A failed PASS receipt write incorrectly signalled a worker.' >&2
  exit 1
}
# Normal EXIT cleanup can have no retained identities. It must return without
# the termination grace sleep or any signal attempt.
sleep_called=0
sleep() {
  sleep_called=1
  return 0
}
campaign_rss_guard_terminate_workers '' malformed_identity
unset -f sleep
[[ "$sleep_called" -eq 0 ]] || {
  printf '%s\n' 'Empty identity cleanup unnecessarily entered the termination grace period.' >&2
  exit 1
}
grep -Fq 'declare -a worker_pids=() worker_labels=() worker_identities=() primary_worker_identities=()' "$root/analysis/27_totoro_campaign.sh"
grep -Fq 'campaign_rss_guard_terminate_workers "${worker_identities[@]:-}"' "$root/analysis/27_totoro_campaign.sh"
grep -Fq 'campaign_rss_guard_terminate_workers "$rss_guard_identity"' "$root/analysis/27_totoro_campaign.sh"
grep -Fq 'primary phase was withheld; workers were reaped' "$root/analysis/27_totoro_campaign.sh"
if grep -En 'kill -0 "\$pid"|kill "\$rss_guard_pid"' "$root/analysis/27_totoro_campaign.sh" >/dev/null; then
  printf '%s\n' 'Launcher cleanup still signals a stored PID without identity revalidation.' >&2
  exit 1
fi
[[ ! -e "$tmpdir/network-called" && ! -e "$tmpdir/fit-called" ]] || {
  printf '%s\n' 'RSS guard failure test attempted network or a fit.' >&2
  exit 1
}

printf '%s\n' 'RSS_GUARD_REJECTION_TEST_PASS'
