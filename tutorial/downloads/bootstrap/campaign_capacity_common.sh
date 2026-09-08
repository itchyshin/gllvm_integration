#!/usr/bin/env bash
# Shared no-network capacity helpers for the deferred Totoro campaign.
# Source this file only after defining TOTORO_CORE_CAP, PRIMARY_MEMORY_GIB and
# SYSTEM_MEMORY_RESERVE_GIB.  It remains Bash 3-compatible so the no-network
# safeguards can run on the local macOS shell as well as on Totoro. The launcher
# sources the same file locally and remotely, so its tested numerical gate
# cannot diverge from the gate that admits remote workers.

: "${TOTORO_CORE_CAP:?TOTORO_CORE_CAP must be defined before sourcing campaign capacity helpers}"
: "${PRIMARY_MEMORY_GIB:?PRIMARY_MEMORY_GIB must be defined before sourcing campaign capacity helpers}"
: "${SYSTEM_MEMORY_RESERVE_GIB:?SYSTEM_MEMORY_RESERVE_GIB must be defined before sourcing campaign capacity helpers}"

# Compare two explicitly keyed snapshots.  Process identity includes both PID
# and Linux start time, so PID reuse is a change rather than an apparent CPU
# decrease.  A missing, new or malformed process rejects the snapshot: this is
# deliberately conservative because an account cap must not be inferred from
# an unstable process set.
campaign_cpu_equiv_from_snapshots() {
  local before="$1" after="$2" ticks_per_second="$3" ignore_pid="${4:-}" pid start ticks extra key delta total=0 i j found
  local -a before_keys=() before_values=() after_keys=() after_values=()
  [[ "$ticks_per_second" =~ ^[1-9][0-9]*$ ]] || {
    printf '%s\n' 'CAPACITY_WITHHELD: unable to determine clock ticks per second.' >&2; return 75;
  }
  [[ -z "$ignore_pid" || "$ignore_pid" =~ ^[0-9]+$ ]] || {
    printf '%s\n' 'CAPACITY_WITHHELD: the ignored sampler PID was malformed.' >&2; return 75;
  }
  while IFS=$'\t' read -r pid start ticks extra; do
    [[ -z "$pid" ]] && continue
    [[ -z "$extra" && "$pid" =~ ^[0-9]+$ && "$start" =~ ^[0-9]+$ && "$ticks" =~ ^[0-9]+$ ]] || {
      printf '%s\n' 'CAPACITY_WITHHELD: the initial sampled process record was malformed.' >&2; return 75;
    }
    key="${pid}:${start}"
    for ((i=0; i<${#before_keys[@]}; ++i)); do
      [[ "${before_keys[$i]}" != "$key" ]] || { printf '%s\n' 'CAPACITY_WITHHELD: the initial sampled process identity was duplicated.' >&2; return 75; }
    done
    before_keys+=("$key"); before_values+=("$ticks")
  done <<< "$before"
  while IFS=$'\t' read -r pid start ticks extra; do
    [[ -z "$pid" ]] && continue
    [[ -z "$extra" && "$pid" =~ ^[0-9]+$ && "$start" =~ ^[0-9]+$ && "$ticks" =~ ^[0-9]+$ ]] || {
      printf '%s\n' 'CAPACITY_WITHHELD: the final sampled process record was malformed.' >&2; return 75;
    }
    key="${pid}:${start}"
    for ((i=0; i<${#after_keys[@]}; ++i)); do
      [[ "${after_keys[$i]}" != "$key" ]] || { printf '%s\n' 'CAPACITY_WITHHELD: the final sampled process identity was duplicated.' >&2; return 75; }
    done
    after_keys+=("$key"); after_values+=("$ticks")
  done <<< "$after"
  (( ${#before_keys[@]} > 0 && ${#after_keys[@]} > 0 )) || {
    printf '%s\n' 'CAPACITY_WITHHELD: sampled process sets were empty.' >&2; return 75;
  }
  (( ${#before_keys[@]} == ${#after_keys[@]} )) || {
    printf '%s\n' 'CAPACITY_WITHHELD: the sampled process set changed during the CPU sample.' >&2; return 75;
  }
  for ((i=0; i<${#before_keys[@]}; ++i)); do
    key="${before_keys[$i]}"; found=-1
    for ((j=0; j<${#after_keys[@]}; ++j)); do
      if [[ "${after_keys[$j]}" == "$key" ]]; then found=$j; break; fi
    done
    (( found >= 0 )) || {
      printf '%s\n' 'CAPACITY_WITHHELD: a sampled process exited or changed identity during the CPU sample.' >&2; return 75;
    }
    [[ -n "$ignore_pid" && "$key" == "${ignore_pid}:"* ]] && continue
    delta=$((after_values[$found] - before_values[$i]))
    (( delta >= 0 )) || {
      printf '%s\n' 'CAPACITY_WITHHELD: a sampled process CPU counter moved backwards.' >&2; return 75;
    }
    total=$((total + delta))
  done
  printf '%s\n' "$(((total + ticks_per_second - 1) / ticks_per_second))"
}

campaign_capture_account_cpu_snapshot() {
  local proc_root="${CAMPAIGN_PROC_ROOT:-/proc}" proc pid status_line uid="" stat rest start ticks snapshot=""
  local -a fields
  # Direct /proc enumeration avoids transient ps and command-substitution
  # processes. This function runs in the persistent remote Bash process; its
  # own stable identity is retained for set comparison but excluded from the
  # reported account CPU total below.
  for proc in "$proc_root"/[0-9]*; do
    pid="${proc##*/}"
    [[ "$pid" =~ ^[0-9]+$ && -r "$proc/status" && -r "$proc/stat" ]] || continue
    uid=""
    while IFS= read -r status_line; do
      if [[ "$status_line" =~ ^Uid:[[:space:]]+([0-9]+) ]]; then uid="${BASH_REMATCH[1]}"; break; fi
    done < "$proc/status"
    [[ "$uid" == "$UID" ]] || continue
    IFS= read -r stat < "$proc/stat" || {
      printf '%s\n' 'CAPACITY_WITHHELD: a sampled account process became unreadable.' >&2; return 75;
    }
    rest="${stat##*) }"
    read -r -a fields <<< "$rest"
    ((${#fields[@]} >= 20)) || {
      printf '%s\n' 'CAPACITY_WITHHELD: a sampled Linux process record was incomplete.' >&2; return 75;
    }
    start="${fields[19]}"
    ticks=$((fields[11] + fields[12]))
    [[ "$start" =~ ^[0-9]+$ && "$ticks" =~ ^[0-9]+$ ]] || {
      printf '%s\n' 'CAPACITY_WITHHELD: a sampled Linux process record was malformed.' >&2; return 75;
    }
    snapshot+="${pid}"$'\t'"${start}"$'\t'"${ticks}"$'\n'
  done
  [[ -n "$snapshot" ]] || {
    printf '%s\n' 'CAPACITY_WITHHELD: no account process could be sampled.' >&2; return 75;
  }
  CAMPAIGN_CPU_SNAPSHOT="$snapshot"
}

campaign_account_cpu_equiv_1s() {
  local ticks_per_second before after
  ticks_per_second="$(getconf CLK_TCK)"
  campaign_capture_account_cpu_snapshot || return $?
  before="$CAMPAIGN_CPU_SNAPSHOT"
  sleep 1
  campaign_capture_account_cpu_snapshot || return $?
  after="$CAMPAIGN_CPU_SNAPSHOT"
  campaign_cpu_equiv_from_snapshots "$before" "$after" "$ticks_per_second" "$$"
}

campaign_capacity_gate() {
  local phase="$1" nproc="$2" load1="$3" mem_available_kib="$4" account_cpu_equiv="$5" workers="$6"
  local required_memory_kib
  for value in "$nproc" "$mem_available_kib" "$account_cpu_equiv" "$workers"; do
    [[ "$value" =~ ^[0-9]+$ ]] || { printf '%s\n' 'CAPACITY_WITHHELD: a required integer capacity field was malformed.' >&2; return 75; }
  done
  [[ "$load1" =~ ^[0-9]+([.][0-9]+)?$ ]] || { printf '%s\n' 'CAPACITY_WITHHELD: the one-minute load average was malformed.' >&2; return 75; }
  required_memory_kib=$(((PRIMARY_MEMORY_GIB + SYSTEM_MEMORY_RESERVE_GIB) * 1024 * 1024))
  (( workers <= TOTORO_CORE_CAP )) || { printf '%s\n' 'CAPACITY_WITHHELD: requested workers exceed the 150-core cap.' >&2; return 75; }
  (( nproc >= workers + 4 )) || { printf '%s\n' 'CAPACITY_WITHHELD: machine has insufficient physical cores after reserve.' >&2; return 75; }
  (( account_cpu_equiv + workers <= TOTORO_CORE_CAP )) || { printf '%s\n' 'CAPACITY_WITHHELD: account CPU use plus this campaign would exceed the 150-core cap.' >&2; return 75; }
  (( mem_available_kib >= required_memory_kib )) || { printf '%s\n' 'CAPACITY_WITHHELD: available memory is below the campaign allocation plus reserve.' >&2; return 75; }
  awk -v system_load="$load1" -v workers="$workers" -v n="$nproc" 'BEGIN { exit !((system_load + workers) <= (n - 4)) }' || {
    printf '%s\n' 'CAPACITY_WITHHELD: one-minute system load leaves insufficient CPU headroom.' >&2; return 75;
  }
  printf 'CAMPAIGN_CAPACITY_PASS phase=%s nproc=%s load1=%s mem_available_kib=%s account_cpu_equiv_1s=%s requested_workers=%s core_cap=%s primary_memory_gib=%s reserve_memory_gib=%s\n' \
    "$phase" "$nproc" "$load1" "$mem_available_kib" "$account_cpu_equiv" "$workers" "$TOTORO_CORE_CAP" "$PRIMARY_MEMORY_GIB" "$SYSTEM_MEMORY_RESERVE_GIB"
}

campaign_capacity_snapshot() {
  local phase="$1" workers="$2" nproc load1 mem_available_kib account_cpu_equiv
  nproc="$(getconf _NPROCESSORS_ONLN)"
  load1="$(awk '{print $1}' /proc/loadavg)"
  mem_available_kib="$(awk '/^MemAvailable:/ {print $2; exit}' /proc/meminfo)"
  account_cpu_equiv="$(campaign_account_cpu_equiv_1s)" || return $?
  campaign_capacity_gate "$phase" "$nproc" "$load1" "$mem_available_kib" "$account_cpu_equiv" "$workers"
}

campaign_capacity_self_test() {
  campaign_capacity_gate self_test 384 90.0 $((48 * 1024 * 1024)) 100 32 >/dev/null
  if campaign_capacity_gate self_test 384 90.0 $((47 * 1024 * 1024)) 100 32 >/dev/null 2>&1 ||
      campaign_capacity_gate self_test 384 90.0 $((48 * 1024 * 1024)) 119 32 >/dev/null 2>&1 ||
      campaign_capacity_gate self_test 384 350.0 $((48 * 1024 * 1024)) 100 32 >/dev/null 2>&1 ||
      campaign_capacity_gate self_test 384 90.0 $((48 * 1024 * 1024)) 0 151 >/dev/null 2>&1; then
    printf '%s\n' 'Capacity gate self-test did not reject an unsafe fixture.' >&2
    return 1
  fi
}

campaign_cpu_sampler_self_test() {
  local before after stable
  before=$'101\t1001\t100\n102\t1002\t200'
  after=$'101\t1001\t250\n102\t1002\t250'
  stable="$(campaign_cpu_equiv_from_snapshots "$before" "$after" 100)"
  [[ "$stable" == "2" ]] || { printf '%s\n' 'CPU sampler self-test did not calculate the expected stable delta.' >&2; return 1; }
  stable="$(campaign_cpu_equiv_from_snapshots "$before" "$after" 100 101)"
  [[ "$stable" == "1" ]] || { printf '%s\n' 'CPU sampler self-test did not exclude the stable sampler process.' >&2; return 1; }
  if campaign_cpu_equiv_from_snapshots "$before" $'101\t1001\t250' 100 >/dev/null 2>&1 ||
      campaign_cpu_equiv_from_snapshots "$before" $'101\t1001\t250\n102\t1002\t250\n103\t1003\t0' 100 >/dev/null 2>&1 ||
      campaign_cpu_equiv_from_snapshots "$before" $'101\t9999\t250\n102\t1002\t250' 100 >/dev/null 2>&1; then
    printf '%s\n' 'CPU sampler self-test did not reject an unstable process set.' >&2
    return 1
  fi
}

# The primary worker allocation is an aggregate ceiling, distinct from the
# additional system reserve used only by the pre-launch MemAvailable check.
# These helpers intentionally read Linux /proc directly: they can be used by
# a normal account, avoid transient ps output, and retain the exact
# (PID,start-time) identity that was launched.
campaign_rss_guard_limit_kib() {
  [[ "$PRIMARY_MEMORY_GIB" =~ ^[1-9][0-9]*$ ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: primary memory allocation was malformed.' >&2
    return 75
  }
  printf '%s\n' "$((PRIMARY_MEMORY_GIB * 1024 * 1024))"
}

# Return 1 only when a worker has exited. Any extant but unreadable or
# malformed process record is unsafe accounting and therefore returns 75.
campaign_rss_guard_proc_start_time() {
  local pid="$1" proc_root="${CAMPAIGN_PROC_ROOT:-/proc}" proc stat rest
  local -a fields
  [[ "$pid" =~ ^[1-9][0-9]*$ ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker PID was malformed.' >&2
    return 75
  }
  proc="$proc_root/$pid"
  [[ -d "$proc" ]] || return 1
  [[ -r "$proc/stat" ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker stat record was unreadable.' >&2
    return 75
  }
  IFS= read -r stat < "$proc/stat" || {
    [[ -d "$proc" ]] || return 1
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker stat record could not be read.' >&2
    return 75
  }
  rest="${stat##*) }"
  [[ "$rest" != "$stat" ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker stat record was malformed.' >&2
    return 75
  }
  read -r -a fields <<< "$rest"
  ((${#fields[@]} >= 20)) || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker stat record was incomplete.' >&2
    return 75
  }
  [[ "${fields[19]}" =~ ^[0-9]+$ ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker start time was malformed.' >&2
    return 75
  }
  printf '%s\n' "${fields[19]}"
}

campaign_rss_guard_status_file_available() {
  local proc="$1"
  [[ -r "$proc/status" ]] && return 0
  # A worker can finish after its /proc directory was observed but before its
  # status file was read. That is normal completion. A live process with an
  # unreadable status file remains unsafe accounting.
  [[ -d "$proc" ]] || return 1
  return 75
}

campaign_rss_guard_proc_rss_kib() {
  local pid="$1" proc_root="${CAMPAIGN_PROC_ROOT:-/proc}" proc status_line rss_kib="" status zombie=0
  [[ "$pid" =~ ^[1-9][0-9]*$ ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker PID was malformed.' >&2
    return 75
  }
  proc="$proc_root/$pid"
  [[ -d "$proc" ]] || return 1
  if campaign_rss_guard_status_file_available "$proc"; then
    :
  else
    status=$?
    (( status == 1 )) && return 1
    [[ -d "$proc" ]] || return 1
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker status record was unreadable.' >&2
    return 75
  fi
  while IFS= read -r status_line; do
    if [[ "$status_line" =~ ^State:[[:space:]]+[ZX] ]]; then
      zombie=1
    fi
    if [[ "$status_line" =~ ^VmRSS:[[:space:]]+([0-9]+)[[:space:]]+kB$ ]]; then
      rss_kib="${BASH_REMATCH[1]}"
      break
    fi
  done < "$proc/status"
  [[ -n "$rss_kib" ]] || {
    # A zombie (Z) or dead (X) task has already released its RSS but can
    # retain a /proc directory until its parent reaps it. Treat either state
    # as normal completion, not as an unaccounted live worker. Other missing
    # VmRSS records remain unsafe.
    (( zombie == 1 )) && return 1
    [[ -d "$proc" ]] || return 1
    printf '%s\n' 'RSS_GUARD_WITHHELD: worker VmRSS record was absent or malformed.' >&2
    return 75
  }
  printf '%s\n' "$rss_kib"
}

campaign_rss_guard_capture_identity() {
  local pid="$1" start_time status
  if start_time="$(campaign_rss_guard_proc_start_time "$pid")"; then
    printf '%s:%s\n' "$pid" "$start_time"
    return 0
  else
    status=$?
  fi
  if (( status == 1 )); then
    printf '%s\n' 'RSS_GUARD_WITHHELD: a primary worker exited before RSS monitoring began.' >&2
    return 75
  fi
  return "$status"
}

campaign_rss_guard_init_receipt() {
  local receipt="$1"
  [[ -n "$receipt" ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: RSS receipt path was empty.' >&2
    return 75
  }
  printf 'timestamp_utc\tphase\tactive_workers\taggregate_rss_kib\tlimit_kib\tstatus\tdetail\n' > "$receipt" || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: could not create the RSS guard receipt.' >&2
    return 75
  }
}

campaign_rss_guard_write_receipt() {
  local receipt="$1" phase="$2" active_workers="$3" aggregate_rss_kib="$4" limit_kib="$5" status="$6" detail="$7" timestamp
  [[ -f "$receipt" && -w "$receipt" ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: RSS guard receipt became unavailable.' >&2
    return 75
  }
  timestamp="$(date -u +%Y-%m-%dT%H:%M:%SZ)" || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: could not timestamp the RSS guard receipt.' >&2
    return 75
  }
  printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\n' \
    "$timestamp" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" "$status" "$detail" >> "$receipt" || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: could not append the RSS guard receipt.' >&2
    return 75
  }
}

campaign_rss_guard_gate() {
  local phase="$1" aggregate_rss_kib="$2" active_workers="$3" limit_kib
  [[ -n "$phase" ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: RSS guard phase was empty.' >&2
    return 75
  }
  for value in "$aggregate_rss_kib" "$active_workers"; do
    [[ "$value" =~ ^[0-9]+$ ]] || {
      printf '%s\n' 'RSS_GUARD_WITHHELD: RSS guard accounting was malformed.' >&2
      return 75
    }
  done
  limit_kib="$(campaign_rss_guard_limit_kib)" || return $?
  (( aggregate_rss_kib <= limit_kib )) || {
    printf 'RSS_GUARD_WITHHELD: aggregate primary-worker RSS (%s KiB) exceeds the %s KiB allocation.\n' \
      "$aggregate_rss_kib" "$limit_kib" >&2
    return 75
  }
}

# Sample the exact workers launched for the primary phase. A missing worker is
# a normal completion; a PID that now names another process, or any unreadable
# accounting record, is an unsafe state and withholds the campaign.
campaign_rss_guard_sample() {
  local phase="$1" receipt="$2" identity pid expected_start observed_start rss_kib status
  local aggregate_rss_kib=0 active_workers=0 limit_kib
  shift 2
  CAMPAIGN_RSS_GUARD_FAILURE_CLASS=WITHHELD
  (( $# > 0 )) || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: no primary workers were supplied for RSS monitoring.' >&2
    return 75
  }
  limit_kib="$(campaign_rss_guard_limit_kib)" || return $?
  CAMPAIGN_RSS_GUARD_ACTIVE=0
  CAMPAIGN_RSS_GUARD_AGGREGATE_RSS_KIB=0
  CAMPAIGN_RSS_GUARD_LIMIT_KIB="$limit_kib"
  for identity in "$@"; do
    if [[ "$identity" =~ ^([1-9][0-9]*):([0-9]+)$ ]]; then
      pid="${BASH_REMATCH[1]}"
      expected_start="${BASH_REMATCH[2]}"
    else
      campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" WITHHELD malformed_identity || true
      printf '%s\n' 'RSS_GUARD_WITHHELD: a primary worker identity was malformed.' >&2
      return 75
    fi
    if observed_start="$(campaign_rss_guard_proc_start_time "$pid")"; then
      :
    else
      status=$?
      if (( status == 1 )); then continue; fi
      campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" WITHHELD unreadable_stat || true
      return "$status"
    fi
    if [[ "$observed_start" != "$expected_start" ]]; then
      campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" WITHHELD identity_changed || true
      printf '%s\n' 'RSS_GUARD_WITHHELD: a primary worker PID changed identity.' >&2
      return 75
    fi
    if rss_kib="$(campaign_rss_guard_proc_rss_kib "$pid")"; then
      :
    else
      status=$?
      if (( status == 1 )); then continue; fi
      campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" WITHHELD unreadable_rss || true
      return "$status"
    fi
    aggregate_rss_kib=$((aggregate_rss_kib + rss_kib))
    active_workers=$((active_workers + 1))
  done
  CAMPAIGN_RSS_GUARD_ACTIVE="$active_workers"
  CAMPAIGN_RSS_GUARD_AGGREGATE_RSS_KIB="$aggregate_rss_kib"
  if (( active_workers == 0 )); then
    campaign_rss_guard_write_receipt "$receipt" "$phase" 0 0 "$limit_kib" COMPLETE no_live_workers
    return $?
  fi
  if campaign_rss_guard_gate "$phase" "$aggregate_rss_kib" "$active_workers"; then
    if campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" PASS within_allocation; then
      CAMPAIGN_RSS_GUARD_FAILURE_CLASS=""
      return 0
    else
      status=$?
      CAMPAIGN_RSS_GUARD_FAILURE_CLASS=WITHHELD
      return "$status"
    fi
  fi
  campaign_rss_guard_write_receipt "$receipt" "$phase" "$active_workers" "$aggregate_rss_kib" "$limit_kib" BREACH allocation_exceeded || true
  CAMPAIGN_RSS_GUARD_FAILURE_CLASS=BREACH
  return 75
}

# Kept as a small overridable wrapper so the deterministic fake-/proc test can
# prove that a breach requests both graceful and forced worker termination.
campaign_rss_guard_kill() {
  local signal="$1" pid="$2"
  kill "-$signal" "$pid" 2>/dev/null || true
}

campaign_rss_guard_terminate_workers() {
  local identity pid expected_start observed_start status grace_seconds has_valid_identity=0
  grace_seconds="${CAMPAIGN_RSS_GUARD_TERMINATE_GRACE_SECONDS:-2}"
  [[ "$grace_seconds" =~ ^[0-9]+$ ]] || grace_seconds=2
  for identity in "$@"; do
    [[ "$identity" =~ ^([1-9][0-9]*):([0-9]+)$ ]] || continue
    has_valid_identity=1
    pid="${BASH_REMATCH[1]}"
    expected_start="${BASH_REMATCH[2]}"
    if observed_start="$(campaign_rss_guard_proc_start_time "$pid")"; then
      [[ "$observed_start" == "$expected_start" ]] && campaign_rss_guard_kill TERM "$pid"
    else
      status=$?
      (( status == 1 )) || true
    fi
  done
  (( has_valid_identity > 0 )) || return 0
  (( grace_seconds > 0 )) && sleep "$grace_seconds"
  for identity in "$@"; do
    [[ "$identity" =~ ^([1-9][0-9]*):([0-9]+)$ ]] || continue
    pid="${BASH_REMATCH[1]}"
    expected_start="${BASH_REMATCH[2]}"
    if observed_start="$(campaign_rss_guard_proc_start_time "$pid")"; then
      [[ "$observed_start" == "$expected_start" ]] && campaign_rss_guard_kill KILL "$pid"
    else
      status=$?
      (( status == 1 )) || true
    fi
  done
}

# Reap campaign children as they finish.  On Totoro's Bash 5, wait -n lets
# the parent observe a failed primary RSS guard immediately rather than first
# waiting for every long-running refit.  Any resulting termination still
# revalidates each PID/start-time pair in campaign_rss_guard_terminate_workers.
# The launcher owns worker_pids, worker_labels, worker_identities,
# rss_guard_pid and primary_rss_guard_status as deliberately explicit globals.
campaign_wait_workers_and_guard() {
  local phase="$1" i status=0 any_failed=0 finished_pid="" worker_index=-1 item
  local -a pending_pids=() next_pending=()
  (( BASH_VERSINFO[0] >= 5 )) || {
    printf '%s\n' 'CAMPAIGN_WITHHELD: campaign waiting requires Bash 5 or newer.' >&2
    return 75
  }
  pending_pids=("${worker_pids[@]:-}")
  if [[ "$phase" == "primary" && -n "${rss_guard_pid:-}" ]]; then
    pending_pids+=("$rss_guard_pid")
  fi
  while (( ${#pending_pids[@]} > 0 )); do
    status=0
    finished_pid=""
    if wait -n -p finished_pid "${pending_pids[@]}"; then
      status=0
    else
      status=$?
    fi
    [[ "${finished_pid:-}" =~ ^[1-9][0-9]*$ ]] || {
      printf '%s\n' 'CAMPAIGN_WITHHELD: child reaping did not identify a completed PID.' >&2
      [[ "$phase" != "primary" || -z "${rss_guard_pid:-}" ]] || campaign_rss_guard_terminate_workers "${worker_identities[@]:-}"
      return 75
    }
    next_pending=()
    for item in "${pending_pids[@]}"; do
      [[ "$item" == "$finished_pid" ]] || next_pending+=("$item")
    done
    pending_pids=("${next_pending[@]}")
    if [[ "$phase" == "primary" && "$finished_pid" == "${rss_guard_pid:-}" ]]; then
      primary_rss_guard_status="$status"
      rss_guard_pid=""
      rss_guard_identity=""
      if (( status != 0 )); then
        # Once a guard failure has stopped the matching workers, do not ask
        # wait -n to wait for a just-terminated PID: Bash may already have
        # observed that child. Reap the remaining declared worker children
        # directly and retain every exit status.
        campaign_rss_guard_terminate_workers "${worker_identities[@]:-}"
        for item in "${pending_pids[@]}"; do
          worker_index=-1
          for ((i=0; i<${#worker_pids[@]}; ++i)); do
            if [[ "${worker_pids[$i]}" == "$item" ]]; then
              worker_index=$i
              break
            fi
          done
          (( worker_index >= 0 )) || {
            printf '%s\n' 'CAMPAIGN_WITHHELD: a declared worker PID was not recoverable for reaping.' >&2
            return 75
          }
          status=0
          wait "$item" || status=$?
          printf '%s\t%s\t%s\t%s\n' "$phase" "${worker_labels[$worker_index]}" "$item" "$status" >> "$base/worker_exit_status.tsv"
          (( status == 0 )) || any_failed=1
        done
        pending_pids=()
      fi
      continue
    fi
    worker_index=-1
    for ((i=0; i<${#worker_pids[@]}; ++i)); do
      if [[ "${worker_pids[$i]}" == "$finished_pid" ]]; then
        worker_index=$i
        break
      fi
    done
    (( worker_index >= 0 )) || {
      printf '%s\n' 'CAMPAIGN_WITHHELD: a reaped child was not a declared campaign worker.' >&2
      [[ "$phase" != "primary" || -z "${rss_guard_pid:-}" ]] || campaign_rss_guard_terminate_workers "${worker_identities[@]:-}"
      return 75
    }
    printf '%s\t%s\t%s\t%s\n' "$phase" "${worker_labels[$worker_index]}" "$finished_pid" "$status" >> "$base/worker_exit_status.tsv"
    (( status == 0 )) || any_failed=1
  done
  worker_pids=(); worker_labels=(); worker_identities=()
  (( primary_rss_guard_status == 0 )) || return "$primary_rss_guard_status"
  (( any_failed == 0 ))
}

# The loop runs in its own background process while the parent reaps workers.
# It therefore keeps checking during long fits rather than treating the
# admission snapshot as a continuing memory guarantee. A measured allocation
# breach can terminate only identities revalidated immediately before each
# signal. Unreadable or identity-changed /proc accounting instead withholds
# the phase without signaling a potentially stale PID.
campaign_rss_guard_loop() {
  local phase="$1" receipt="$2" sample_seconds="$3" status
  shift 3
  [[ "$sample_seconds" =~ ^[1-9][0-9]*$ ]] || {
    printf '%s\n' 'RSS_GUARD_WITHHELD: RSS guard sample interval was malformed.' >&2
    return 75
  }
  while :; do
    if campaign_rss_guard_sample "$phase" "$receipt" "$@"; then
      status=0
    else
      status=$?
    fi
    if (( status != 0 )); then
      if [[ "${CAMPAIGN_RSS_GUARD_FAILURE_CLASS:-WITHHELD}" == "BREACH" ]]; then
        campaign_rss_guard_terminate_workers "$@"
      fi
      return "$status"
    fi
    (( CAMPAIGN_RSS_GUARD_ACTIVE > 0 )) || return 0
    if sleep "$sample_seconds"; then
      :
    else
      campaign_rss_guard_write_receipt "$receipt" "$phase" "${CAMPAIGN_RSS_GUARD_ACTIVE:-0}" \
        "${CAMPAIGN_RSS_GUARD_AGGREGATE_RSS_KIB:-unknown}" "${CAMPAIGN_RSS_GUARD_LIMIT_KIB:-unknown}" WITHHELD sleep_interrupted || true
      printf '%s\n' 'RSS_GUARD_WITHHELD: RSS guard sleep was interrupted.' >&2
      return 75
    fi
  done
}

campaign_rss_guard_self_test() {
  local limit_kib
  limit_kib="$(campaign_rss_guard_limit_kib)" || return $?
  campaign_rss_guard_gate self_test "$limit_kib" 32 >/dev/null
  if campaign_rss_guard_gate self_test "$((limit_kib + 1))" 32 >/dev/null 2>&1; then
    printf '%s\n' 'RSS guard self-test did not reject unsafe aggregate memory.' >&2
    return 1
  fi
}
