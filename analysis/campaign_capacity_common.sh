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
  awk -v load="$load1" -v workers="$workers" -v n="$nproc" 'BEGIN { exit !((load + workers) <= (n - 4)) }' || {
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
