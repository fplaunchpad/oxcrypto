#!/usr/bin/env bash
#
# Run the ChaCha20 benchmark on this machine.
#
#   Usage: ./bench.sh [quota_seconds]      (default quota: 2)
#
# Builds bench/main.exe with the release profile, writes a header with the machine, compiler and git state to reports/bench-<host>-<date>.txt.
# Runs each tier in its own process, pinned to one core on Linux, appending the table of each tier to the file and printing it

set -euo pipefail

cd "$(dirname "$0")"

quota="${1:-2}"
os="$(uname -s)"
host="$(hostname -s)"
out="reports/bench-${host}-$(date +%Y-%m-%d-%H%M).txt"
exe=_build/default/bench/main.exe

# The tiers to run (from bench/main.ml).
tiers=(vanilla scalar_unboxed libsodium libsodium_ctypes mirage_crypto cryptokit blit nop)

# The options for bench/main.exe (these are core_bench options, see -help).
# The cycles column uses RDTSC and is hence enabled only on x86.
bench_flags=(-ascii -quota "$quota")
if [ "$os" = Linux ]; then
    bench_flags+=(+time cycles alloc)
else
    bench_flags+=(+time alloc)
fi

# A command prefix that pins the run to one core of one NUMA node.
# It stays empty on macOS, which has no core pinning.
# Core 2 has been chosen randomly
pin=()
if [ "$os" = Linux ] && command -v numactl >/dev/null && command -v taskset >/dev/null; then
    pin=(numactl --cpunodebind=0 --membind=0 taskset -c 2)
fi

print_context() {
    echo "# machine: ${host} ($(uname -sm))"
    echo "# compiler: $(ocamlopt -version) ($(command -v ocamlopt))"
    echo "# git: $(git rev-parse --short HEAD) $(git diff --quiet || echo '(dirty)')"
    echo "# date: $(date -u +%FT%TZ)"
    
    if [ "$os" = Linux ]; then
        echo "# cpu: $(lscpu | sed -n 's/^Model name: *//p')"
        echo "# governor: $(cat /sys/devices/system/cpu/cpu2/cpufreq/scaling_governor 2>/dev/null || echo unknown)"
        echo "# no_turbo: $(cat /sys/devices/system/cpu/intel_pstate/no_turbo 2>/dev/null || echo unknown)"
    else
        echo "# cpu: $(sysctl -n machdep.cpu.brand_string)"
        echo "# power: $(pmset -g batt | head -1)"
    fi
    
    if [ "${#pin[@]}" -gt 0 ]; then
        echo "# pinning: ${pin[*]}"
        elif [ "$os" = Linux ]; then
        echo "# pinning: none (numactl or taskset missing)"
    else
        echo "# pinning: none (macOS has no core pinning)"
    fi
    
    echo "# load: $(uptime)"
}

# Run one tier in its own process and append its table to the result file.
# BENCH_TIER tells bench/main.exe which tier to run.
run_tier() {
    local tier="$1"
    {
        echo
        echo "## tier: ${tier}"
    } >>"$out"
    BENCH_TIER="$tier" ${pin[@]+"${pin[@]}"} "$exe" "${bench_flags[@]}" >>"$out"
}

# ----------------------------------------------------------------

mkdir -p reports
dune build --profile release bench/main.exe

print_context >"$out"

for tier in "${tiers[@]}"; do
    run_tier "$tier"
done

cat "$out"
echo
echo "Result file: $out"
