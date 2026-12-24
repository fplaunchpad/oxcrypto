#!/usr/bin/env bash
#
# Run the ChaCha20 benchmark on this machine.
#
#   Usage: ./bench.sh [quota_seconds]      (default quota: 2)
#
# Builds bench/main.exe with the release profile, writes a header with the machine, compiler and git state to reports/bench-<host>-<date>.txt.
# Runs each tier in its own process, pinned to one core on Linux, appending the table of each tier to the file and printing it
# If the openssl binary is installed, its ChaCha20 is also measured with "openssl speed".

set -euo pipefail

cd "$(dirname "$0")"

quota="${1:-2}"
os="$(uname -s)"
host="$(hostname -s)"
out="reports/bench-${host}-$(date +%Y-%m-%d-%H%M).txt"
exe=_build/default/bench/main.exe

# The tiers to run (from bench/main.ml).
tiers=(vanilla scalar_unboxed simd libsodium libsodium_ctypes mirage_crypto cryptokit blit nop)

# The message sizes for openssl speed (the same as in bench/main.ml).
openssl_sizes=(64 256 1024 1350 8192 65536 1048576)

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

throughput_table() {
    awk '
# Reads a core_bench table. For each "<tier>:<size>" row, finds Time/Run (the
# first value with a time unit) and prints throughput. Skips the nop tier.
function to_ns(tok,   v, u) {
  gsub(/_/, "", tok)
  u = tok; sub(/^[0-9.]+/, "", u)
  v = tok + 0
  if (u == "ns") return v
  if (u == "us") return v * 1e3
  if (u == "ms") return v * 1e6
  if (u == "s")  return v * 1e9
  return -1
}
BEGIN {
  printf "%-26s %12s %10s\n", "name", "MB/s", "ns/byte"
}
$1 ~ /^[a-z_0-9]+:[0-9]+$/ && $1 !~ /^nop:/ {
  split($1, p, ":"); size = p[2] + 0
  for (i = 2; i <= NF; i++) {
    if ($i ~ /^[0-9][0-9_.]*(ns|us|ms|s)$/) { ns = to_ns($i); break }
  }
  if (ns > 0 && size > 0) {
    nsb = ns / size
    printf "%-26s %12.1f %10.3f\n", $1, 1000 / nsb, nsb
  }
  ns = -1
}
    '
}

# Run one tier in its own process and append its table to the result file.
# BENCH_TIER tells bench/main.exe which tier to run.
run_tier() {
    local tier="$1"
    {
        echo
        echo "## tier: ${tier}"
    } >>"$out"
    local table
    table="$(BENCH_TIER="$tier" ${pin[@]+"${pin[@]}"} "$exe" "${bench_flags[@]}")"
    {
        echo "$table"
        if [ "$tier" != nop ]; then
            echo
            echo "throughput (MB/s = 10^6 bytes per second)"
            echo "$table" | throughput_table
        fi
    } >>"$out"
}

# run_openssl <name> [OPENSSL_ia32cap value]
# OPENSSL_ia32cap hides CPU features from OpenSSL (https://docs.openssl.org/3.5/man3/OPENSSL_ia32cap/).
run_openssl() {
    local name="$1" cap="${2:-}" size bytes_per_s
    {
        echo
        echo "## openssl speed: ${name}"
        echo "# $(openssl version)${cap:+, OPENSSL_ia32cap=${cap}}"
        echo "# The key and nonce are set only once and are not part of the time, unlike in the tiers above. This favours OpenSSL for small messages."
        echo
        echo "throughput (MB/s = 10^6 bytes per second)"
        printf "%-26s %12s %10s\n" "name" "MB/s" "ns/byte"
    } >>"$out"
    for size in "${openssl_sizes[@]}"; do
        bytes_per_s="$(env ${cap:+"OPENSSL_ia32cap=${cap}"} ${pin[@]+"${pin[@]}"} \
            openssl speed -mr -evp chacha20 -bytes "$size" -seconds 2 | awk -F: '/^\+F:/ { print $4 }')"
        awk -v name="${name}:${size}" -v b="$bytes_per_s" \
            'BEGIN { printf "%-26s %12.1f %10.3f\n", name, b / 1e6, 1e9 / b }' >>"$out"
    done
}

# ----------------------------------------------------------------

mkdir -p reports
dune build --profile release bench/main.exe

print_context >"$out"

for tier in "${tiers[@]}"; do
    run_tier "$tier"
done

if [[ "$(openssl version 2>/dev/null)" == OpenSSL* ]]; then
    run_openssl openssl
    if [ "$(uname -m)" = x86_64 ]; then
        # Hide AVX512F (bit 16) and AVX512V (bit 31) so that OpenSSL uses AVX2 like the simd tier.
        run_openssl openssl_avx2 ":~0x80010000"
    fi
else
    printf "\n## openssl speed: skipped, OpenSSL is not installed\n" >>"$out"
fi

cat "$out"
echo
echo "Result file: $out"
