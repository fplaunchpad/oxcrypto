# oxcrypto

OCaml's cryptographic ecosystem currently relies on high-performance implementations written in C, wrapped by thin OCaml bindings. [OxCaml](https://oxcaml.org/) was created to close the performance gap between OCaml and Rust. In the Rust ecosystem, by contrast, cryptographic libraries are implemented directly in Rust itself, without falling back to C. This project investigates whether the same is achievable in OxCaml: implementing cryptographic primitives natively, rather than wrapping existing C implementations.

---

The project currently implements ChaCha20 encryption ([RFC 8439](https://www.rfc-editor.org/info/rfc8439/)). On x86-64, the OxCaml version is faster than libsodium and reaches 93 to 94% of the speed of OpenSSL's AVX2 assembly on long messages.

> [!WARNING]
> This is a research project and is not meant for production use. ChaCha20 on its own does not detect a modified message (there is no Poly1305 authenticator here) and keys are not erased from memory.

## Results

ChaCha20 encryption throughput in MB/s, higher is better.

| Implementation | Written in | Description |
|---|---|---|
| vanilla | plain OCaml | The baseline RFC 8439 reference implementation without any OxCaml features |
| scalar_unboxed | OxCaml | Optimised scalar version, using OxCaml features and other improvements |
| simd | OxCaml | AVX2 version for x86-64, falls back to `scalar_unboxed` on other architectures |
| [libsodium](https://github.com/jedisct1/libsodium) | C library | SIMD (AVX2) on x86, plain scalar C on arm64 |
| [mirage_crypto](https://github.com/mirage/mirage-crypto/) | OCaml library, C stubs | The ChaCha20 core is scalar C with no SIMD (the reference state-of-the-art OCaml implementation) |
| [cryptokit](https://github.com/xavierleroy/cryptokit) | OCaml library, C stubs | The ChaCha20 core is scalar C with no SIMD |
| [OpenSSL](https://github.com/openssl/openssl) | assembly | Measured with `openssl speed`, with AVX2 only and with its default choice for this CPU (AVX-512VL) |

**Intel Xeon Gold 5120 (x86-64)**, [full report](./reports/bench-linux_x86-2026-12-24-1154.txt)

| | 64 B | 256 B | 1 KB | 1350 B | 8 KB | 64 KB | 1 MB |
|---|---:|---:|---:|---:|---:|---:|---:|
| vanilla | 8.3 | 8.4 | 8.4 | 8.1 | 8.4 | 8.4 | 8.4 |
| cryptokit | 52 | 127 | 197 | 149 | 158 | 162 | 150 |
| mirage_crypto | 137 | 220 | 259 | 251 | 210 | 214 | 198 |
| scalar_unboxed | 224 | 276 | 292 | 279 | 299 | 299 | 299 |
| libsodium 1.0.18 (AVX2) | 237 | 564 | 1347 | 964 | 1599 | 1632 | 1627 |
| **simd (AVX2)** | **316** | **970** | **1552** | **1493** | **1732** | **1732** | **1729** |
| OpenSSL 3.5.5 (AVX2 only) | 329 | 742 | 1651 | 1194 | 1836 | 1870 | 1849 |
| OpenSSL 3.5.5 (default) | 349 | 961 | 2221 | 1571 | 2707 | 2784 | 2739 |

The small sizes favour OpenSSL as `openssl speed` does not time the key and nonce setup, while the other rows include it, along with about 61 ns per call for the benchmark itself.

---

## Usage

The package is not published to an opam repository. Install it from GitHub in a switch with the OxCaml compiler ([Setup](#setup)):

```sh
opam pin add oxcrypto git+https://github.com/fplaunchpad/oxcrypto.git
```

Then add `oxcrypto` to the `libraries` field of your dune file:

```ocaml
let encrypt ~key ~nonce plaintext =
  let ciphertext = Bytes.create (Bytes.length plaintext) in
  Oxcrypto.Chacha20.encrypt ~key ~counter:1l ~nonce ~plaintext ~ciphertext;
  ciphertext
```

`key` is 32 bytes and `nonce` is 12 bytes. Decryption is the same operation, with the ciphertext passed as `plaintext`. **Never use the same key and nonce for two messages.**

`encrypt` uses the SIMD version on x86-64 and the scalar version on other architectures. `Oxcrypto.Chacha20.Scalar.encrypt` and `Oxcrypto.Chacha20.Vanilla.encrypt` can be used to compare the other implementations. They take the same arguments and give the same output.

---

## Setup

Requires a CPU with AVX2 and BMI2 on x86-64 (Intel Haswell or AMD Zen, and later).

Toolchain version: `oxcaml-compiler.5.4.0-ox9`

```sh
opam switch create oxcaml --repos ox=git+https://github.com/oxcaml/opam-repository.git,default --empty
eval $(opam env)
opam switch import opam-oxcaml.export.json
```

### Install dependencies

The switch import above installs everything except [`ocaml_simd`](https://github.com/janestreet/ocaml_simd), which is needed on x86-64 only (it does not build on arm64):

```sh
opam install ocaml_simd
```

Additionally, the tests and benchmarks need [`libsodium`](https://github.com/jedisct1/libsodium) and `pkg-config`. The benchmark also uses the [`openssl`](https://github.com/openssl/openssl) binary if it is installed.

## Build & test

```sh
dune build # release profile by default (see dune-workspace)
dune runtest # this runs all the tests, including the slow differential tests comparing with the libsodium implementation
ALCOTEST_QUICK_TESTS=true dune runtest # run only the fast tests
```

### Benchmark

Compares the OxCaml implementations against libsodium (direct and via ctypes), mirage-crypto and cryptokit, from 64 B to 1 MB, and adds the results of `openssl speed` for the same sizes. The run is pinned to one core on Linux.

```sh
./bench.sh
```

The bench reports are present in `reports/bench-<host>-<date>.txt`. 

---

## Gaps in OxCaml (`5.4.0+ox`)

### SIMD on arm64 and AVX-512

[`ocaml_simd`](https://github.com/janestreet/ocaml_simd) has only x86-64 intrinsics up to AVX2. It has no NEON intrinsics and does not build on arm64.

AVX512 intrinsics were [added to the compiler](https://github.com/oxcaml/oxcaml/pull/6578) after `5.4.0-ox9`, the latest version in the OxCaml opam repository at the time of writing. Future work involves using them once a newer version is available.

### No rotate instruction for 32-bit integers

ChaCha20 does four 32-bit rotates in every quarter-round. Both arm64 and x86 have single-instruction rotates but OxCaml does not emit one for the typical [(shift left) or (shift right)] pattern, generating 3 to 4 additional instructions instead.

The x86 compiler exposes the `rorx` instruction as a compiler builtin `caml_bmi2_rorx_int32`, which is used. This requires a CPU with [BMI2](https://en.wikipedia.org/wiki/X86_Bit_manipulation_instruction_set) and crashes with an illegal instruction on an older one.

---

## Future work

- AVX512 version of ChaCha20 for x86
- Poly1305 and the ChaCha20-Poly1305 AEAD algorithm
- SIMD version of ChaCha20 for arm64 with NEON intrinsics
- Other cryptographic primitives
