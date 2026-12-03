# OxCaml-Crypto

[Read the project manifesto](./manifesto.md)

OCaml's cryptographic ecosystem currently relies on high-performance implementations written in C, wrapped by thin OCaml bindings. [OxCaml](https://oxcaml.org/) was created to close the performance gap between OCaml and Rust. In the Rust ecosystem, by contrast, cryptographic libraries are implemented directly in Rust itself, without falling back to C. This project investigates whether the same is achievable in OxCaml: implementing cryptographic primitives natively, rather than wrapping existing C implementations.

---

## Setup

Toolchain version: `oxcaml-compiler.5.4.0-ox9`

```sh
opam switch create oxcaml --repos ox=git+https://github.com/oxcaml/opam-repository.git,default --empty
eval $(opam env)
opam switch import opam-oxcaml.export.json
```

### Install dependencies

```sh
opam install . --deps-only --with-test
```

Additionally, the tests and benchmarks need `libsodium` and `pkg-config`.

## Build & test

```sh
dune build # release profile by default (see dune-workspace)
dune runtest # this runs all the tests, including the slow differential tests comparing the libsodium implementation
ALCOTEST_QUICK_TESTS=true dune runtest # run only the fast tests
```

### Benchmark

Compares the OxCaml implementations against libsodium (direct and via ctypes), mirage-crypto and cryptokit, from 64 B to 1 MB. The run is pinned to one core on Linux.

```sh
./bench.sh
```

The bench reports are present in `reports/bench-<host>-<date>.txt`. 

---

# Notes

## Gaps in OxCaml (`5.4.0+ox` on arm64)

### No rotate instruction for 32-bit integers

ChaCha20 does four 32-bit rotates in every quarter-round. arm64 has a single-instruction rotate (`ror`), but OxCaml does not emit it:

- A rotate of an `int32_u` compiles to 5 instructions (`and`, shift, shift, `orr`, `sxtw`) instead of 1.
- The usual idiom, `logor (shift_left x n) (shift_right_logical x (32 - n))`, is not recognised as a rotate.
