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

## Gaps in OxCaml (`5.4.0+ox`)

### No rotate instruction for 32-bit integers

ChaCha20 does four 32-bit rotates in every quarter-round. Both arm64 (`ror`) and x86 (`rol`, `rorx`) have a single-instruction rotate, but OxCaml does not emit one for the usual idiom, `logor (shift_left x n) (shift_right_logical x (32 - n))`.

- On arm64 a rotate of an `int32_u` compiles to 5 instructions (`and`, shift, shift, `orr`, `sxtw`) instead of 1.
- On x86 it compiles to 4 instructions (`mov`, `shr`, `shl`, `or`) instead of 1.

How `Rotate.rotl32` deals with this, chosen at build time by the architecture of the compiler:

- amd64: the x86 compiler exposes the `rorx` instruction as a builtin, `caml_bmi2_rorx_int32`, which is used. This requires a CPU with [BMI2](https://en.wikipedia.org/wiki/X86_Bit_manipulation_instruction_set) and crashes with an illegal instruction on an older one.
- arm64 and any other architecture: there is no rotate primitive in OxCaml on arm64, so it falls back to the generic implementation.
