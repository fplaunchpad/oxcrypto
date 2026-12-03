(* [rotl32 x n] rotates left, which is a rotate right by [32 - n]. *)

module L = Stdlib_upstream_compatible.Int64_u

(* The builtin reads only the lower 32 bits of the passed in 64-bit value.
[caml_vec128_unreachable] is used as placeholder for the bytecode compiler and [caml_bmi2_rorx_int32] is the amd64 compiler intrinsic, which emits the [rorx] instruction *)
external rorx : (int[@untagged]) -> int64_u -> int64_u
  = "caml_vec128_unreachable" "caml_bmi2_rorx_int32"
[@@noalloc] [@@builtin]

let[@inline] [@zero_alloc] rotl32_generic x n : int64_u =
  L.logor (L.shift_left x n)
    (L.shift_right_logical (L.logand x #0xFFFFFFFFL) (32 - n))

let[@inline] [@zero_alloc] rotl32 (x : int64_u) n : int64_u =
  match n with
  | 1 -> rorx 31 x
  | 2 -> rorx 30 x
  | 3 -> rorx 29 x
  | 4 -> rorx 28 x
  | 5 -> rorx 27 x
  | 6 -> rorx 26 x
  | 7 -> rorx 25 x
  | 8 -> rorx 24 x
  | 9 -> rorx 23 x
  | 10 -> rorx 22 x
  | 11 -> rorx 21 x
  | 12 -> rorx 20 x
  | 13 -> rorx 19 x
  | 14 -> rorx 18 x
  | 15 -> rorx 17 x
  | 16 -> rorx 16 x
  | 17 -> rorx 15 x
  | 18 -> rorx 14 x
  | 19 -> rorx 13 x
  | 20 -> rorx 12 x
  | 21 -> rorx 11 x
  | 22 -> rorx 10 x
  | 23 -> rorx 9 x
  | 24 -> rorx 8 x
  | 25 -> rorx 7 x
  | 26 -> rorx 6 x
  | 27 -> rorx 5 x
  | 28 -> rorx 4 x
  | 29 -> rorx 3 x
  | 30 -> rorx 2 x
  | 31 -> rorx 1 x
  | _ -> rotl32_generic x n
