(* Portable rotate to be used when no rotate primitive is available. *)

module L = Stdlib_upstream_compatible.Int64_u

let[@inline] [@zero_alloc] rotl32 x n : int64_u =
  L.logor (L.shift_left x n)
    (* mask the high 32 bits which may contain carries and garbage *)
    (L.shift_right_logical (L.logand x #0xFFFFFFFFL) (32 - n))
