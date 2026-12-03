(** [rotl32 x n] rotates the low 32 bits of [x] left by [n] bits, where
    [0 < n < 32]. The upper 32 bits of [x] may hold garbage and those of the
    result are unspecified.

    [n] should be written as a literal at the call site. The amd64
    implementation then compiles to a single rotate instruction; a non-literal
    one is still correct but uses the slower generic path. *)

val rotl32 : int64_u -> int -> int64_u
