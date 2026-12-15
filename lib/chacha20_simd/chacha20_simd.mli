(** ChaCha20 encryption with SIMD instructions. On amd64 it uses vector
    instructions and falls back to the scalar implementation on other
    architectures. *)

val encrypt :
  key:bytes ->
  counter:int32 ->
  nonce:bytes ->
  plaintext:bytes ->
  ciphertext:bytes ->
  unit
