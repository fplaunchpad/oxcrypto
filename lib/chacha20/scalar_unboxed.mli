val quarter_round_arr :
  int32_u array @ local -> int -> int -> int -> int -> unit

val encrypt :
  key:bytes ->
  counter:int32 ->
  nonce:bytes ->
  plaintext:bytes ->
  ciphertext:bytes ->
  unit
