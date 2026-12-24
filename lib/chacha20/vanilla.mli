val quarter_round :
  int32 * int32 * int32 * int32 -> int32 * int32 * int32 * int32

val chacha20_block : key:bytes -> counter:int32 -> nonce:bytes -> bytes

val encrypt :
  key:bytes ->
  counter:int32 ->
  nonce:bytes ->
  plaintext:bytes ->
  ciphertext:bytes ->
  unit
(** ChaCha20 encryption (RFC 8439).

    Raises [Invalid_argument] if [counter] plus the number of 64-byte blocks in
    the message exceeds 2^32 (256 GiB when [counter] is 0), as the 32-bit block
    counter would wrap around and reuse the keystream. See
    {{:https://www.rfc-editor.org/info/rfc8439/#section-2.3} RFC 8439, section
      2.3}. *)
