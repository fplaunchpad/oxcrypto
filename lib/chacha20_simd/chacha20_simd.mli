val encrypt :
  key:bytes ->
  counter:int32 ->
  nonce:bytes ->
  plaintext:bytes ->
  ciphertext:bytes ->
  unit
(** ChaCha20 encryption (RFC 8439) with SIMD instructions. On amd64 it uses
    vector instructions and falls back to the scalar implementation on other
    architectures.

    Raises [Invalid_argument] if [counter] plus the number of 64-byte blocks in
    the message exceeds 2^32 (256 GiB when [counter] is 0), as the 32-bit block
    counter would wrap around and reuse the keystream. See
    {{:https://www.rfc-editor.org/info/rfc8439/#section-2.3} RFC 8439, section
      2.3}. *)
