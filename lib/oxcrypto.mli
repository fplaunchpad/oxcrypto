(** Cryptographic primitives in OxCaml. This is a research project and is not
    meant for production use. *)

module Chacha20 : sig
  val encrypt :
    key:bytes ->
    counter:int32 ->
    nonce:bytes ->
    plaintext:bytes ->
    ciphertext:bytes ->
    unit
  (** ChaCha20 encryption (RFC 8439). Decryption is the same operation, with the
      ciphertext passed as [plaintext]. It uses AVX2 instructions on amd64 and a
      scalar implementation on other architectures.

      [key] is 32 bytes and [nonce] is 12 bytes. The result is written to
      [ciphertext], which must be at least as long as [plaintext].

      Never use the same [key] and [nonce] for two messages. The output is not
      authenticated, so a modified message is not detected.

      Raises [Invalid_argument] if a buffer is too short or if [counter] plus
      the number of 64-byte blocks in the message exceeds 2^32. *)

  (** The implementations below give the same output as {!encrypt} and are meant
      for comparisons. *)

  (** Scalar OxCaml without heap allocation. {!encrypt} uses it on architectures
      other than amd64. *)
  module Scalar : sig
    val encrypt :
      key:bytes ->
      counter:int32 ->
      nonce:bytes ->
      plaintext:bytes ->
      ciphertext:bytes ->
      unit
    (** Same as {!Chacha20.encrypt}. *)
  end

  (** Plain OCaml without any OxCaml features. *)
  module Vanilla : sig
    val encrypt :
      key:bytes ->
      counter:int32 ->
      nonce:bytes ->
      plaintext:bytes ->
      ciphertext:bytes ->
      unit
    (** Same as {!Chacha20.encrypt}. *)
  end
end
