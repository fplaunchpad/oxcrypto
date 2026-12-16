module I32 = Stdlib_upstream_compatible.Int32_u
module I64 = Stdlib_upstream_compatible.Int64_u
module I32x4 = Ocaml_simd_sse.Int32x4
module I8x16 = Ocaml_simd_sse.Int8x16
module I64x2 = Ocaml_simd_sse.Int64x2

external get32u : bytes -> int -> int32 = "%caml_bytes_get32u"

(* A rotation by a multiple of 8 bits can be performed using a one byte shuffle (pshufb). The others require two shifts and an or with the shift amounts being literals. 
rotl16, rotl8, rotl12 and rotl7 are the required rotates for the ChaCha20 quarter round (https://www.rfc-editor.org/info/rfc8439/#section-2.1). *)

(* I8x16.shuffle is the intrinsic for pshufb (https://intel.github.io/SDM/instruction/PSHUFB.html) *)
let[@inline always] shuffle_bytes (x : I32x4.t) (pattern : I32x4.t) : I32x4.t =
  I32x4.of_int8x16_bits
    (I8x16.shuffle
       ~pattern:(I8x16.of_int32x4_bits pattern)
       (I8x16.of_int32x4_bits x))

let[@inline always] rotl16 x =
  (* #0x01000302l performs a rotl16 from the original #0x03020100l index representation of [x] *)
  shuffle_bytes x
    (I32x4.const #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El)

let[@inline always] rotl8 x =
  (* #0x02010003l performs a rotl8 from the original #0x03020100l index representation of [x] *)
  shuffle_bytes x
    (I32x4.const #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl)

let[@inline always] rotl12 x =
  I32x4.( lor )
    (I32x4.shifti_left_logical #12L x)
    (I32x4.shifti_right_logical #20L x)

let[@inline always] rotl7 x =
  I32x4.( lor )
    (I32x4.shifti_left_logical #7L x)
    (I32x4.shifti_right_logical #25L x)

(* The 4x4 ChaCha20 state is held as four rows [a], [b], [c], [d] of four 32-bit words. A column round operation proceeds on all 4 columns at once. *)
let[@inline always] [@zero_alloc] column_quarter_round a b c d =
  let a = I32x4.add a b in
  let d = rotl16 (I32x4.( lxor ) d a) in
  let c = I32x4.add c d in
  let b = rotl12 (I32x4.( lxor ) b c) in
  let a = I32x4.add a b in
  let d = rotl8 (I32x4.( lxor ) d a) in
  let c = I32x4.add c d in
  let b = rotl7 (I32x4.( lxor ) b c) in
  #(a, b, c, d)

(* The diagonal round is the column round after rotating the lanes of row [b] by one, row [c] by two and row [d] by three. 
  I32x4.shuffle is the intrinsic for _mm_shuffle_ps (https://www.intel.com/content/www/us/en/docs/intrinsics-guide/index.html#text=_mm_shuffle_ps&ig_expand=6047).
  [%shuffle i0, i1, i2, i3] is a ppx to generate the 8-bit immediate shuffle mask. *)
let[@inline always] lane_rot1 x = I32x4.shuffle [%shuffle 1, 2, 3, 0] x x
let[@inline always] lane_rot2 x = I32x4.shuffle [%shuffle 2, 3, 0, 1] x x
let[@inline always] lane_rot3 x = I32x4.shuffle [%shuffle 3, 0, 1, 2] x x

(* Runs the 20 rounds on the state [a0 b0 c0 d0] and adds the state back. *)
let[@inline always] [@zero_alloc] rounds (a0 : I32x4.t) (b0 : I32x4.t)
    (c0 : I32x4.t) (d0 : I32x4.t) : #(I32x4.t * I32x4.t * I32x4.t * I32x4.t) =
  let mutable a = a0 in
  let mutable b = b0 in
  let mutable c = c0 in
  let mutable d = d0 in
  for _ = 1 to 10 do
    let #(a1, b1, c1, d1) = column_quarter_round a b c d in
    let #(a2, b2, c2, d2) =
      column_quarter_round a1 (lane_rot1 b1) (lane_rot2 c1) (lane_rot3 d1)
    in
    a <- a2;
    (* inverting the lane rotation *)
    b <- lane_rot3 b2;
    c <- lane_rot2 c2;
    d <- lane_rot1 d2
  done;
  #(I32x4.add a a0, I32x4.add b b0, I32x4.add c c0, I32x4.add d d0)

(* Interleaving rounds for two blocks for ILP. 
Rows [a0], [b0] and [c0] are shared and the block counters held in [d0] and [d1] differ. *)
let[@inline always] [@zero_alloc] two_block_rounds (a : I32x4.t) (b : I32x4.t)
    (c : I32x4.t) (d0 : I32x4.t) (d1 : I32x4.t) =
  let mutable ax = a in
  let mutable bx = b in
  let mutable cx = c in
  let mutable dx = d0 in
  let mutable ay = a in
  let mutable by = b in
  let mutable cy = c in
  let mutable dy = d1 in
  for _ = 1 to 10 do
    let #(ax1, bx1, cx1, dx1) = column_quarter_round ax bx cx dx in
    let #(ay1, by1, cy1, dy1) = column_quarter_round ay by cy dy in
    let #(ax2, bx2, cx2, dx2) =
      column_quarter_round ax1 (lane_rot1 bx1) (lane_rot2 cx1) (lane_rot3 dx1)
    in
    let #(ay2, by2, cy2, dy2) =
      column_quarter_round ay1 (lane_rot1 by1) (lane_rot2 cy1) (lane_rot3 dy1)
    in
    ax <- ax2;
    bx <- lane_rot3 bx2;
    cx <- lane_rot2 cx2;
    dx <- lane_rot1 dx2;
    ay <- ay2;
    by <- lane_rot3 by2;
    cy <- lane_rot2 cy2;
    dy <- lane_rot1 dy2
  done;
  #( I32x4.add ax a,
     I32x4.add bx b,
     I32x4.add cx c,
     I32x4.add dx d0,
     I32x4.add ay a,
     I32x4.add by b,
     I32x4.add cy c,
     I32x4.add dy d1 )

let[@inline] [@zero_alloc] xor_tail_keystream_message ~(plaintext : bytes)
    ~(ciphertext : bytes) ~(len : int) (off : int) (k : I32x4.t) =
  if off + 16 <= len then
    I32x4.Bytes.unsafe_set ciphertext ~byte:off
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:off) k)
    (* scalar tail for the remaining bytes which are not a multiple of the SIMD-block size *)
  else if off < len then
    (* I64x2.extract0 extracts the lower lane *)
    let lo = I64x2.extract0 (I64x2.of_int32x4_bits k) in
    let hi =
      I64x2.extract0
        (I64x2.of_int32x4_bits (I32x4.shuffle [%shuffle 2, 3, 2, 3] k k))
    in
    for i = 0 to len - off - 1 do
      let word = if i < 8 then lo else hi in
      let key_byte =
        (* i land 7 is equivalent to i mod 8 (i = 8.q + r = q<<3 + r) *)
        I64.to_int (I64.shift_right_logical word ((i land 7) lsl 3)) land 0xFF
      in
      let plain_byte = Char.code (Bytes.unsafe_get plaintext (off + i)) in
      Bytes.unsafe_set ciphertext (off + i)
        (Char.unsafe_chr (plain_byte lxor key_byte))
    done

let[@zero_alloc] encrypt ~key ~counter ~nonce ~plaintext ~ciphertext =
  if Bytes.length key < 32 then
    invalid_arg "Chacha20_simd.encrypt: key is shorter than 32 bytes";
  if Bytes.length nonce < 12 then
    invalid_arg "Chacha20_simd.encrypt: nonce is shorter than 12 bytes";
  let len = Bytes.length plaintext in
  if Bytes.length ciphertext < len then
    invalid_arg "Chacha20_simd.encrypt: ciphertext is shorter than plaintext";

  (* rows of the initial state (https://www.rfc-editor.org/info/rfc8439/#section-2.3) *)
  let a0 = I32x4.const #0x61707865l #0x3320646el #0x79622d32l #0x6b206574l in
  let b0 = I32x4.Bytes.unsafe_get key ~byte:0 in
  let c0 = I32x4.Bytes.unsafe_get key ~byte:16 in
  let d0 =
    I32x4.set (I32.of_int32 counter)
      (I32.of_int32 (get32u nonce 0))
      (I32.of_int32 (get32u nonce 4))
      (I32.of_int32 (get32u nonce 8))
  in
  let const_blkctr_incr_1 = I32x4.const #1l #0l #0l #0l in

  let const_blkctr_incr_2 = I32x4.const #2l #0l #0l #0l in

  let mutable d = d0 in
  let full_blocks = len / 64 in
  let block_pairs = full_blocks / 2 in

  for j = 0 to block_pairs - 1 do
    let #(ka0, kb0, kc0, kd0, ka1, kb1, kc1, kd1) =
      two_block_rounds a0 b0 c0 d (I32x4.add d const_blkctr_incr_1)
    in
    d <- I32x4.add d const_blkctr_incr_2;

    let off = j * 128 in
    I32x4.Bytes.unsafe_set ciphertext ~byte:off
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:off) ka0);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 16)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 16)) kb0);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 32)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 32)) kc0);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 48)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 48)) kd0);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 64)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 64)) ka1);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 80)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 80)) kb1);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 96)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 96)) kc1);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 112)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 112)) kd1)
  done;

  (* remaining full block for odd number of total blocks *)
  for j = block_pairs * 2 to full_blocks - 1 do
    let #(ka, kb, kc, kd) = rounds a0 b0 c0 d in
    d <- I32x4.add d const_blkctr_incr_1;
    let off = j * 64 in
    I32x4.Bytes.unsafe_set ciphertext ~byte:off
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:off) ka);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 16)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 16)) kb);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 32)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 32)) kc);
    I32x4.Bytes.unsafe_set ciphertext ~byte:(off + 48)
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:(off + 48)) kd)
  done;

  (* remaining portion of the plaintext *)
  if len mod 64 <> 0 then (
    let #(ka, kb, kc, kd) = rounds a0 b0 c0 d in
    let off = full_blocks * 64 in
    xor_tail_keystream_message ~plaintext ~ciphertext ~len off ka;
    xor_tail_keystream_message ~plaintext ~ciphertext ~len (off + 16) kb;
    xor_tail_keystream_message ~plaintext ~ciphertext ~len (off + 32) kc;
    xor_tail_keystream_message ~plaintext ~ciphertext ~len (off + 48) kd)
