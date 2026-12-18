module I32 = Stdlib_upstream_compatible.Int32_u
module I64 = Stdlib_upstream_compatible.Int64_u
module I32x4 = Ocaml_simd_sse.Int32x4
module I8x16 = Ocaml_simd_sse.Int8x16
module I64x2 = Ocaml_simd_sse.Int64x2
module I32x8 = Ocaml_simd_avx.Int32x8
module I8x32 = Ocaml_simd_avx.Int8x32

external get32u : bytes -> int -> int32 = "%caml_bytes_get32u"

(* A rotation by a multiple of 8 bits can be performed using a one byte shuffle (pshufb). The others require two shifts and an or with the shift amounts being literals. 
rotl16, rotl8, rotl12 and rotl7 are the required rotates for the ChaCha20 quarter round (https://www.rfc-editor.org/info/rfc8439/#section-2.1). *)

(* I8x16.shuffle is the intrinsic for pshufb (https://intel.github.io/SDM/instruction/PSHUFB.html) *)
let[@inline always] shuffle_bytes_128 (x : I32x4.t) (pattern : I32x4.t) :
    I32x4.t =
  I32x4.of_int8x16_bits
    (I8x16.shuffle
       ~pattern:(I8x16.of_int32x4_bits pattern)
       (I8x16.of_int32x4_bits x))

let[@inline always] rotl16_128 x =
  (* #0x01000302l performs a rotl16 from the original #0x03020100l index representation of [x] *)
  shuffle_bytes_128 x
    (I32x4.const #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El)

let[@inline always] rotl8_128 x =
  (* #0x02010003l performs a rotl8 from the original #0x03020100l index representation of [x] *)
  shuffle_bytes_128 x
    (I32x4.const #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl)

let[@inline always] rotl12_128 x =
  I32x4.( lor )
    (I32x4.shifti_left_logical #12L x)
    (I32x4.shifti_right_logical #20L x)

let[@inline always] rotl7_128 x =
  I32x4.( lor )
    (I32x4.shifti_left_logical #7L x)
    (I32x4.shifti_right_logical #25L x)

(* The 4x4 ChaCha20 state is held as four rows [a], [b], [c], [d] of four 32-bit words. A column round operation proceeds on all 4 columns at once. *)
let[@inline always] [@zero_alloc] column_quarter_round_128 a b c d =
  let a = I32x4.add a b in
  let d = rotl16_128 (I32x4.( lxor ) d a) in
  let c = I32x4.add c d in
  let b = rotl12_128 (I32x4.( lxor ) b c) in
  let a = I32x4.add a b in
  let d = rotl8_128 (I32x4.( lxor ) d a) in
  let c = I32x4.add c d in
  let b = rotl7_128 (I32x4.( lxor ) b c) in
  #(a, b, c, d)

(* The diagonal round is the column round after rotating the lanes of row [b] by one, row [c] by two and row [d] by three. 
  I32x4.shuffle is the intrinsic for _mm_shuffle_ps (https://www.intel.com/content/www/us/en/docs/intrinsics-guide/index.html#text=_mm_shuffle_ps&ig_expand=6047).
  [%shuffle i0, i1, i2, i3] is a ppx to generate the 8-bit immediate shuffle mask. *)
let[@inline always] lane_rot1_128 x = I32x4.shuffle [%shuffle 1, 2, 3, 0] x x
let[@inline always] lane_rot2_128 x = I32x4.shuffle [%shuffle 2, 3, 0, 1] x x
let[@inline always] lane_rot3_128 x = I32x4.shuffle [%shuffle 3, 0, 1, 2] x x

(* Runs the 20 rounds on the state [a0 b0 c0 d0] and adds the state back. *)
let[@inline always] [@zero_alloc] rounds (a0 : I32x4.t) (b0 : I32x4.t)
    (c0 : I32x4.t) (d0 : I32x4.t) : #(I32x4.t * I32x4.t * I32x4.t * I32x4.t) =
  let mutable a = a0 in
  let mutable b = b0 in
  let mutable c = c0 in
  let mutable d = d0 in
  for _ = 1 to 10 do
    let #(a1, b1, c1, d1) = column_quarter_round_128 a b c d in
    let #(a2, b2, c2, d2) =
      column_quarter_round_128 a1 (lane_rot1_128 b1) (lane_rot2_128 c1)
        (lane_rot3_128 d1)
    in
    a <- a2;
    (* inverting the lane rotation *)
    b <- lane_rot3_128 b2;
    c <- lane_rot2_128 c2;
    d <- lane_rot1_128 d2
  done;
  #(I32x4.add a a0, I32x4.add b b0, I32x4.add c c0, I32x4.add d d0)

(* Operations for AVX2 256-bit vectors holding two blocks. *)
let[@inline always] shuffle_bytes_256 (x : I32x8.t) (pattern : I32x8.t) :
    I32x8.t =
  I32x8.of_int8x32_bits
    (I8x32.shuffle_lanes
       ~pattern:(I8x32.of_int32x8_bits pattern)
       (I8x32.of_int32x8_bits x))

let[@inline always] rotl16_256 x =
  shuffle_bytes_256 x
    (I32x8.const #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El
       #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El)

let[@inline always] rotl8_256 x =
  shuffle_bytes_256 x
    (I32x8.const #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl
       #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl)

let[@inline always] rotl12_256 x =
  I32x8.( lor )
    (I32x8.shifti_left_logical #12L x)
    (I32x8.shifti_right_logical #20L x)

let[@inline always] rotl7_256 x =
  I32x8.( lor )
    (I32x8.shifti_left_logical #7L x)
    (I32x8.shifti_right_logical #25L x)

let[@inline always] [@zero_alloc] column_quarter_round_256 a b c d =
  let a = I32x8.add a b in
  let d = rotl16_256 (I32x8.( lxor ) d a) in
  let c = I32x8.add c d in
  let b = rotl12_256 (I32x8.( lxor ) b c) in
  let a = I32x8.add a b in
  let d = rotl8_256 (I32x8.( lxor ) d a) in
  let c = I32x8.add c d in
  let b = rotl7_256 (I32x8.( lxor ) b c) in
  #(a, b, c, d)

let[@inline always] lane_rot1_256 x =
  I32x8.permute_lanes [%permute 1, 2, 3, 0] x

let[@inline always] lane_rot2_256 x =
  I32x8.permute_lanes [%permute 2, 3, 0, 1] x

let[@inline always] lane_rot3_256 x =
  I32x8.permute_lanes [%permute 3, 0, 1, 2] x

(* Run 20 rounds on two blocks in 256-bit vectors. 
Rows [a0], [b0] and [c0] are shared and the block counters held in [d0] and [d1] differ. *)
let[@inline always] [@zero_alloc] two_block_rounds (a0 : I32x8.t) (b0 : I32x8.t)
    (c0 : I32x8.t) (d0 : I32x8.t) =
  let mutable a = a0 in
  let mutable b = b0 in
  let mutable c = c0 in
  let mutable d = d0 in
  for _ = 1 to 10 do
    let #(a1, b1, c1, d1) = column_quarter_round_256 a b c d in
    let #(a2, b2, c2, d2) =
      column_quarter_round_256 a1 (lane_rot1_256 b1) (lane_rot2_256 c1)
        (lane_rot3_256 d1)
    in
    a <- a2;
    (* inverting the lane rotation *)
    b <- lane_rot3_256 b2;
    c <- lane_rot2_256 c2;
    d <- lane_rot1_256 d2
  done;
  #(I32x8.add a a0, I32x8.add b b0, I32x8.add c c0, I32x8.add d d0)

(* Run 20 rounds on four blocks as two independent two-block states for ILP that share the rows [a0], [b0] and [c0] with block counters [d0] and [d1]. *)
let[@inline always] [@zero_alloc] four_block_rounds (a0 : I32x8.t)
    (b0 : I32x8.t) (c0 : I32x8.t) (d0 : I32x8.t) (d1 : I32x8.t) =
  let mutable ax = a0 in
  let mutable bx = b0 in
  let mutable cx = c0 in
  let mutable dx = d0 in
  let mutable ay = a0 in
  let mutable by = b0 in
  let mutable cy = c0 in
  let mutable dy = d1 in
  for _ = 1 to 10 do
    let #(ax1, bx1, cx1, dx1) = column_quarter_round_256 ax bx cx dx in
    let #(ay1, by1, cy1, dy1) = column_quarter_round_256 ay by cy dy in
    let #(ax2, bx2, cx2, dx2) =
      column_quarter_round_256 ax1 (lane_rot1_256 bx1) (lane_rot2_256 cx1)
        (lane_rot3_256 dx1)
    in
    let #(ay2, by2, cy2, dy2) =
      column_quarter_round_256 ay1 (lane_rot1_256 by1) (lane_rot2_256 cy1)
        (lane_rot3_256 dy1)
    in
    ax <- ax2;
    bx <- lane_rot3_256 bx2;
    cx <- lane_rot2_256 cx2;
    dx <- lane_rot1_256 dx2;
    ay <- ay2;
    by <- lane_rot3_256 by2;
    cy <- lane_rot2_256 cy2;
    dy <- lane_rot1_256 dy2
  done;
  #( I32x8.add ax a0,
     I32x8.add bx b0,
     I32x8.add cx c0,
     I32x8.add dx d0,
     I32x8.add ay a0,
     I32x8.add by b0,
     I32x8.add cy c0,
     I32x8.add dy d1 )

(* Run 20 rounds on six blocks as three independent two-block states that share the rows [a0], [b0] and [c0] with block counters [d0], [d1] and [d2]. *)
let[@inline always] [@zero_alloc] six_block_rounds (a0 : I32x8.t) (b0 : I32x8.t)
    (c0 : I32x8.t) (d0 : I32x8.t) (d1 : I32x8.t) (d2 : I32x8.t) =
  let mutable ax = a0 in
  let mutable bx = b0 in
  let mutable cx = c0 in
  let mutable dx = d0 in
  let mutable ay = a0 in
  let mutable by = b0 in
  let mutable cy = c0 in
  let mutable dy = d1 in
  let mutable az = a0 in
  let mutable bz = b0 in
  let mutable cz = c0 in
  let mutable dz = d2 in
  for _ = 1 to 10 do
    let #(ax1, bx1, cx1, dx1) = column_quarter_round_256 ax bx cx dx in
    let #(ay1, by1, cy1, dy1) = column_quarter_round_256 ay by cy dy in
    let #(az1, bz1, cz1, dz1) = column_quarter_round_256 az bz cz dz in
    let #(ax2, bx2, cx2, dx2) =
      column_quarter_round_256 ax1 (lane_rot1_256 bx1) (lane_rot2_256 cx1)
        (lane_rot3_256 dx1)
    in
    let #(ay2, by2, cy2, dy2) =
      column_quarter_round_256 ay1 (lane_rot1_256 by1) (lane_rot2_256 cy1)
        (lane_rot3_256 dy1)
    in
    let #(az2, bz2, cz2, dz2) =
      column_quarter_round_256 az1 (lane_rot1_256 bz1) (lane_rot2_256 cz1)
        (lane_rot3_256 dz1)
    in
    ax <- ax2;
    bx <- lane_rot3_256 bx2;
    cx <- lane_rot2_256 cx2;
    dx <- lane_rot1_256 dx2;
    ay <- ay2;
    by <- lane_rot3_256 by2;
    cy <- lane_rot2_256 cy2;
    dy <- lane_rot1_256 dy2;
    az <- az2;
    bz <- lane_rot3_256 bz2;
    cz <- lane_rot2_256 cz2;
    dz <- lane_rot1_256 dz2
  done;
  #( I32x8.add ax a0,
     I32x8.add bx b0,
     I32x8.add cx c0,
     I32x8.add dx d0,
     I32x8.add ay a0,
     I32x8.add by b0,
     I32x8.add cy c0,
     I32x8.add dy d1,
     I32x8.add az a0,
     I32x8.add bz b0,
     I32x8.add cz c0,
     I32x8.add dz d2 )

let[@inline always] [@zero_alloc] xor_two_blocks ~(plaintext : bytes)
    ~(ciphertext : bytes) (off : int) (ka : I32x8.t) (kb : I32x8.t)
    (kc : I32x8.t) (kd : I32x8.t) =
  (* regrouping the keystream blocks from [a0 a1], [b0 b1], [c0 c1], [d0 d1] to [a0 b0], [c0 d0], [a1 b1], [c1 d1] *)
  let ka_hi = I32x8.extract_lane ~idx:#1L ka in
  let kb_hi = I32x8.extract_lane ~idx:#1L kb in
  let kc_hi = I32x8.extract_lane ~idx:#1L kc in
  let kd_hi = I32x8.extract_lane ~idx:#1L kd in
  let block0_ab = I32x8.insert_lane ~idx:#1L ka (I32x8.extract_lane0 kb) in
  let block0_cd = I32x8.insert_lane ~idx:#1L kc (I32x8.extract_lane0 kd) in
  let block1_ab = I32x8.set_lanes ka_hi kb_hi in
  let block1_cd = I32x8.set_lanes kc_hi kd_hi in

  I32x8.Bytes.unsafe_set ciphertext ~byte:off
    (I32x8.( lxor ) (I32x8.Bytes.unsafe_get plaintext ~byte:off) block0_ab);
  I32x8.Bytes.unsafe_set ciphertext ~byte:(off + 32)
    (I32x8.( lxor )
       (I32x8.Bytes.unsafe_get plaintext ~byte:(off + 32))
       block0_cd);
  I32x8.Bytes.unsafe_set ciphertext ~byte:(off + 64)
    (I32x8.( lxor )
       (I32x8.Bytes.unsafe_get plaintext ~byte:(off + 64))
       block1_ab);
  I32x8.Bytes.unsafe_set ciphertext ~byte:(off + 96)
    (I32x8.( lxor )
       (I32x8.Bytes.unsafe_get plaintext ~byte:(off + 96))
       block1_cd)

let[@inline] [@zero_alloc] xor_tail_bytes ~(plaintext : bytes)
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

(* [@regalloc ls] selects the linear scan register allocator (https://github.com/oxcaml/oxcaml/blob/main/backend/regalloc/NOTES.md#linscan) for this function.
The default (irc - https://github.com/oxcaml/oxcaml/blob/main/backend/regalloc/NOTES.md#irc) adds several register copies and spills to each iteration of the six-block round loop while linear scan adds only one copy. *)
let[@zero_alloc] [@regalloc ls] encrypt ~key ~counter ~nonce ~plaintext
    ~ciphertext =
  if Bytes.length key < 32 then
    invalid_arg "Chacha20_simd.encrypt: key is shorter than 32 bytes";
  if Bytes.length nonce < 12 then
    invalid_arg "Chacha20_simd.encrypt: nonce is shorter than 12 bytes";
  let len = Bytes.length plaintext in
  if Bytes.length ciphertext < len then
    invalid_arg "Chacha20_simd.encrypt: ciphertext is shorter than plaintext";

  (* rows of the initial state (https://www.rfc-editor.org/info/rfc8439/#section-2.3) *)
  let a0_128 =
    I32x4.const #0x61707865l #0x3320646el #0x79622d32l #0x6b206574l
  in
  let b0_128 = I32x4.Bytes.unsafe_get key ~byte:0 in
  let c0_128 = I32x4.Bytes.unsafe_get key ~byte:16 in
  let d_initctr_128 =
    I32x4.set (I32.of_int32 counter)
      (I32.of_int32 (get32u nonce 0))
      (I32.of_int32 (get32u nonce 4))
      (I32.of_int32 (get32u nonce 8))
  in
  let const_blkctr_incr_1 = I32x4.const #1l #0l #0l #0l in

  let const_blkctr_incr_2 = I32x4.const #2l #0l #0l #0l in
  let const_blkctr_incr_4 = I32x4.const #4l #0l #0l #0l in
  let const_blkctr_incr_6 = I32x4.const #6l #0l #0l #0l in
  (* the counters of blocks 2 and 3 of a quad are those of blocks 0 and 1, + 2 *)
  let const_blkctr_quad_incr_2 = I32x8.const #2l #0l #0l #0l #2l #0l #0l #0l in

  let mutable d0_128 = d_initctr_128 in
  let full_blocks = len / 64 in

  let six_block_groups = full_blocks / 6 in
  let four_blocks_start = six_block_groups * 6 in
  let four_block_groups = (full_blocks - four_blocks_start) / 4 in
  let two_blocks_start = four_blocks_start + (four_block_groups * 4) in
  let two_block_groups = (full_blocks - two_blocks_start) / 2 in
  let single_block_start = two_blocks_start + (two_block_groups * 2) in

  (* rows of the initial state of 2 blocks in 256-bit vectors *)
  let a0_256 = I32x8.set_lanes a0_128 a0_128 in
  let b0_256 = I32x8.set_lanes b0_128 b0_128 in
  let c0_256 = I32x8.set_lanes c0_128 c0_128 in

  (* six blocks per iteration with three pairs in three independent 256-bit
     states *)
  for j = 0 to six_block_groups - 1 do
    let d0_256 =
      I32x8.set_lanes d0_128 (I32x4.add d0_128 const_blkctr_incr_1)
    in
    let d1_256 = I32x8.add d0_256 const_blkctr_quad_incr_2 in
    let d2_256 = I32x8.add d1_256 const_blkctr_quad_incr_2 in
    let #(ka0, kb0, kc0, kd0, ka1, kb1, kc1, kd1, ka2, kb2, kc2, kd2) =
      six_block_rounds a0_256 b0_256 c0_256 d0_256 d1_256 d2_256
    in
    d0_128 <- I32x4.add d0_128 const_blkctr_incr_6;

    let off = j * (64 * 6) in
    xor_two_blocks ~plaintext ~ciphertext off ka0 kb0 kc0 kd0;
    xor_two_blocks ~plaintext ~ciphertext (off + 128) ka1 kb1 kc1 kd1;
    xor_two_blocks ~plaintext ~ciphertext (off + 256) ka2 kb2 kc2 kd2
  done;

  for j = 0 to four_block_groups - 1 do
    let d0_256 =
      I32x8.set_lanes d0_128 (I32x4.add d0_128 const_blkctr_incr_1)
    in
    let d1_256 = I32x8.add d0_256 const_blkctr_quad_incr_2 in
    let #(ka0, kb0, kc0, kd0, ka1, kb1, kc1, kd1) =
      four_block_rounds a0_256 b0_256 c0_256 d0_256 d1_256
    in
    d0_128 <- I32x4.add d0_128 const_blkctr_incr_4;

    let off = (four_blocks_start + (j * 4)) * 64 in
    xor_two_blocks ~plaintext ~ciphertext off ka0 kb0 kc0 kd0;
    xor_two_blocks ~plaintext ~ciphertext (off + 128) ka1 kb1 kc1 kd1
  done;

  for j = 0 to two_block_groups - 1 do
    let d0_256 =
      I32x8.set_lanes d0_128 (I32x4.add d0_128 const_blkctr_incr_1)
    in
    let #(ka, kb, kc, kd) = two_block_rounds a0_256 b0_256 c0_256 d0_256 in
    d0_128 <- I32x4.add d0_128 const_blkctr_incr_2;

    xor_two_blocks ~plaintext ~ciphertext
      ((two_blocks_start + (j * 2)) * 64)
      ka kb kc kd
  done;

  for j = single_block_start to full_blocks - 1 do
    let #(ka, kb, kc, kd) = rounds a0_128 b0_128 c0_128 d0_128 in
    d0_128 <- I32x4.add d0_128 const_blkctr_incr_1;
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
    let #(ka, kb, kc, kd) = rounds a0_128 b0_128 c0_128 d0_128 in
    let off = full_blocks * 64 in
    xor_tail_bytes ~plaintext ~ciphertext ~len off ka;
    xor_tail_bytes ~plaintext ~ciphertext ~len (off + 16) kb;
    xor_tail_bytes ~plaintext ~ciphertext ~len (off + 32) kc;
    xor_tail_bytes ~plaintext ~ciphertext ~len (off + 48) kd)
