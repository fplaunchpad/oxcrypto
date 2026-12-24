module I32 = Stdlib_upstream_compatible.Int32_u
module I64 = Stdlib_upstream_compatible.Int64_u
module I32x4 = Ocaml_simd_sse.Int32x4
module I8x16 = Ocaml_simd_sse.Int8x16
module I64x2 = Ocaml_simd_sse.Int64x2
module I32x8 = Ocaml_simd_avx.Int32x8
module I64x4 = Ocaml_simd_avx.Int64x4
module I8x32 = Ocaml_simd_avx.Int8x32

external get16u : bytes -> int -> int = "%caml_bytes_get16u"
external set16u : bytes -> int -> int -> unit = "%caml_bytes_set16u"
external get32u : bytes -> int -> int32 = "%caml_bytes_get32u"
external set32u : bytes -> int -> int32 -> unit = "%caml_bytes_set32u"
external get64u : bytes -> int -> I64.t = "%caml_bytes_get64u#"
external set64u : bytes -> int -> I64.t -> unit = "%caml_bytes_set64u#"

(* ##################################################
Operations for SSE 128-bit vectors *)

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
let[@inline always] [@zero_alloc] single_block_rounds (a0 : I32x4.t)
    (b0 : I32x4.t) (c0 : I32x4.t) (d0 : I32x4.t) :
    #(I32x4.t * I32x4.t * I32x4.t * I32x4.t) =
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

(* ##################################################
Operations for AVX2 256-bit vectors holding two blocks. *)
let[@inline always] shuffle_bytes_256 (x : I32x8.t) (pattern : I8x32.t) :
    I32x8.t =
  I32x8.of_int8x32_bits (I8x32.shuffle_lanes ~pattern (I8x32.of_int32x8_bits x))

let[@inline always] rotl16_256 x =
  shuffle_bytes_256 x
    (I8x32.of_int32x8_bits
       (I32x8.const #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El
          #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El))

let[@inline always] rotl8_256 x =
  shuffle_bytes_256 x
    (I8x32.of_int32x8_bits
       (I32x8.const #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl
          #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl))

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

(* ##################################################
Operations on AVX2 vectors with a transposed state layout to avoid lane rotations for diagonal rounds.

Assume the ChaCha20 state is as follows:
a0 a1 a2 a3 (constants)
b0 b1 b2 b3 (key[0..3])
c0 c1 c2 c3 (key[4..7])
d0 d1 d2 d3 (counter - 4B, nonce - 12B)

For 8 blocks B0 to B7, the transposed state in 16 AVX2 vectors is as follows:
a0 = B0.a0, B1.a0...B7.a0
a1 = B0.a1, B1.a1...B7.a1
...
d3 = B0.d3, B1.d3...B7.d3

Each vector holds the word at the same index for 8 blocks, allowing for diagonal rounds without lane rotation - a0, b1, c2, d3. *)

(* Interleaving quarter rounds for two independent columns/diagonals. *)
let[@inline always] [@zero_alloc] quarter_round_pair ~rot16_mask ~rot8_mask a0
    b0 c0 d0 a1 b1 c1 d1 =
  let a0 = I32x8.add a0 b0 in
  let d0 = shuffle_bytes_256 (I32x8.( lxor ) d0 a0) rot16_mask in
  let a1 = I32x8.add a1 b1 in
  let d1 = shuffle_bytes_256 (I32x8.( lxor ) d1 a1) rot16_mask in
  let c0 = I32x8.add c0 d0 in
  let b0 = rotl12_256 (I32x8.( lxor ) b0 c0) in
  let c1 = I32x8.add c1 d1 in
  let b1 = rotl12_256 (I32x8.( lxor ) b1 c1) in
  let a0 = I32x8.add a0 b0 in
  let d0 = shuffle_bytes_256 (I32x8.( lxor ) d0 a0) rot8_mask in
  let a1 = I32x8.add a1 b1 in
  let d1 = shuffle_bytes_256 (I32x8.( lxor ) d1 a1) rot8_mask in
  let c0 = I32x8.add c0 d0 in
  let b0 = rotl7_256 (I32x8.( lxor ) b0 c0) in
  let c1 = I32x8.add c1 d1 in
  let b1 = rotl7_256 (I32x8.( lxor ) b1 c1) in
  #(a0, b0, c0, d0, a1, b1, c1, d1)

(* AVX2 has 16 vector registers and the ChaCha20 state has 16 words, resulting in spills due to temporaries. Some of the state words will be moved to the stack. 
To reduce additional loads and stores, we use the ordering used in the OpenSSL implementation - https://github.com/openssl/openssl/blob/7c7d4fdd966d4b73fb65ca769f433797120854b3/crypto/chacha/asm/chacha-x86_64.pl#L1849-L1869. As the same [c] state words are used across two quarter rounds (final column and second diagonal round), the operations are interleaved similarly. *)
let[@inline always] [@zero_alloc] double_col_diag_rounds_8_blocks ~rot16_mask
    ~rot8_mask a0 a1 a2 a3 b0 b1 b2 b3 c0 c1 c2 c3 d0 d1 d2 d3 =
  (* column round *)
  let #(a0, b0, c0, d0, a1, b1, c1, d1) =
    quarter_round_pair ~rot16_mask ~rot8_mask a0 b0 c0 d0 a1 b1 c1 d1
  in
  let #(a2, b2, c2, d2, a3, b3, c3, d3) =
    quarter_round_pair ~rot16_mask ~rot8_mask a2 b2 c2 d2 a3 b3 c3 d3
  in
  (* diagonal round starting with the pair that uses [c2] and [c3] again *)
  let #(a0, b1, c2, d3, a1, b2, c3, d0) =
    quarter_round_pair ~rot16_mask ~rot8_mask a0 b1 c2 d3 a1 b2 c3 d0
  in
  let #(a2, b3, c0, d1, a3, b0, c1, d2) =
    quarter_round_pair ~rot16_mask ~rot8_mask a2 b3 c0 d1 a3 b0 c1 d2
  in
  #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3)

(* Unrolling the ten iterations of the double round loop to avoid register moves and reinitialisation at the start of the loop body. *)
let[@inline always] [@zero_alloc] eight_block_rounds ~rot16_mask ~rot8_mask a0
    a1 a2 a3 b0 b1 b2 b3 c0 c1 c2 c3 d0 d1 d2 d3 =
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
    double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2
      b3 c0 c1 c2 c3 d0 d1 d2 d3
  in
  double_col_diag_rounds_8_blocks ~rot16_mask ~rot8_mask a0 a1 a2 a3 b0 b1 b2 b3
    c0 c1 c2 c3 d0 d1 d2 d3

(* Helpers to convert and xor the transposed keystream *)

let[@inline always] interleave_lower_64 a b =
  I32x8.of_int64x4_bits
    (I64x4.interleave_lower_lanes ~even:(I64x4.of_int32x8_bits a)
       ~odd:(I64x4.of_int32x8_bits b))

let[@inline always] interleave_upper_64 a b =
  I32x8.of_int64x4_bits
    (I64x4.interleave_upper_lanes ~even:(I64x4.of_int32x8_bits a)
       ~odd:(I64x4.of_int32x8_bits b))

(* Transpose from w0x8 = [B0, B1, B2, B3, B4, B5, B6, B7]; w1x8; w2x8; w3x8, where w0x8 is a vector holding the same corresponding state word from 8 blocks (B0 to B7), to a vector with four state words (w0, w1, w2, w3) from the same block [i] and four state words from the block [i+4].

w0.B0 indicates the word corresponding to the first element (a0) of the first block of ChaCha20 state out of the 16 words in eight block transposed layout *)
let[@inline always] [@zero_alloc] transpose_4_words w0x8 w1x8 w2x8 w3x8 =
  (* w0.B0, w1.B0, w0.B1, w1.B1, w0.B4, w1.B4, w0.B5, w1.B5 *)
  let lo01 = I32x8.interleave_lower_lanes ~even:w0x8 ~odd:w1x8 in
  (* w2.B0, w3.B0, w2.B1, w3.B1, w2.B4, w3.B4, w2.B5, w3.B5 *)
  let lo23 = I32x8.interleave_lower_lanes ~even:w2x8 ~odd:w3x8 in
  (* w0.B2, w1.B2, w0.B3, w1.B3, w0.B6, w1.B6, w0.B7, w1.B7 *)
  let hi01 = I32x8.interleave_upper_lanes ~even:w0x8 ~odd:w1x8 in
  (* w2.B2, w3.B2, w2.B3, w3.B3, w2.B6, w3.B6, w2.B7, w3.B7 *)
  let hi23 = I32x8.interleave_upper_lanes ~even:w2x8 ~odd:w3x8 in

  #( (* w0.B0, w1.B0; w2.B0, w3.B0; w0.B4, w1.B4; w2.B4, w3.B4 *)
     interleave_lower_64 lo01 lo23,
     (* w0.B1, w1.B1; w2.B1, w3.B1; w0.B5, w1.B5; w2.B5, w3.B5 *)
     interleave_upper_64 lo01 lo23,
     (* w0.B2, w1.B2; w2.B2, w3.B2; w0.B6, w1.B6; w2.B6, w3.B6 *)
     interleave_lower_64 hi01 hi23,
     (* w0.B3, w1.B3; w2.B3, w3.B3; w0.B7, w1.B7; w2.B7, w3.B7 *)
     interleave_upper_64 hi01 hi23 )

let[@inline always] [@zero_alloc] xor_32_bytes ~(plaintext : bytes)
    ~(ciphertext : bytes) (off : int) (k : I32x8.t) =
  I32x8.Bytes.unsafe_set ciphertext ~byte:off
    (I32x8.( lxor ) (I32x8.Bytes.unsafe_get plaintext ~byte:off) k)

let[@inline always] [@zero_alloc] xor_32_bytes_or_return_keystream ~plaintext
    ~ciphertext ~len off k remaining_k =
  if off + 32 <= len then (
    xor_32_bytes ~plaintext ~ciphertext off k;
    remaining_k)
  else if off < len then k
  else remaining_k

let[@inline always] low_halves x y =
  I32x8.insert_lane ~idx:#1L x (I32x8.extract_lane0 y)

let[@inline always] high_halves x y =
  (* setting the first four words from the high words of [x] (which are extracted and set to the low words of an I32x8.t) and the next four words from the high words of [y] *)
  I32x8.blend [%blend 0, 0, 0, 0, 1, 1, 1, 1]
    (I32x8.unsafe_of_int32x4 (I32x8.extract_lane ~idx:#1L x))
    y

let[@inline always] [@zero_alloc] xor_two_blocks ~plaintext ~ciphertext ~len off
    ka kb kc kd remaining_k =
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len off
      (low_halves ka kb) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 32)
      (low_halves kc kd) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 64)
      (high_halves ka kb) remaining_k
  in
  xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 96)
    (high_halves kc kd) remaining_k

let[@inline always] [@zero_alloc] xor_half_of_eight_blocks ~plaintext
    ~ciphertext off w0x8 w1x8 w2x8 w3x8 w4x8 w5x8 w6x8 w7x8 =
  (* x holds the first four state words (a0,a1,a2,a3)/(c0,c1,c2,c3), y holds the next four state words (b0,b1,b2,b3)/(d0,d1,d2,d3) respectively *)
  let #(x_B04, x_B15, x_B26, x_B37) = transpose_4_words w0x8 w1x8 w2x8 w3x8 in
  let #(y_B04, y_B15, y_B26, y_B37) = transpose_4_words w4x8 w5x8 w6x8 w7x8 in

  (* x_B04 = w0.B0, w1.B0, w2.B0, w3.B0, w0.B4, w1.B4, w2.B4, w3.B4
     y_B04 = w4.B0, w5.B0, w6.B0, w7.B0, w4.B4, w5.B4, w6.B4, w7.B4
     low_halves = w0.B0, w1.B0, w2.B0, w3.B0, w4.B0, w5.B0, w6.B0, w7.B0
     high_halves = w0.B4, w1.B4, w2.B4, w3.B4, w4.B4, w5.B4, w6.B4, w7.B4 *)
  xor_32_bytes ~plaintext ~ciphertext off (low_halves x_B04 y_B04);
  (* + 64 as we set the same half of the next block *)
  xor_32_bytes ~plaintext ~ciphertext (off + 64) (low_halves x_B15 y_B15);
  xor_32_bytes ~plaintext ~ciphertext (off + 128) (low_halves x_B26 y_B26);
  xor_32_bytes ~plaintext ~ciphertext (off + 192) (low_halves x_B37 y_B37);
  xor_32_bytes ~plaintext ~ciphertext (off + 256) (high_halves x_B04 y_B04);
  xor_32_bytes ~plaintext ~ciphertext (off + 320) (high_halves x_B15 y_B15);
  xor_32_bytes ~plaintext ~ciphertext (off + 384) (high_halves x_B26 y_B26);
  xor_32_bytes ~plaintext ~ciphertext (off + 448) (high_halves x_B37 y_B37)

(* Handle the group of remaining blocks greater than groups of 6 but less than a group of 8 blocks *)
let[@inline always] [@zero_alloc] xor_half_of_remaining_blocks ~plaintext
    ~ciphertext ~len off w0x8 w1x8 w2x8 w3x8 w4x8 w5x8 w6x8 w7x8 remaining_k =
  let #(x_B04, x_B15, x_B26, x_B37) = transpose_4_words w0x8 w1x8 w2x8 w3x8 in
  let #(y_B04, y_B15, y_B26, y_B37) = transpose_4_words w4x8 w5x8 w6x8 w7x8 in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len off
      (low_halves x_B04 y_B04) remaining_k
  in
  let remaining_k =
    (* + 64 as we set the same half of the next block *)
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 64)
      (low_halves x_B15 y_B15) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 128)
      (low_halves x_B26 y_B26) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 192)
      (low_halves x_B37 y_B37) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 256)
      (high_halves x_B04 y_B04) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 320)
      (high_halves x_B15 y_B15) remaining_k
  in
  let remaining_k =
    xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 384)
      (high_halves x_B26 y_B26) remaining_k
  in
  xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 448)
    (high_halves x_B37 y_B37) remaining_k

let[@inline] [@zero_alloc] xor_tail_bytes ~(plaintext : bytes)
    ~(ciphertext : bytes) ~(len : int) (off : int) (k : I32x4.t) =
  if off + 16 <= len then
    I32x4.Bytes.unsafe_set ciphertext ~byte:off
      (I32x4.( lxor ) (I32x4.Bytes.unsafe_get plaintext ~byte:off) k)
  else if off < len then (
    (* Scalar tail for the remaining bytes which are not a multiple of the 128-bit SIMD-block size. The remaining bytes are processed as groups of 8, 4, 2 and a single byte. *)
    let mutable scalar_off = off in
    let mutable remaining_keystream =
      I64x2.extract0 (I64x2.of_int32x4_bits k)
    in

    if scalar_off + 8 <= len then (
      set64u ciphertext scalar_off
        (I64.logxor (get64u plaintext scalar_off) remaining_keystream);
      (* extracting the remaining 8 bytes of the keystream from the high words of k *)
      remaining_keystream <-
        I64x2.extract0
          (I64x2.of_int32x4_bits (I32x4.shuffle [%shuffle 2, 3, 2, 3] k k));
      scalar_off <- scalar_off + 8);

    if scalar_off + 4 <= len then (
      set32u ciphertext scalar_off
        (Int32.logxor
           (get32u plaintext scalar_off)
           (I64.to_int32 remaining_keystream));
      remaining_keystream <- I64.shift_right_logical remaining_keystream 32;
      scalar_off <- scalar_off + 4);

    if scalar_off + 2 <= len then (
      set16u ciphertext scalar_off
        (get16u plaintext scalar_off
        lxor (I64.to_int remaining_keystream land 0xFFFF));
      remaining_keystream <- I64.shift_right_logical remaining_keystream 16;
      scalar_off <- scalar_off + 2);

    if scalar_off < len then
      Bytes.unsafe_set ciphertext scalar_off
        (Char.unsafe_chr
           (Char.code (Bytes.unsafe_get plaintext scalar_off)
           lxor I64.to_int remaining_keystream
           land 0xFF)))

(* Makes a constant opaque to the compiler, preventing the value from being loaded to a register by default and allowing for potential reads from the stack. *)

external make_opaque : I8x32.t -> I8x32.t = "%opaque"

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

  if ((len + 63) / 64) + (Int32.to_int counter land 0xFFFF_FFFF) > 1 lsl 32 then
    invalid_arg
      "Chacha20_simd.encrypt: message is too long for the 32-bit block counter";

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

  (* Processing the message in groups of 8, followed by the smallest of the 8,6,4,2,1 block functions such that the remainder of the message is covered by a single function.
  
  For example, a message of 733 bytes = 64 * 8 + 64 * 3 + 29.
  The message is processed as a single group of 8 blocks, followed by a group of 4 blocks with the extra keystream bytes discarded instead of processing it as a group of 8, group of 2, a single block and the remaining tail bytes. *)
  let mutable off = 0 in

  (* keystream for the last [len mod 32] bytes *)
  let mutable remaining_k = I32x8.zero in

  (if len > 6 * 64 then
     (* processing the message as groups of 8 blocks *)
     let rot16_mask =
       make_opaque
         (I8x32.of_int32x8_bits
            (I32x8.const #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El
               #0x01000302l #0x05040706l #0x09080B0Al #0x0D0C0F0El))
     in
     let rot8_mask =
       make_opaque
         (I8x32.of_int32x8_bits
            (I32x8.const #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl
               #0x02010003l #0x06050407l #0x0A09080Bl #0x0E0D0C0Fl))
     in

     (* the 16 words of the initial state repeated for the eight blocks *)
     let ia0 = I32x8.set1 #0x61707865l in
     let ia1 = I32x8.set1 #0x3320646el in
     let ia2 = I32x8.set1 #0x79622d32l in
     let ia3 = I32x8.set1 #0x6b206574l in
     let ib0 = I32x8.set1 (I32.of_int32 (get32u key 0)) in
     let ib1 = I32x8.set1 (I32.of_int32 (get32u key 4)) in
     let ib2 = I32x8.set1 (I32.of_int32 (get32u key 8)) in
     let ib3 = I32x8.set1 (I32.of_int32 (get32u key 12)) in
     let ic0 = I32x8.set1 (I32.of_int32 (get32u key 16)) in
     let ic1 = I32x8.set1 (I32.of_int32 (get32u key 20)) in
     let ic2 = I32x8.set1 (I32.of_int32 (get32u key 24)) in
     let ic3 = I32x8.set1 (I32.of_int32 (get32u key 28)) in
     let mutable id0 =
       I32x8.add
         (I32x8.set1 (I32.of_int32 counter))
         (I32x8.const #0l #1l #2l #3l #4l #5l #6l #7l)
     in
     let id1 = I32x8.set1 (I32.of_int32 (get32u nonce 0)) in
     let id2 = I32x8.set1 (I32.of_int32 (get32u nonce 4)) in
     let id3 = I32x8.set1 (I32.of_int32 (get32u nonce 8)) in

     while len - off > 6 * 64 do
       let #(a0, a1, a2, a3, b0, b1, b2, b3, c0, c1, c2, c3, d0, d1, d2, d3) =
         eight_block_rounds ~rot16_mask ~rot8_mask ia0 ia1 ia2 ia3 ib0 ib1 ib2
           ib3 ic0 ic1 ic2 ic3 id0 id1 id2 id3
       in
       let a0 = I32x8.add a0 ia0 in
       let a1 = I32x8.add a1 ia1 in
       let a2 = I32x8.add a2 ia2 in
       let a3 = I32x8.add a3 ia3 in
       let b0 = I32x8.add b0 ib0 in
       let b1 = I32x8.add b1 ib1 in
       let b2 = I32x8.add b2 ib2 in
       let b3 = I32x8.add b3 ib3 in
       let c0 = I32x8.add c0 ic0 in
       let c1 = I32x8.add c1 ic1 in
       let c2 = I32x8.add c2 ic2 in
       let c3 = I32x8.add c3 ic3 in
       let d0 = I32x8.add d0 id0 in
       let d1 = I32x8.add d1 id1 in
       let d2 = I32x8.add d2 id2 in
       let d3 = I32x8.add d3 id3 in

       if off + (8 * 64) <= len then (
         xor_half_of_eight_blocks ~plaintext ~ciphertext off a0 a1 a2 a3 b0 b1
           b2 b3;
         xor_half_of_eight_blocks ~plaintext ~ciphertext (off + 32) c0 c1 c2 c3
           d0 d1 d2 d3)
       else (
         remaining_k <-
           xor_half_of_remaining_blocks ~plaintext ~ciphertext ~len off a0 a1 a2
             a3 b0 b1 b2 b3 remaining_k;
         remaining_k <-
           xor_half_of_remaining_blocks ~plaintext ~ciphertext ~len (off + 32)
             c0 c1 c2 c3 d0 d1 d2 d3 remaining_k);

       id0 <- I32x8.add id0 (I32x8.const1 #8l);
       off <- off + (8 * 64)
     done);

  let remaining = len - off in
  if remaining > 0 then (
    let d0_128 =
      I32x4.add d_initctr_128 (I32x4.set (I32.of_int (off / 64)) #0l #0l #0l)
    in
    (* rows of the initial state of 2 blocks in 256-bit vectors *)
    let a0_256 = I32x8.set_lanes a0_128 a0_128 in
    let b0_256 = I32x8.set_lanes b0_128 b0_128 in
    let c0_256 = I32x8.set_lanes c0_128 c0_128 in
    let d0_256 =
      I32x8.set_lanes d0_128 (I32x4.add d0_128 (I32x4.const #1l #0l #0l #0l))
    in
    (* the counters of the next pair of blocks are those of this pair, + 2 *)
    let const_blkctr_pair_incr_2 =
      I32x8.const #2l #0l #0l #0l #2l #0l #0l #0l
    in
    let d1_256 = I32x8.add d0_256 const_blkctr_pair_incr_2 in
    let d2_256 = I32x8.add d1_256 const_blkctr_pair_incr_2 in

    if remaining > 4 * 64 then (
      (* processing the remaining message as a group of 6 blocks *)
      let #(ka0, kb0, kc0, kd0, ka1, kb1, kc1, kd1, ka2, kb2, kc2, kd2) =
        six_block_rounds a0_256 b0_256 c0_256 d0_256 d1_256 d2_256
      in
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len off ka0 kb0 kc0 kd0
          remaining_k;
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len (off + 128) ka1 kb1 kc1 kd1
          remaining_k;
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len (off + 256) ka2 kb2 kc2 kd2
          remaining_k)
    else if remaining > 2 * 64 then (
      (* processing the remaining message as a group of 4 blocks *)
      let #(ka0, kb0, kc0, kd0, ka1, kb1, kc1, kd1) =
        four_block_rounds a0_256 b0_256 c0_256 d0_256 d1_256
      in
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len off ka0 kb0 kc0 kd0
          remaining_k;
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len (off + 128) ka1 kb1 kc1 kd1
          remaining_k)
    else if remaining > 64 then
      (* processing the remaining message as a group of 2 blocks *)
      let #(ka, kb, kc, kd) = two_block_rounds a0_256 b0_256 c0_256 d0_256 in
      remaining_k <-
        xor_two_blocks ~plaintext ~ciphertext ~len off ka kb kc kd remaining_k
    else
      (* processing the remaining message as a single block *)
      let #(ka, kb, kc, kd) = single_block_rounds a0_128 b0_128 c0_128 d0_128 in
      remaining_k <-
        xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len off
          (I32x8.set_lanes ka kb) remaining_k;
      remaining_k <-
        xor_32_bytes_or_return_keystream ~plaintext ~ciphertext ~len (off + 32)
          (I32x8.set_lanes kc kd) remaining_k);

  (* processing the remaining [len mod 32] bytes *)
  let tail_start = len - (len land 31) in
  if tail_start < len then (
    xor_tail_bytes ~plaintext ~ciphertext ~len tail_start
      (I32x8.extract_lane0 remaining_k);
    xor_tail_bytes ~plaintext ~ciphertext ~len (tail_start + 16)
      (I32x8.extract_lane ~idx:#1L remaining_k))
