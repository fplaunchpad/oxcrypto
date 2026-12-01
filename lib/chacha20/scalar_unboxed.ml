module I = Stdlib_upstream_compatible.Int32_u
module L = Stdlib_upstream_compatible.Int64_u

(* Helpers for unchecked little and big-endian 32-bit access and other bitwise operations *)

external get32u : bytes -> int -> int32 = "%caml_bytes_get32u"
external set32u : bytes -> int -> int32 -> unit = "%caml_bytes_set32u"
external byte_swap32 : int32 -> int32 = "%bswap_int32"

let[@inline] get32_le b i =
  let x = get32u b i in
  if Sys.big_endian then byte_swap32 x else x

let[@inline] set32_le b i x =
  set32u b i (if Sys.big_endian then byte_swap32 x else x)

let[@inline] xor_word ciphertext plaintext i (k : int32_u) =
  set32_le ciphertext i (Int32.logxor (get32_le plaintext i) (I.to_int32 k))

let[@inline] [@zero_alloc] rotl32 (x : int64_u) n : int64_u =
  L.logor (L.shift_left x n)
    (* mask the high 32 bits which contain carries and garbage *)
    (L.shift_right_logical (L.logand x #0xFFFFFFFFL) (32 - n))

let[@inline] [@zero_alloc] quarter_round a b c d =
  let open L in
  let a = add a b in
  let d = rotl32 (logxor d a) 16 in
  let c = add c d in
  let b = rotl32 (logxor b c) 12 in
  let a = add a b in
  let d = rotl32 (logxor d a) 8 in
  let c = add c d in
  let b = rotl32 (logxor b c) 7 in
  #(a, b, c, d)

let[@zero_alloc] quarter_round_arr arr ia ib ic id =
  let open Int32_u_array in
  let #(a, b, c, d) =
    quarter_round
      (L.of_int32_u arr.%(ia))
      (L.of_int32_u arr.%(ib))
      (L.of_int32_u arr.%(ic))
      (L.of_int32_u arr.%(id))
  in
  arr.%(ia) <- L.to_int32_u a;
  arr.%(ib) <- L.to_int32_u b;
  arr.%(ic) <- L.to_int32_u c;
  arr.%(id) <- L.to_int32_u d

let[@inline always] [@zero_alloc] inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10
    x11 x12 x13 x14 x15 =
  (* column rounds *)
  let #(x0, x4, x8, x12) = quarter_round x0 x4 x8 x12 in
  let #(x1, x5, x9, x13) = quarter_round x1 x5 x9 x13 in
  let #(x2, x6, x10, x14) = quarter_round x2 x6 x10 x14 in
  let #(x3, x7, x11, x15) = quarter_round x3 x7 x11 x15 in
  (* diagonal rounds *)
  let #(x0, x5, x10, x15) = quarter_round x0 x5 x10 x15 in
  let #(x1, x6, x11, x12) = quarter_round x1 x6 x11 x12 in
  let #(x2, x7, x8, x13) = quarter_round x2 x7 x8 x13 in
  let #(x3, x4, x9, x14) = quarter_round x3 x4 x9 x14 in
  #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15)

let[@inline always] [@zero_alloc] rounds (initial_state : int32_u array) =
  let open Int32_u_array in
  let x0 = L.of_int32_u (uget initial_state 0) in
  let x1 = L.of_int32_u (uget initial_state 1) in
  let x2 = L.of_int32_u (uget initial_state 2) in
  let x3 = L.of_int32_u (uget initial_state 3) in
  let x4 = L.of_int32_u (uget initial_state 4) in
  let x5 = L.of_int32_u (uget initial_state 5) in
  let x6 = L.of_int32_u (uget initial_state 6) in
  let x7 = L.of_int32_u (uget initial_state 7) in
  let x8 = L.of_int32_u (uget initial_state 8) in
  let x9 = L.of_int32_u (uget initial_state 9) in
  let x10 = L.of_int32_u (uget initial_state 10) in
  let x11 = L.of_int32_u (uget initial_state 11) in
  let x12 = L.of_int32_u (uget initial_state 12) in
  let x13 = L.of_int32_u (uget initial_state 13) in
  let x14 = L.of_int32_u (uget initial_state 14) in
  let x15 = L.of_int32_u (uget initial_state 15) in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    inner_block x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15
  in
  #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15)

let[@inline always] chacha20_block ~(initial_state : int32_u array)
    ~(consume : (int -> int32_u -> unit) @ local) : unit =
  let open Int32_u_array in
  let #(x0, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    rounds initial_state
  in
  consume 0 (L.to_int32_u (L.add x0 (L.of_int32_u (uget initial_state 0))));
  consume 1 (L.to_int32_u (L.add x1 (L.of_int32_u (uget initial_state 1))));
  consume 2 (L.to_int32_u (L.add x2 (L.of_int32_u (uget initial_state 2))));
  consume 3 (L.to_int32_u (L.add x3 (L.of_int32_u (uget initial_state 3))));
  consume 4 (L.to_int32_u (L.add x4 (L.of_int32_u (uget initial_state 4))));
  consume 5 (L.to_int32_u (L.add x5 (L.of_int32_u (uget initial_state 5))));
  consume 6 (L.to_int32_u (L.add x6 (L.of_int32_u (uget initial_state 6))));
  consume 7 (L.to_int32_u (L.add x7 (L.of_int32_u (uget initial_state 7))));
  consume 8 (L.to_int32_u (L.add x8 (L.of_int32_u (uget initial_state 8))));
  consume 9 (L.to_int32_u (L.add x9 (L.of_int32_u (uget initial_state 9))));
  consume 10 (L.to_int32_u (L.add x10 (L.of_int32_u (uget initial_state 10))));
  consume 11 (L.to_int32_u (L.add x11 (L.of_int32_u (uget initial_state 11))));
  consume 12 (L.to_int32_u (L.add x12 (L.of_int32_u (uget initial_state 12))));
  consume 13 (L.to_int32_u (L.add x13 (L.of_int32_u (uget initial_state 13))));
  consume 14 (L.to_int32_u (L.add x14 (L.of_int32_u (uget initial_state 14))));
  consume 15 (L.to_int32_u (L.add x15 (L.of_int32_u (uget initial_state 15))))

let[@zero_alloc] encrypt ~key ~counter ~nonce ~plaintext ~ciphertext =
  let open Int32_u_array in
  if Bytes.length key < 32 then
    invalid_arg "Scalar_unboxed.encrypt: key is shorter than 32 bytes";
  if Bytes.length nonce < 12 then
    invalid_arg "Scalar_unboxed.encrypt: nonce is shorter than 12 bytes";

  let initial_state =
    stack_
      [|
        #0x61707865l;
        #0x3320646el;
        #0x79622d32l;
        #0x6b206574l;
        I.of_int32 (get32_le key 0);
        I.of_int32 (get32_le key 4);
        I.of_int32 (get32_le key 8);
        I.of_int32 (get32_le key 12);
        I.of_int32 (get32_le key 16);
        I.of_int32 (get32_le key 20);
        I.of_int32 (get32_le key 24);
        I.of_int32 (get32_le key 28);
        (* block counter *)
        #0l;
        I.of_int32 (get32_le nonce 0);
        I.of_int32 (get32_le nonce 4);
        I.of_int32 (get32_le nonce 8);
      |]
  in

  let len = Bytes.length plaintext in
  if Bytes.length ciphertext < len then
    invalid_arg "Scalar_unboxed.encrypt: ciphertext is shorter than plaintext";

  (* positive integer division floors by default *)
  for j = 0 to (len / 64) - 1 do
    let cur_counter_unboxed = I.add (I.of_int32 counter) (I.of_int j) in
    uset initial_state 12 cur_counter_unboxed;
    chacha20_block ~initial_state ~consume:(fun [@inline] i k ->
        xor_word ciphertext plaintext ((j * 64) + (i * 4)) k)
  done;

  (* encrypting the remaining portion of the plaintext (modulo 64)*)
  if len mod 64 <> 0 then (
    let j = len / 64 in

    let cur_counter_unboxed = I.add (I.of_int32 counter) (I.of_int j) in
    uset initial_state 12 cur_counter_unboxed;
    let final_state =
      stack_
        [|
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
          #0l;
        |]
    in

    chacha20_block ~initial_state ~consume:(fun i k -> uset final_state i k);

    let remaining_bytes = len mod 64 in
    let remaining_quads = remaining_bytes / 4 in
    let leftover_bytes = len mod 4 in

    for i = 0 to remaining_quads - 1 do
      let buf_idx = (j * 64) + (i * 4) in
      set32_le ciphertext buf_idx
        (Int32.logxor
           (get32_le plaintext buf_idx)
           (I.to_int32 (uget final_state i)))
    done;

    let final_key_32 = I.to_int (uget final_state remaining_quads) in

    for i = 0 to leftover_bytes - 1 do
      let masked_key = (final_key_32 lsr (i * 8)) land 0x000000FF in
      let buf_idx = (j * 64) + (remaining_quads * 4) + i in
      Bytes.unsafe_set ciphertext buf_idx
        (Char.unsafe_chr
           (Char.code (Bytes.unsafe_get plaintext buf_idx) lxor masked_key))
    done)
  else ()
