module I = Stdlib_upstream_compatible.Int32_u

let[@zero_alloc] copy_unboxed_array_16l ~(src : int32_u array)
    ~(dst : int32_u array) =
  let open Int32_u_array in
  for i = 0 to 15 do
    uset dst i (uget src i)
  done

let[@zero_alloc] rotl32 (x : int32_u) n : int32_u =
  let x = I.logor (I.shift_left x n) (I.shift_right_logical x (32 - n)) in
  x

let[@zero_alloc] mat_add ~(initial_state : int32_u array)
    ~(updated_state : int32_u array) : unit =
  let open Int32_u_array in
  for i = 0 to 15 do
    uset updated_state i (I.add (uget initial_state i) (uget updated_state i))
  done

let[@inline] [@zero_alloc] quarter_round a b c d =
  let open I in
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
  let #(a, b, c, d) = quarter_round arr.%(ia) arr.%(ib) arr.%(ic) arr.%(id) in
  arr.%(ia) <- a;
  arr.%(ib) <- b;
  arr.%(ic) <- c;
  arr.%(id) <- d

let[@zero_alloc] inner_block (s : int32_u array) : unit =
  let open Int32_u_array in
  let mutable x0 = uget s 0 in
  let mutable x1 = uget s 1 in
  let mutable x2 = uget s 2 in
  let mutable x3 = uget s 3 in
  let mutable x4 = uget s 4 in
  let mutable x5 = uget s 5 in
  let mutable x6 = uget s 6 in
  let mutable x7 = uget s 7 in
  let mutable x8 = uget s 8 in
  let mutable x9 = uget s 9 in
  let mutable x10 = uget s 10 in
  let mutable x11 = uget s 11 in
  let mutable x12 = uget s 12 in
  let mutable x13 = uget s 13 in
  let mutable x14 = uget s 14 in
  let mutable x15 = uget s 15 in
  for _ = 1 to 10 do
    let #(a, b, c, d) = quarter_round x0 x4 x8 x12 in
    x0 <- a;
    x4 <- b;
    x8 <- c;
    x12 <- d;
    let #(a, b, c, d) = quarter_round x1 x5 x9 x13 in
    x1 <- a;
    x5 <- b;
    x9 <- c;
    x13 <- d;
    let #(a, b, c, d) = quarter_round x2 x6 x10 x14 in
    x2 <- a;
    x6 <- b;
    x10 <- c;
    x14 <- d;
    let #(a, b, c, d) = quarter_round x3 x7 x11 x15 in
    x3 <- a;
    x7 <- b;
    x11 <- c;
    x15 <- d;
    let #(a, b, c, d) = quarter_round x0 x5 x10 x15 in
    x0 <- a;
    x5 <- b;
    x10 <- c;
    x15 <- d;
    let #(a, b, c, d) = quarter_round x1 x6 x11 x12 in
    x1 <- a;
    x6 <- b;
    x11 <- c;
    x12 <- d;
    let #(a, b, c, d) = quarter_round x2 x7 x8 x13 in
    x2 <- a;
    x7 <- b;
    x8 <- c;
    x13 <- d;
    let #(a, b, c, d) = quarter_round x3 x4 x9 x14 in
    x3 <- a;
    x4 <- b;
    x9 <- c;
    x14 <- d
  done;
  uset s 0 x0;
  uset s 1 x1;
  uset s 2 x2;
  uset s 3 x3;
  uset s 4 x4;
  uset s 5 x5;
  uset s 6 x6;
  uset s 7 x7;
  uset s 8 x8;
  uset s 9 x9;
  uset s 10 x10;
  uset s 11 x11;
  uset s 12 x12;
  uset s 13 x13;
  uset s 14 x14;
  uset s 15 x15

let[@zero_alloc] prepare_keystream ~counter ~final_state ~initial_state =
  let open Int32_u_array in
  copy_unboxed_array_16l ~src:initial_state ~dst:final_state;
  uset final_state 12 counter;
  uset initial_state 12 counter;

  inner_block final_state;

  mat_add ~initial_state ~updated_state:final_state

let[@zero_alloc] encrypt ~key ~counter ~nonce ~plaintext ~ciphertext =
  let open Int32_u_array in
  let initial_state =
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

  initial_state.%(0) <- #0x61707865l;
  initial_state.%(1) <- #0x3320646el;
  initial_state.%(2) <- #0x79622d32l;
  initial_state.%(3) <- #0x6b206574l;

  (* Bytes.get_int32_le is implemented with the %caml_bytes_get32 primitive and I.of_int32 is %unbox_int32. The compiler normally removes a box immediately followed by an unbox, so there's no allocation. Verified from the emitted assembly on arm64 *)
  for i = 0 to 7 do
    initial_state.%(i + 4) <- I.of_int32 (Bytes.get_int32_le key (i * 4))
  done;

  for i = 0 to 2 do
    initial_state.%(i + 13) <- I.of_int32 (Bytes.get_int32_le nonce (i * 4))
  done;

  let len = Bytes.length plaintext in

  (* positive integer division floors by default *)
  for j = 0 to (len / 64) - 1 do
    let cur_counter_unboxed = I.add (I.of_int32 counter) (I.of_int j) in
    prepare_keystream ~counter:cur_counter_unboxed ~final_state ~initial_state;

    for i = 0 to 15 do
      let buf_idx = (j * 64) + (i * 4) in
      Bytes.set_int32_le ciphertext buf_idx
        (Int32.logxor
           (Bytes.get_int32_le plaintext buf_idx)
           (I.to_int32 final_state.%(i)))
    done
  done;

  if len mod 64 <> 0 then (
    let j = len / 64 in

    let cur_counter_unboxed = I.add (I.of_int32 counter) (I.of_int j) in
    prepare_keystream ~counter:cur_counter_unboxed ~final_state ~initial_state;

    let remaining_bytes = len mod 64 in
    let remaining_quads = remaining_bytes / 4 in
    let leftover_bytes = len mod 4 in

    for i = 0 to remaining_quads - 1 do
      let buf_idx = (j * 64) + (i * 4) in
      Bytes.set_int32_le ciphertext buf_idx
        (Int32.logxor
           (Bytes.get_int32_le plaintext buf_idx)
           (I.to_int32 final_state.%(i)))
    done;

    let final_key_32 = I.to_int final_state.%(remaining_quads) in

    for i = 0 to leftover_bytes - 1 do
      let masked_key = (final_key_32 lsr (i * 8)) land 0x000000FF in
      let buf_idx = (j * 64) + (remaining_quads * 4) + i in
      Bytes.set_int8 ciphertext buf_idx
        (Bytes.get_int8 plaintext buf_idx lxor masked_key)
    done)
  else ()
