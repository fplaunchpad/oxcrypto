(* ChaCha20 benchmark with core_bench (invoked by bench.sh).

   Usage: main.exe [core_bench options]   (run main.exe -help)
   Set BENCH_TIER=<name> to run one tier. *)

(* 1350 is close to the size of a network packet, not a multiple of the 64-byte block *)
let sizes = [ 64; 256; 1024; 1350; 8192; 65536; 1048576 ]
let counter = 1l

(* [prepare] does the work that a user does one time for each key and nonce:
   convert the key, build the key object. The function that it returns is the
   one that core_bench times. *)
type tier = {
  name : string;
  prepare :
    key:bytes ->
    nonce:bytes ->
    counter:int32 ->
    plaintext:bytes ->
    ciphertext:bytes ->
    unit;
      (* For libraries whose API returns a new buffer *)
  result :
    (key:bytes -> nonce:bytes -> counter:int32 -> plaintext:bytes -> bytes)
    option;
}

(* libsodium chooses its ChaCha20 implementation (reference, SSSE3, AVX2) in
   sodium_init, which must be called before any other libsodium function. *)
external sodium_init : unit -> int = "bench_sodium_init" [@@noalloc]

(* Direct call to libsodium (bench/libsodium_stubs.c) with no allocations or copies *)
external sodium_xor_ic :
  bytes ->
  bytes ->
  (int[@untagged]) ->
  bytes ->
  (int32[@unboxed]) ->
  bytes ->
  (int[@untagged])
  = "bench_sodium_chacha20_ietf_xor_ic_byte" "bench_sodium_chacha20_ietf_xor_ic"
[@@noalloc]

let libsodium ~key ~counter ~nonce ~plaintext ~ciphertext =
  let r =
    sodium_xor_ic ciphertext plaintext (Bytes.length plaintext) nonce counter
      key
  in
  if r <> 0 then failwith "libsodium returned a non-zero result"

(* Return a closure of three arguments, avoiding a chain of partial applications. *)
let direct_api encrypt ~key ~nonce =
  (* For the purposes of optimization, opaque_identity behaves like an unknown (and thus possibly side-effecting) function. *)
  let encrypt = Sys.opaque_identity encrypt in
  fun ~counter ~plaintext ~ciphertext ->
    encrypt ~key ~counter ~nonce ~plaintext ~ciphertext

(* Wrapper for libraries whose API returns a new buffer. *)
let allocating_api name setup =
  {
    name;
    prepare =
      (fun ~key ~nonce ->
        let crypt = Sys.opaque_identity (setup ~key ~nonce) in
        fun ~counter ~plaintext ~ciphertext:_ ->
          ignore (Sys.opaque_identity (crypt ~counter ~plaintext)));
    result =
      Some
        (fun ~key ~nonce ~counter ~plaintext ->
          setup ~key ~nonce ~counter ~plaintext);
  }

(* libsodium call that goes through ctypes bindings and allocates a result *)
let libsodium_ctypes ~key ~nonce ~counter ~plaintext =
  Crypto_oracles.Chacha20_stub.ietf_chacha20_encrypt ~key ~counter ~nonce
    ~plaintext

(* mirage_crypto and cryptokit use string APIs.
   Their key and nonce strings are made one time.
   Each call still allocates the result string, and
   [cryptokit] builds a new stateful transform object in each call, which is part of the API. *)
let mirage_crypto ~key ~nonce =
  let key = Mirage_crypto.Chacha20.of_secret (Bytes.to_string key) in
  let nonce = Bytes.to_string nonce in
  fun ~counter ~plaintext ->
    Bytes.unsafe_of_string
      (Mirage_crypto.Chacha20.crypt ~key ~nonce ~ctr:(Int64.of_int32 counter)
         (Bytes.unsafe_to_string plaintext))

let cryptokit ~key ~nonce =
  let key = Bytes.to_string key in
  let iv = Bytes.to_string nonce in
  fun ~counter ~plaintext ->
    let t =
      Cryptokit.Cipher.chacha20 ~iv ~ctr:(Int64.of_int32 counter) key
        Cryptokit.Cipher.Encrypt
    in
    Bytes.unsafe_of_string
      (Cryptokit.transform_string t (Bytes.unsafe_to_string plaintext))

(* Speed ceiling: copy the same number of bytes, without cipher operations. *)
let blit ~key:_ ~counter:_ ~nonce:_ ~plaintext ~ciphertext =
  Bytes.blit plaintext 0 ciphertext 0 (Bytes.length plaintext)

(* Floor: the cost of the benchmark itself. *)
let nop ~key:_ ~counter:_ ~nonce:_ ~plaintext:_ ~ciphertext:_ = ()

let tiers =
  [
    {
      name = "vanilla";
      prepare = direct_api Chacha20.Vanilla.encrypt;
      result = None;
    };
    {
      name = "scalar_unboxed";
      prepare = direct_api Chacha20.Scalar_unboxed.encrypt;
      result = None;
    };
    { name = "simd"; prepare = direct_api Chacha20_simd.encrypt; result = None };
    { name = "libsodium"; prepare = direct_api libsodium; result = None };
    allocating_api "libsodium_ctypes" libsodium_ctypes;
    allocating_api "mirage_crypto" mirage_crypto;
    allocating_api "cryptokit" cryptokit;
    { name = "blit"; prepare = direct_api blit; result = None };
    { name = "nop"; prepare = direct_api nop; result = None };
  ]

(* Verify the output *)
let check tier ~key ~nonce ~plaintext ~ciphertext encrypt =
  if tier.name <> "blit" && tier.name <> "nop" then
    let actual_ciphertext =
      match tier.result with
      | None ->
          encrypt ();
          ciphertext
      | Some result -> result ~key ~nonce ~counter ~plaintext
    in
    let expected =
      Crypto_oracles.Chacha20_stub.ietf_chacha20_encrypt ~key ~counter ~nonce
        ~plaintext
    in
    if not (Bytes.equal expected actual_ciphertext) then
      failwith
        (Printf.sprintf "%s: wrong ciphertext at size %d" tier.name
           (Bytes.length plaintext))

let make_test tier =
  Core_bench.Bench.Test.create_indexed ~name:tier.name ~args:sizes (fun size ->
      let key = Bytes.init 32 Char.chr in
      let nonce = Bytes.init 12 (fun i -> Char.chr (0xa0 + i)) in
      let plaintext =
        Bytes.init size (fun i -> Char.chr (((i * 7) + 3) land 0xff))
      in
      let ciphertext = Bytes.create size in
      let run = tier.prepare ~key ~nonce in
      let encrypt () = run ~counter ~plaintext ~ciphertext in
      check tier ~key ~nonce ~plaintext ~ciphertext encrypt;
      Core.Staged.stage encrypt)

let selected_tiers () =
  match Sys.getenv_opt "BENCH_TIER" with
  | None -> tiers
  | Some name -> (
      match List.filter (fun t -> t.name = name) tiers with
      | [] -> failwith ("unknown tier: " ^ name)
      | l -> l)

let () =
  if sodium_init () < 0 then failwith "sodium_init failed";
  Command_unix.run
    (Core_bench.Bench.make_command (List.map make_test (selected_tiers ())))
