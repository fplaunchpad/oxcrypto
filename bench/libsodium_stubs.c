#include <caml/mlvalues.h>
#include <sodium.h>

/* sodium_init picks the best ChaCha20 implementation for this CPU and is to be
   called before any other libsodium function. It returns 0 (done), 1 (already
   done) or -1 (error). */
value bench_sodium_init(value unit) {
  (void)unit;
  return Val_int(sodium_init());
}

int bench_sodium_chacha20_ietf_xor_ic(value c, value m, intnat len, value nonce,
                                      int32_t counter, value key) {
  return crypto_stream_chacha20_ietf_xor_ic(
      Bytes_val(c), Bytes_val(m), (unsigned long long)len, Bytes_val(nonce),
      (uint32_t)counter, Bytes_val(key));
}

/* Bytecode stub since the function has more than 5 arguments. */
value bench_sodium_chacha20_ietf_xor_ic_byte(value *argv, int argn) {
  (void)argn;
  return Val_int(
      bench_sodium_chacha20_ietf_xor_ic(argv[0], argv[1], Long_val(argv[2]),
                                        argv[3], Int32_val(argv[4]), argv[5]));
}
