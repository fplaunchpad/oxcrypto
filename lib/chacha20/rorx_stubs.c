/* OCaml generates a function value for every external (defined in
   rotate_amd64.ml) and that value stores the address of this symbol (external
   ror). The linker needs the symbol defined, although no call to the function
   is actually present in the compiled object.
 */

#include <caml/mlvalues.h>
#include <stdint.h>
#include <stdlib.h>

int64_t caml_bmi2_rorx_int32(intnat n, int64_t x) {
  (void)n;
  (void)x;
  abort();
}
