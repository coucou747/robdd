#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "simple/engine.inc"

CAMLprim value caml_test_hash_simple(value unit) {
  CAMLparam1(unit);
  struct robdd nodes[128];
  uint64_t values[128];
  int i, j, unique = 0;
  for (i = 0; i < 128; i++)
    values[i] = hash_pair_simple(&nodes[i], &nodes[i]) % MEMO_BUCKETS;
  for (i = 0; i < 128; i++) {
    for (j = 0; j < i && values[j] != values[i]; j++) {
    }
    if (j == i)
      unique++;
  }
  if (unique < 110)
    caml_failwith("C simple : collisions excessives pour les couples identiques");
  CAMLreturn(Val_unit);
}
