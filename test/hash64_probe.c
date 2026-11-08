#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "prefix_64.h"
#include "hash_test_64_src.h"
#include "unprefix_64.h"

static int distinct(const uint64_t *values, int count) {
  int i, j, unique = 0;
  for (i = 0; i < count; i++) {
    for (j = 0; j < i && values[j] != values[i]; j++) {}
    if (j == i) unique++;
  }
  return unique;
}

CAMLprim value caml_test_hash64(value unit) {
  CAMLparam1(unit);
  uint64_t fixed_zero[128], diagonal[128];
  int i;
  for (i = 0; i < 128; i++) {
    fixed_zero[i] = b64_hash_(0, (uint64_t)i, 6) % LENHASH;
    diagonal[i] = b64_hash_((uint64_t)i, (uint64_t)i, 1) % LENCACHEAND;
  }
  if (distinct(fixed_zero, 128) < 115)
    caml_failwith("64 : collisions excessives quand la première branche est nulle");
  if (distinct(diagonal, 128) < 110)
    caml_failwith("64 : collisions excessives pour les couples identiques");
  CAMLreturn(Val_unit);
}
