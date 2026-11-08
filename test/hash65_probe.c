#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "prefix_65.h"
#include "cache_test_65_src.h"
#include "unprefix_65.h"

CAMLprim value caml_test_hash65(value unit) {
  CAMLparam1(unit);
  struct robdd zero, values[128];
  size_t hashes[128];
  int i, j, unique = 0;
  zero.i = table; zero.r.table = 0;
  for (i = 0; i < 128; i++) {
    values[i].i = table; values[i].r.table = (uint64_t)i;
    hashes[i] = node_hash(6, &zero, &values[i]);
  }
  for (i = 0; i < 128; i++) {
    for (j = 0; j < i && hashes[j] != hashes[i]; j++) {}
    if (j == i) unique++;
  }
  if (unique < 115) caml_failwith("65 : collisions excessives avec une branche nulle");
  CAMLreturn(Val_unit);
}
