#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "prefix_66.h"
#include "hash_test_66_src.h"
#include "unprefix_66.h"

static int distinct(const uint64_t *values, int count) {
  int i, j, unique = 0;
  for (i = 0; i < count; i++) {
    for (j = 0; j < i && values[j] != values[i]; j++) {}
    if (j == i) unique++;
  }
  return unique;
}

CAMLprim value caml_test_hash66(value unit) {
  CAMLparam1(unit);
  uint64_t diagonal[128], nodes[128];
  int i;
  for (i = 0; i < 128; i++) {
    diagonal[i] = hash_pair66((uint64_t)i, (uint64_t)i) % LENCACHENAND;
    nodes[i] = hash_node66(0, (uint64_t)i, 6) % lenhash;
  }
  if (distinct(diagonal, 128) < 110)
    caml_failwith("66 : collisions excessives pour NAND(a, a)");
  if (distinct(nodes, 128) < 115)
    caml_failwith("66 : collisions excessives dans la table des nœuds");
  CAMLreturn(Val_unit);
}
