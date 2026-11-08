#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "prefix_67.h"
#include "hash_test_67_src.h"
#include "unprefix_67.h"

static int distinct(const uint64_t *values, int count) {
  int i, j, unique = 0;
  for (i = 0; i < count; i++) {
    for (j = 0; j < i && values[j] != values[i]; j++) {}
    if (j == i) unique++;
  }
  return unique;
}

CAMLprim value caml_test_hash67(value unit) {
  CAMLparam1(unit);
  uint64_t diagonal[128], nodes[128];
  int i, distinct_signs = 0;
  for (i = 0; i < 128; i++) {
    diagonal[i] = hash_pair67((uint64_t)i, (uint64_t)i) % LENCACHEAND;
    nodes[i] = hash_node67(0, (uint64_t)i, 6, 0, 0, 0) % LENHASH;
    if (hash_node67(0, (uint64_t)i, 6, 1, 0, 0) % LENHASH !=
        hash_node67(0, (uint64_t)i, 6, 1, 0, 1) % LENHASH) distinct_signs++;
  }
  if (distinct(diagonal, 128) < 110)
    caml_failwith("67 : collisions excessives pour les couples identiques");
  if (distinct(nodes, 128) < 115)
    caml_failwith("67 : collisions excessives dans la table des nœuds");
  if (distinct_signs < 120)
    caml_failwith("67 : liens complémentés mal répartis");
  CAMLreturn(Val_unit);
}
