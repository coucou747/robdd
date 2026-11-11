#include <caml/mlvalues.h>
#include <caml/memory.h>
#define ROBDD_EMBEDDED
#include "robdd_67.c"
#undef ROBDD_EMBEDDED
#include "count_positions_probe.h"

CAMLprim value caml_test_count67_false_table(value unit) {
  CAMLparam1(unit);
  uint64_t count = count_false_table_with_complement(
      robdd_of_table, make, not, count_positions, release);
  CAMLreturn(Val_long((intnat)count));
}
