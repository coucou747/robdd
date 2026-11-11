#include <caml/mlvalues.h>
#include <caml/memory.h>
#include "robdd_68.c"
#include "count_positions_probe.h"

CAMLprim value caml_test_count68_false_table(value unit) {
  CAMLparam1(unit);
  uint64_t count = count_false_table_with_complement(
      robdd_of_table, make, not, count_positions, release);
  CAMLreturn(Val_long((intnat)count));
}
