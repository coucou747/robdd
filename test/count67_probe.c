#include <caml/mlvalues.h>
#include <caml/memory.h>
#include "prefix_67.h"
#include "count_test_67_src.h"
#include "unprefix_67.h"
#include "count_positions_probe.h"

CAMLprim value caml_test_count67_false_table(value unit) {
  CAMLparam1(unit);
  uint64_t count = count_false_table_with_complement(
      b67_robdd_of_table, b67_make, b67_not, b67_count_positions, b67_release);
  CAMLreturn(Val_long((intnat)count));
}
