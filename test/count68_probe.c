#include <caml/mlvalues.h>
#include <caml/memory.h>
#include "prefix_68.h"
#include "count_test_68_src.h"
#include "unprefix_68.h"
#include "count_positions_probe.h"

CAMLprim value caml_test_count68_false_table(value unit) {
  CAMLparam1(unit);
  uint64_t count = count_false_table_with_complement(
      b68_robdd_of_table, b68_make, b68_not, b68_count_positions, b68_release);
  CAMLreturn(Val_long((intnat)count));
}
