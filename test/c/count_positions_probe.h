#include <stdint.h>

static uint64_t count_false_table_with_complement(robdd (*of_table)(uint64_t),
                                                  robdd (*make_node)(int, robdd, robdd),
                                                  robdd (*negate)(robdd),
                                                  uint64_t (*count_positions)(robdd, int),
                                                  void (*release)(robdd)) {
  robdd yes_table = of_table(UINT64_C(1));
  robdd no_table = of_table(UINT64_C(0));
  robdd node = make_node(6, yes_table, no_table);
  robdd complemented = negate(node);
  uint64_t count = count_positions(complemented, 1);
  release(node);
  return count;
}
