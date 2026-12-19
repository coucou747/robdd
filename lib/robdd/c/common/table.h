#ifndef ROBDD_TABLE_H
#define ROBDD_TABLE_H
#include <stdint.h>

/* Les six variables de poids faible sont encodées dans la table. */
static int table_top(uint64_t t) {
  int v;
  for (v = 5; v >= 0; --v) {
    unsigned shift = 1u << v;
    uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
    if (((t ^ (t >> shift)) & mask) != 0)
      return v;
  }
  return -1;
}
static uint64_t table_branch(uint64_t t, int v, int value) {
  uint64_t result = 0;
  unsigned i, bit = 1u << v;
  for (i = 0; i < 64; ++i) {
    unsigned source = value ? i | bit : i & ~bit;
    if ((t >> source) & UINT64_C(1))
      result |= UINT64_C(1) << i;
  }
  return result;
}
#endif
