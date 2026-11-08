#ifndef ROBDD_BACKEND_H
#define ROBDD_BACKEND_H
#include <stdint.h>
#include <stddef.h>
struct robdd_key { int kind; uintptr_t pointer; uint64_t bits; int negated; };
struct robdd_backend {
  void *(*constant)(int);
  void *(*node)(int, const void *, const void *);
  int (*top)(const void *);
  int (*children)(const void *, void **, void **);
  void (*release)(void *);
  struct robdd_key (*key)(const void *);
  /* Chaque opérateur renvoie une référence appartenant à l'appelant. */
  void *(*negate)(const void *);
  void *(*conjunction)(const void *, const void *);
  void *(*disjunction)(const void *, const void *);
};
/* Les six variables de poids faible sont encodées dans la table. */
static int table_top(uint64_t t) {
  int v;
  for (v = 5; v >= 0; --v) {
    unsigned shift = 1u << v;
    uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
    if (((t ^ (t >> shift)) & mask) != 0) return v;
  }
  return -1;
}
static uint64_t table_branch(uint64_t t, int v, int value) {
  uint64_t result = 0;
  unsigned i, bit = 1u << v;
  for (i = 0; i < 64; ++i) {
    unsigned source = value ? i | bit : i & ~bit;
    if ((t >> source) & UINT64_C(1)) result |= UINT64_C(1) << i;
  }
  return result;
}
#endif
