#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
/* Adapted from c68/engine.inc. Keep C68's values, use packed 32-byte nodes,
   normalization and recursive algorithms; concurrency hooks are explicit.
   See C68MT.md for the lifetime changes required by shared unique tables. */
#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
#include <assert.h>
#include <string.h>
#include <stdatomic.h>
#include <pthread.h>
#include <sched.h>
#include <errno.h>
#include <limits.h>
#include <time.h>
#include <sys/resource.h>
#include <unistd.h>
#include "vendor/khash.h"
enum mt_metric {
  MT_AND_CALLS,
  MT_AE_CALLS,
  MT_MAKE_CALLS,
  MT_RETAINS,
  MT_RELEASES,
  MT_PREFLIGHT_CALLS,
  MT_PREFLIGHT_LOOKUPS,
  MT_PREFLIGHT_HITS,
  MT_JOIN_CALLS,
  MT_JOIN_PARKS,
  MT_JOIN_WAIT_NS,
  MT_METRIC_COUNT
};
static inline void mt_metric_add(enum mt_metric metric, uint64_t amount);
static uint64_t table_false = 0;
static uint64_t table_true = -1;

static inline uint64_t table_truevar(char v) {
  uint64_t n = 1 << v;
  uint64_t t = ((1L << n) - 1) << n;
  while (n < 64) {
    n = n << 1;
    t = (t << n) | t;
  }
  return t;
}

static int table_count(uint64_t table) {
  int c = 0;
  while (table != 0) {
    c = c + (table & 1);
    table = table >> 1L;
  }
  return c;
}

static inline uint64_t table_and(uint64_t a, uint64_t b) {
  return a & b;
}

static inline uint64_t table_or(uint64_t a, uint64_t b) {
  return a | b;
}

static inline uint64_t table_not(uint64_t a) {
  return ~a;
}

enum implem { binary, table };

union robdd_content {
  uint64_t table;
  struct robdd_s *binary;
};

struct robdd_i {
  union robdd_content r;
  /* Deux tags dans un octet : table/binaire et négation. */
  union {
    uint8_t flags;
    struct {
      uint8_t i : 1;
      uint8_t not : 1;
    };
  };
};

struct robdd_s {
  /* Low 24 bits: references; bit 24: occupied, including unreferenced descendants. */
  _Atomic uint32_t nref_var;
  uint32_t uid;
  union robdd_content high_payload, low_payload;
  uint8_t high_flags, low_flags;
  uint16_t variable;
};

/* Keep edge payloads aligned and flags together, avoiding the seven padding
   bytes of each public value. Reconstruct values without pointer indirection.
   The remaining high flag bits belong to the collector, not to the edge. */
static inline struct robdd_i robdd_high(const struct robdd_s *node) {
  return (struct robdd_i){.r = node->high_payload, .flags = node->high_flags & 3};
}
static inline struct robdd_i robdd_low(const struct robdd_s *node) {
  return (struct robdd_i){.r = node->low_payload, .flags = node->low_flags & 3};
}

#define ROBDD68_NREF_MASK UINT32_C(0x00ffffff)
#define ROBDD68_MAX_NREF ROBDD68_NREF_MASK

static inline uint32_t robdd_refcount(const struct robdd_s *node) {
  return node->nref_var & ROBDD68_NREF_MASK;
}

static inline int robdd_var(const struct robdd_s *node) {
  return node->variable;
}

static inline void robdd_set_header(struct robdd_s *node, int var, uint32_t refs) {
  assert(var >= 0 && var <= UINT16_MAX);
  assert(refs <= ROBDD68_MAX_NREF);
  node->variable = (uint16_t)var;
  node->nref_var = UINT32_C(0x01000000) | refs;
}

static inline void robdd_set_refcount(struct robdd_s *node, uint32_t refs) {
  assert(refs <= ROBDD68_MAX_NREF);
  node->nref_var = (node->nref_var & UINT32_C(0xff000000)) | refs;
}

_Static_assert(sizeof(struct robdd_i) == 16, "robdd_i doit rester à 16 octets");
_Static_assert(offsetof(struct robdd_i, flags) == sizeof(union robdd_content),
               "les tags robdd_i doivent tenir après la charge utile");
_Static_assert(sizeof(struct robdd_s) == 32, "robdd_s compact doit faire 32 octets");

typedef struct robdd_i robdd;
typedef robdd mt_bdd;
static inline robdd robdd_of_table(uint64_t t) {
  robdd out;
  out.flags = 0;
  out.r.table = t;
  out.i = table;
  out.not = 0;
  return out;
}

static inline int robdd_eq(robdd a, robdd b) {
  return a.i == b.i &&
         (a.i == table ? a.r.table == b.r.table : a.r.binary == b.r.binary && !!a.not == !!b.not );
}

static inline void retain(robdd a) {
  if (a.i == binary) {
    mt_metric_add(MT_RETAINS, 1);
    uint32_t old = atomic_fetch_add_explicit(&a.r.binary->nref_var, 1, memory_order_relaxed);
    if ((old & ROBDD68_NREF_MASK) == ROBDD68_MAX_NREF)
      abort();
  }
}
static inline void release(robdd a) {
  if (a.i == binary) {
    mt_metric_add(MT_RELEASES, 1);
    uint32_t old = atomic_fetch_sub_explicit(&a.r.binary->nref_var, 1, memory_order_relaxed);
    assert(old & ROBDD68_NREF_MASK);
  }
}
static inline robdd not(robdd a) {
  robdd out;
  out.flags = 0;
  if (a.i == table) {
    out.i = table;
    out.not = 0;
    out.r.table = table_not(a.r.table);
  } else {
    out.i = binary;
    out.r.binary = a.r.binary;
    out.not = !a.not ;
  }
  return out;
}

static uint64_t hash_mix68(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair68(uint64_t a, uint64_t b) {
  uint64_t y = hash_mix68(b);
  return hash_mix68(a) ^ ((y << 1) | (y >> 63));
}

static uint64_t hash_node68(uint64_t a, uint64_t b, int var, int a_binary, int b_binary,
                            int a_not) {
  uint64_t tags = ((uint64_t)(unsigned int)var << 3) | ((uint64_t) !!a_binary << 2) |
                  ((uint64_t) !!b_binary << 1) | !!a_not;
  return hash_pair68(a, b) ^ hash_mix68(tags);
}

static uint64_t node_hash68(struct robdd_s *n) {
  robdd t = robdd_high(n), f = robdd_low(n);
  return hash_node68(t.i == table ? t.r.table : t.r.binary->uid,
                     f.i == table ? f.r.table : f.r.binary->uid, robdd_var(n), t.i == binary,
                     f.i == binary, t.not );
}
static int node_equal68(struct robdd_s *a, struct robdd_s *b) {
  return robdd_var(a) == robdd_var(b) && robdd_eq(robdd_high(a), robdd_high(b)) &&
         robdd_eq(robdd_low(a), robdd_low(b));
}
_Static_assert(sizeof(robdd) == 16, "C68 value layout");
_Static_assert(sizeof(struct robdd_s) == 32, "C68 node layout");
static robdd true = {.r.table = UINT64_MAX, .i = table};
static robdd false = {.r.table = 0, .i = table};
#include "c68mt/runtime.inc"
#include "c68mt/operations.inc"
