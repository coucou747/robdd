#include "backend.h"
#include "prefix_68.h"
#include "robdd_68_src.h"
#include "unprefix_68.h"
#include <limits.h>
extern const struct robdd_backend backend_68;

static void *constant(int x) {
  robdd *r = malloc(sizeof *r); if (r) *r = b68_robdd_of_table(x ? UINT64_MAX : 0); return r;
}
static void *node(int v, const void *t, const void *f) {
  robdd *r = malloc(sizeof *r); if (r) *r = b68_make(v, *(const robdd *)t, *(const robdd *)f); return r;
}
static int top(const void *p) {
  const robdd *r = p;
  return r->i == table ? table_top(r->r.table) : r->r.binary->var;
}
static int children(const void *p, void **t, void **f) {
  const robdd *r = p;
  robdd *a = malloc(sizeof *a), *b = malloc(sizeof *b);
  if (!a || !b) { free(a); free(b); *t = *f = NULL; return 0; }
  if (r->i == table) {
    int v = table_top(r->r.table);
    *a = b68_robdd_of_table(table_branch(r->r.table, v, 1));
    *b = b68_robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->b68_true; *b = r->r.binary->b68_false;
    if (r->b68_not) { *a = b68_not(*a); *b = b68_not(*b); }
    b68_retain(*a); b68_retain(*b);
  }
  *t = a; *f = b; return 1;
}
static void destroy(void *p) { if (p) { b68_release(*(robdd *)p); free(p); } }
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = { r->i == table ? 0 : 1, 0, 0, 0 };
  if (r->i == table) k.bits = r->r.table;
  else { k.pointer = (uintptr_t)r->r.binary; k.negated = !!r->b68_not; }
  return k;
}
static void init_terminals(void) {
  b68_true = b68_robdd_of_table(UINT64_MAX);
  b68_false = b68_robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_not(*(const robdd *)a); b68_retain(*r); }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_and(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b68_or(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) {
  robdd *args;
  robdd result;
  size_t i;
  if (!n || n > (size_t)INT_MAX || n > SIZE_MAX / sizeof(*args)) return NULL;
  args = malloc(n * sizeof(*args));
  if (!args) return NULL;
  for (i = 0; i < n; ++i) args[i] = *(const robdd *)values[i];
  init_terminals();
  result = b68_multi_and(args, (int)n);
  free(args);
  robdd *out = malloc(sizeof(*out));
  if (!out) { b68_release(result); return NULL; }
  *out = result;
  return out;
}
const struct robdd_backend backend_68 = { constant, node, top, children, destroy, key, negate, conjunction, disjunction, multi_conjunction };
