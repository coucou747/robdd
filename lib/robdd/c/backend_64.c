#include "backend.h"
#include "prefix_64.h"
#include "robdd_64_src.h"
#include "unprefix_64.h"
extern const struct robdd_backend backend_64;

static void *constant(int x) {
  robdd *r = malloc(sizeof *r); if (r) *r = b64_robdd_of_table(x ? UINT64_MAX : 0); return r;
}
static void *node(int v, const void *t, const void *f) {
  robdd *r = malloc(sizeof *r); if (r) *r = b64_make(v, *(const robdd *)t, *(const robdd *)f); return r;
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
    *a = b64_robdd_of_table(table_branch(r->r.table, v, 1));
    *b = b64_robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->b64_true; *b = r->r.binary->b64_false;
    if (r->b64_not) { *a = b64_not(*a); *b = b64_not(*b); }
    b64_retain(*a); b64_retain(*b);
  }
  *t = a; *f = b; return 1;
}
static void destroy(void *p) { if (p) { b64_release(*(robdd *)p); free(p); } }
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = { r->i == table ? 0 : 1, 0, 0, 0 };
  if (r->i == table) k.bits = r->r.table;
  else { k.pointer = (uintptr_t)r->r.binary; k.negated = !!r->b64_not; }
  return k;
}
static void init_terminals(void) {
  b64_true = b64_robdd_of_table(UINT64_MAX);
  b64_false = b64_robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b64_not(*(const robdd *)a); b64_retain(*r); }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b64_and(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b64_or(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) { return robdd_multi_and_fallback(&backend_64, values, n); }
const struct robdd_backend backend_64 = { constant, node, top, children, destroy, key, negate, conjunction, disjunction, multi_conjunction };
