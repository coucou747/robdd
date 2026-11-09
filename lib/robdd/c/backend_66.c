#include "backend.h"
#include "prefix_66.h"
#include "robdd_66_src.h"
#include "unprefix_66.h"
extern const struct robdd_backend backend_66;

static void *constant(int x) {
  robdd *r = malloc(sizeof *r); if (r) *r = b66_robdd_of_table(x ? UINT64_MAX : 0); return r;
}
static void *node(int v, const void *t, const void *f) {
  robdd *r = malloc(sizeof *r); if (r) *r = b66_make(v, *(const robdd *)t, *(const robdd *)f); return r;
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
    *a = b66_robdd_of_table(table_branch(r->r.table, v, 1));
    *b = b66_robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->b66_true; *b = r->r.binary->b66_false;
    
    b66_retain(*a); b66_retain(*b);
  }
  *t = a; *f = b; return 1;
}
static void destroy(void *p) { if (p) { b66_release(*(robdd *)p); free(p); } }
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = { r->i == table ? 0 : 1, 0, 0, 0 };
  if (r->i == table) k.bits = r->r.table;
  else { k.pointer = (uintptr_t)r->r.binary;  }
  return k;
}
static void init_terminals(void) {
  b66_true = b66_robdd_of_table(UINT64_MAX);
  b66_false = b66_robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b66_not(*(const robdd *)a);  }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b66_and(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) { init_terminals(); *r = b66_or(*(const robdd *)a, *(const robdd *)b); }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) { return robdd_multi_and_fallback(&backend_66, values, n); }
const struct robdd_backend backend_66 = { constant, node, top, children, destroy, key, negate, conjunction, disjunction, multi_conjunction };
