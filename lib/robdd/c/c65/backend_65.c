#include "common/backend.h"
#include "common/table.h"
#include "common/multi_and.h"
#include "c65/engine.inc"

static void *constant(int x) {
  return robdd_of_table(x ? UINT64_MAX : 0);
}
static void *node(int v, const void *t, const void *f) {
  return make(v, (struct robdd *)t, (struct robdd *)f);
}
static int top(const void *p) {
  const struct robdd *r = p;
  return r->i == table ? table_top(r->r.table) : r->r.binary.var;
}
static int children(const void *p, void **t, void **f) {
  const struct robdd *r = p;
  if (r->i == table) {
    int v = table_top(r->r.table);
    *t = robdd_of_table(table_branch(r->r.table, v, 1));
    if (!*t) {
      *f = NULL;
      return 0;
    }
    *f = robdd_of_table(table_branch(r->r.table, v, 0));
    if (!*f) {
      release(*t);
      *t = NULL;
      return 0;
    }
    return 1;
  }
  *t = r->r.binary.true;
  *f = r->r.binary.false;
  retain(*t);
  retain(*f);
  return 1;
}
static void destroy(void *p) {
  if (p)
    release(p);
}
static int equal(const void *a, const void *b) {
  return robdd_eq((const struct robdd *)a, (const struct robdd *)b);
}
static struct robdd_key key(const void *p) {
  const struct robdd *r = p;
  struct robdd_key k = {r->i == table ? 0 : 1, 0, 0, 0};
  if (r->i == table)
    k.bits = r->r.table;
  else
    k.pointer = (uintptr_t)r;
  return k;
}
static void *negate(const void *a) {
  return not((struct robdd *)a);
}
static void *conjunction(const void *a, const void *b) {
  return and((struct robdd *)a, (struct robdd *)b);
}
static void *disjunction(const void *a, const void *b) {
  return or ((struct robdd *)a, (struct robdd *)b);
}
static void *multi_conjunction(const void *const *values, size_t n) {
  return robdd_multi_and_fallback(&backend_65, values, n);
}
const struct robdd_backend backend_65 = {
    .constant = constant,
    .node = node,
    .top = top,
    .children = children,
    .release = destroy,
    .key = key,
    .equal = equal,
    .negate = negate,
    .conjunction = conjunction,
    .disjunction = disjunction,
    .multi_conjunction = multi_conjunction,
};
