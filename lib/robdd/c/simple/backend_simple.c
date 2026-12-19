#include "common/backend.h"
#include "common/multi_and.h"
#include "simple/engine.inc"
static void *constant(int x) {
  return x ? &terminal_true : &terminal_false;
}
static void *node(int v, const void *t, const void *f) {
  return make(v, (struct robdd *)t, (struct robdd *)f);
}
static int top(const void *p) {
  return ((const struct robdd *)p)->var;
}
static int children(const void *p, void **t, void **f) {
  const struct robdd *r = p;
  *t = r->iftrue;
  *f = r->iffalse;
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
  struct robdd_key k = {r->var < 0 ? 0 : 1, 0, 0, 0};
  if (r->var < 0)
    k.bits = r->terminal ? UINT64_MAX : 0;
  else
    k.pointer = (uintptr_t)p;
  return k;
}
static void *negate(const void *a) {
  return boolean_operation(OP_NOT, (struct robdd *)a, NULL);
}
static void *conjunction(const void *a, const void *b) {
  return boolean_operation(OP_AND, (struct robdd *)a, (struct robdd *)b);
}
static void *disjunction(const void *a, const void *b) {
  return boolean_operation(OP_OR, (struct robdd *)a, (struct robdd *)b);
}
static void *multi_conjunction(const void *const *values, size_t n) {
  return robdd_multi_and_fallback(&backend_simple, values, n);
}
const struct robdd_backend backend_simple = {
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
