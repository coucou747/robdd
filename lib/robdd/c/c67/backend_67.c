#include "common/backend.h"
#include "common/table.h"
#include "common/multi_and.h"
#include <limits.h>
#include "c67/engine.inc"

static void *constant(int x) {
  robdd *r = malloc(sizeof *r);
  if (r)
    *r = robdd_of_table(x ? UINT64_MAX : 0);
  return r;
}
static void *node(int v, const void *t, const void *f) {
  robdd *r = malloc(sizeof *r);
  if (r)
    *r = make(v, *(const robdd *)t, *(const robdd *)f);
  return r;
}
static int top(const void *p) {
  const robdd *r = p;
  return r->i == table ? table_top(r->r.table) : r->r.binary->var;
}
static int children(const void *p, void **t, void **f) {
  const robdd *r = p;
  robdd *a = malloc(sizeof *a), *b = malloc(sizeof *b);
  if (!a || !b) {
    free(a);
    free(b);
    *t = *f = NULL;
    return 0;
  }
  if (r->i == table) {
    int v = table_top(r->r.table);
    *a = robdd_of_table(table_branch(r->r.table, v, 1));
    *b = robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->true;
    *b = r->r.binary->false;
    if (r->not ) {
      *a = not(*a);
      *b = not(*b);
    }
    retain(*a);
    retain(*b);
  }
  *t = a;
  *f = b;
  return 1;
}
static void destroy(void *p) {
  if (p) {
    release(*(robdd *)p);
    free(p);
  }
}
static int equal(const void *a, const void *b) {
  return robdd_eq(*(const robdd *)a, *(const robdd *)b);
}
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = {r->i == table ? 0 : 1, 0, 0, 0};
  if (r->i == table)
    k.bits = r->r.table;
  else {
    k.pointer = (uintptr_t)r->r.binary;
    k.negated = !!r->not ;
  }
  return k;
}
static void init_terminals(void) {
  true = robdd_of_table(UINT64_MAX);
  false = robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = not(*(const robdd *)a);
    retain(*r);
  }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = and(*(const robdd *)a, *(const robdd *)b);
  }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = or (*(const robdd *)a, *(const robdd *)b);
  }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) {
  robdd *args;
  robdd result;
  size_t i;
  if (!n || n > INT_MAX || n > SIZE_MAX / sizeof(*args))
    return NULL;
  init_terminals();
  args = malloc(n * sizeof(*args));
  if (!args)
    return NULL;
  for (i = 0; i < n; ++i)
    args[i] = *(const robdd *)values[i];
  result = and_tab(args, (int)n);
  free(args);
  robdd *out = malloc(sizeof(*out));
  if (!out) {
    release(result);
    return NULL;
  }
  *out = result;
  return out;
}
const struct robdd_backend backend_67 = {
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
