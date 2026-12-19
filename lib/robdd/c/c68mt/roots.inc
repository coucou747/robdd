static mt_bdd *mt_box(mt_bdd a) {
  mt_bdd *p = mt_alloc(sizeof(*p));
  if (p)
    *p = a;
  else
    mt_unpin(a);
  return p;
}
static void *mt_constant(int x) {
  mt_enter();
  void *p = mt_box(mt_table(x ? UINT64_MAX : 0));
  mt_leave();
  return p;
}
static void *mt_node_native(int v, const void *t, const void *f) {
  if (v < 0 || v > 65535)
    return NULL;
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd result = mt_make(v, *(const mt_bdd *)t, *(const mt_bdd *)f, &ctx);
  void *p = NULL;
  if (!atomic_load(&ctx.failed))
    p = mt_box(result);
  else
    mt_unpin(result);
  mt_leave();
  return p;
}
static int mt_top(const void *p) {
  mt_enter();
  mt_bdd a = *(const mt_bdd *)p;
  int v = a.i == binary ? (int)robdd_var(a.r.binary) : table_top(a.r.table);
  mt_leave();
  return v;
}
static int mt_children(const void *p, void **t, void **f) {
  mt_enter();
  mt_bdd a = *(const mt_bdd *)p, high, low;
  if (a.i == binary) {
    high = robdd_high(a.r.binary);
    low = robdd_low(a.r.binary);
    if (a.not ) {
      high = mt_not(high);
      low = mt_not(low);
    }
  } else {
    int v = table_top(a.r.table);
    if (v < 0) {
      *t = *f = NULL;
      mt_leave();
      return 0;
    }
    high = mt_table(table_branch(a.r.table, v, 1));
    low = mt_table(table_branch(a.r.table, v, 0));
  }
  /* Pin both children before an allocation may collect. */
  mt_pin(high);
  mt_pin(low);
  *t = mt_box(high);
  *f = mt_box(low);
  if (!*t || !*f) {
    if (*t) {
      mt_unpin(*(mt_bdd *)*t);
      mt_free(*t);
    }
    if (*f) {
      mt_unpin(*(mt_bdd *)*f);
      mt_free(*f);
    }
    *t = *f = NULL;
    mt_leave();
    return 0;
  }
  mt_leave();
  return 1;
}
static void mt_destroy(void *p) {
  if (!p)
    return;
  mt_enter();
  mt_unpin(*(mt_bdd *)p);
  mt_free(p);
  mt_leave();
}
static struct robdd_key mt_key_native(const void *p) {
  mt_enter();
  mt_bdd a = *(const mt_bdd *)p;
  struct robdd_key key = {.kind = a.i == binary,
                          .pointer = a.i == binary ? (uintptr_t)a.r.binary : 0,
                          .bits = a.i == table ? a.r.table : 0,
                          .negated = a.i == binary ? a.not : 0};
  mt_leave();
  return key;
}
static int mt_equal_native(const void *a, const void *b) {
  mt_enter();
  int eq = mt_eq(*(const mt_bdd *)a, *(const mt_bdd *)b);
  mt_leave();
  return eq;
}
static void *mt_negate_native(const void *p) {
  mt_enter();
  void *out = mt_box(mt_copy(mt_not(*(const mt_bdd *)p)));
  mt_leave();
  return out;
}
