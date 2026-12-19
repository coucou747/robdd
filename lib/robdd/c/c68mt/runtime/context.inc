static int mt_selected(struct mt_context *c, unsigned var) {
  return (c->vars[var / 64] >> (var % 64)) & 1;
}
static int mt_flip_selected(const struct mt_context *c, unsigned var) {
  return (c->flip[var / 64] >> (var % 64)) & 1;
}
static void mt_context_init_below(struct mt_context *c, const int *vars, size_t n, unsigned top) {
  memset(c, 0, sizeof(*c));
  atomic_init(&c->tasks, 0);
  atomic_init(&c->failed, 0);
  atomic_init(&c->remaining, 0);
  if (!n)
    return;
  for (size_t i = 0; i < n; i++)
    if (vars[i] >= 0 && vars[i] <= 255)
      c->vars[vars[i] / 64] |= UINT64_C(1) << (vars[i] % 64);
  unsigned any = 0;
  for (unsigned i = 0; i <= top; i++) {
    any |= mt_selected(c, i);
    c->below[i] = any;
  }
}
static void mt_context_init(struct mt_context *c, const int *vars, size_t n) {
  mt_context_init_below(c, vars, n, 255);
}
static void mt_context_flip_below(struct mt_context *c, const uint64_t *flip, unsigned top) {
  if (!flip)
    return;
  memcpy(c->flip, flip, sizeof(c->flip));
  unsigned any = 0;
  for (unsigned i = 0; i <= top; i++) {
    any |= mt_flip_selected(c, i);
    c->below[i] |= any;
  }
}
static mt_bdd mt_apply(mt_bdd, mt_bdd, unsigned, struct mt_context *, unsigned);
static mt_bdd mt_multi(const void *const *, size_t, struct mt_context *, unsigned);
