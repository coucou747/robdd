/* Borrowed inputs remain alive until all tasks have joined. Keep low indices inline. */
static int mt_selected(struct mt_context *c, unsigned var) {
  if (var < 256)
    return (c->vars[var / 64] >> (var % 64)) & 1;
  if (!c->sorted) {
    for (size_t i = 0; i < c->selected_count; ++i)
      if (c->selected[i] == (int)var)
        return 1;
    return 0;
  }
  size_t lo = 0, hi = c->selected_count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (c->selected[mid] < (int)var)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo < c->selected_count && c->selected[lo] == (int)var;
}
static int mt_flip_selected(const struct mt_context *c, unsigned var) {
  if (var < 256)
    return (c->flip[var / 64] >> (var % 64)) & 1;
  return var / 64 < c->flip_words && ((c->wide_flip[var / 64] >> (var % 64)) & 1);
}
static void mt_context_init_below(struct mt_context *c, const int *vars, size_t n, unsigned top) {
  (void)top;
  memset(c, 0, sizeof(*c));
  atomic_init(&c->tasks, 0);
  atomic_init(&c->failed, 0);
  atomic_init(&c->remaining, 0);
  c->deadline = mt_deadline_scope;
  mt_deadline_poll(c, 1);
  c->minimum_selected = 65536;
  c->selected = vars;
  c->selected_count = n;
  c->sorted = 1;
  for (size_t i = 0; i < n; ++i) {
    if (i && vars[i - 1] > vars[i])
      c->sorted = 0;
    if ((unsigned)vars[i] > 65535)
      continue;
    if ((unsigned)vars[i] < c->minimum_selected)
      c->minimum_selected = (unsigned)vars[i];
    if (vars[i] < 256)
      c->vars[vars[i] / 64] |= UINT64_C(1) << (vars[i] % 64);
  }
}
static void mt_context_init(struct mt_context *c, const int *vars, size_t n) {
  mt_context_init_below(c, vars, n, 65535);
}
static void mt_context_flip_below(struct mt_context *c, const uint64_t *flip, unsigned top) {
  if (!flip)
    return;
  memcpy(c->flip, flip, sizeof(c->flip));
  c->wide_flip = flip;
  c->flip_words = top / 64 + 1;
  for (unsigned w = 0; w < c->flip_words; ++w) {
    uint64_t bits = flip[w];
    if (bits) {
      unsigned v = w * 64 + (unsigned)__builtin_ctzll(bits);
      if (v < c->minimum_selected)
        c->minimum_selected = v;
      break;
    }
  }
}
static mt_bdd mt_apply(mt_bdd, mt_bdd, unsigned, struct mt_context *, unsigned);
static mt_bdd mt_multi(const void *const *, size_t, struct mt_context *, unsigned);
