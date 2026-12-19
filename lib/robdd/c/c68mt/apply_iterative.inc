/* Explicit continuation stack after the bounded recursive/parallel prefix. */
struct mt_apply_frame {
  mt_bdd a, b, ah, al, bh, bl, high, low;
  struct mt_key key;
  unsigned op, var, stage, cached;
};
static mt_bdd mt_apply_iterative(mt_bdd a, mt_bdd b, unsigned op) {
  struct mt_context *ctx = mt_current_context;
  size_t cap = 64, n = 1;
  struct mt_apply_frame *stack = mt_alloc(cap * sizeof(*stack));
  mt_bdd result = mt_table(0);
  int returning = 0;
  if (!stack) {
    atomic_store(&ctx->failed, 1);
    return result;
  }
  stack[0] = (struct mt_apply_frame){.a = a, .b = b, .op = op};
  while (n && !atomic_load(&ctx->failed)) {
    mt_safe();
    struct mt_apply_frame *f = &stack[n - 1];
    mt_bdd ca, cb;
    unsigned cop;
    if (!returning) {
      if (mt_apply_ready(f->a, f->b, &f->op, ctx, &f->key, &result)) {
        --n;
        returning = 1;
        continue;
      }
      if (!mt_binary_step(ctx))
        break;
      unsigned va = f->a.i == binary ? robdd_var(f->a.r.binary) : 5;
      unsigned vb = f->b.i == binary ? robdd_var(f->b.r.binary) : 5;
      f->var = va > vb ? va : vb;
      f->cached = mt_cache_binary_pair(f->a, f->b);
      if (f->cached)
        f->key = mt_key_make(f->a, f->b, f->op);
      f->ah = f->al = f->a;
      f->bh = f->bl = f->b;
      if (va == f->var) {
        f->ah = robdd_high(f->a.r.binary);
        f->al = robdd_low(f->a.r.binary);
        if (f->a.not ) {
          f->ah = not(f->ah);
          f->al = not(f->al);
        }
      }
      if (vb == f->var) {
        f->bh = robdd_high(f->b.r.binary);
        f->bl = robdd_low(f->b.r.binary);
        if (f->b.not ) {
          f->bh = not(f->bh);
          f->bl = not(f->bl);
        }
      }
      f->stage = 1;
      ca = f->ah;
      cb = f->bh;
      cop = f->op;
    } else if (f->stage == 1) {
      /* Existential abstraction is already true: do not expand the low
         branch or spend its work budget. This also applies before a move. */
      if (f->op && mt_selected(ctx, f->var) && result.i == table &&
          result.r.table == UINT64_MAX) {
        if (f->cached)
          mt_cache_insert(&f->key, result);
        --n;
        returning = 1;
        continue;
      }
      f->high = result;
      result = mt_table(0);
      f->stage = 2;
      ca = f->al;
      cb = f->bl;
      cop = f->op;
    } else if (f->stage == 2) {
      f->low = result;
      result = mt_table(0);
      if (f->op && mt_selected(ctx, f->var)) {
        f->stage = 3;
        ca = not(f->high);
        cb = not(f->low);
        cop = 0;
      } else {
        result = make(f->var ^ (f->op == MT_CACHE_EXISTS_FLIP && mt_flip_selected(ctx, f->var)),
                      f->high, f->low);
        goto complete;
      }
    } else {
      result = not(result);
    complete:
      if (f->cached && !atomic_load(&ctx->failed))
        mt_cache_insert(&f->key, result);
      mt_unpin(f->high);
      mt_unpin(f->low);
      --n;
      returning = 1;
      continue;
    }
    returning = 0;
    if (n == cap) {
      size_t next = cap * 2;
      struct mt_apply_frame *grown = mt_alloc_uninitialized(next * sizeof(*grown));
      if (!grown) {
        atomic_store(&ctx->failed, 1);
        break;
      }
      memcpy(grown, stack, n * sizeof(*stack));
      mt_free(stack);
      stack = grown;
      cap = next;
    }
    stack[n++] = (struct mt_apply_frame){.a = ca, .b = cb, .op = cop};
  }
  if (atomic_load(&ctx->failed)) {
    mt_unpin(result);
    result = mt_table(0);
    for (size_t i = 0; i < n; ++i) {
      if (stack[i].stage >= 2)
        mt_unpin(stack[i].high);
      if (stack[i].stage >= 3)
        mt_unpin(stack[i].low);
    }
  }
  mt_free(stack);
  return result;
}
