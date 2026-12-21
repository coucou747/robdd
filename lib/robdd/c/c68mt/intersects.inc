/* Boolean reachability in the product DAG. Inputs keep every borrowed edge
   alive; the explicit stack and visited set are charged to the native budget. */
static uint64_t mt_intersection_hash(struct mt_key k) {
  return mt_key_hash(&k);
}
static int mt_intersection_equal(struct mt_key a, struct mt_key b) {
  return a.a == b.a && a.b == b.b && a.tags == b.tags;
}
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) mt_alloc_uninitialized(n)
#define kcalloc(n, s) mt_local_calloc((n), (s))
#define krealloc(p, n) mt_local_realloc((p), (n))
#define kfree(p) mt_free(p)
KHASH_INIT(intersection68mt, struct mt_key, char, 0, mt_intersection_hash, mt_intersection_equal)
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) malloc(n)
#define kcalloc(n, s) calloc((n), (s))
#define krealloc(p, n) realloc((p), (n))
#define kfree(p) free(p)
int backend_68mt_intersects(const void *left, const void *right, int *out) {
  struct pair {
    mt_bdd a, b;
  };
  mt_enter();
  size_t capacity = 64, n = 1;
  struct pair *stack = mt_alloc_uninitialized(capacity * sizeof(*stack));
  khash_t(intersection68mt) *seen = kh_init(intersection68mt);
  int status = 0, result = 0;
  if (!stack || !seen)
    goto done;
  stack[0] = (struct pair){*(const mt_bdd *)left, *(const mt_bdd *)right};
  while (n) {
    mt_safe();
    if (backend_68mt_deadline_expired())
      goto done;
    struct pair p = stack[--n];
    mt_bdd a = p.a, b = p.b;
    if (a.i == table && b.i == table) {
      if (a.r.table & b.r.table) {
        result = 1;
        break;
      }
      continue;
    }
    if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table))
      continue;
    if ((a.i == table && a.r.table == UINT64_MAX) || (b.i == table && b.r.table == UINT64_MAX) ||
        mt_eq(a, b)) {
      result = 1;
      break;
    }
    if (a.i == binary && b.i == binary && a.r.binary == b.r.binary)
      continue;
    int added;
    kh_put(intersection68mt, seen, mt_key_make(a, b, 0), &added);
    if (added < 0)
      goto done;
    if (!added)
      continue;
    unsigned va = a.i == table ? 5 : robdd_var(a.r.binary),
             vb = b.i == table ? 5 : robdd_var(b.r.binary);
    unsigned var = va > vb ? va : vb;
    mt_bdd ah = a, al = a, bh = b, bl = b;
    if (va == var)
      logical_children(a, &ah, &al);
    if (vb == var)
      logical_children(b, &bh, &bl);
    if (n + 2 > capacity) {
      struct pair *grown = mt_local_realloc(stack, 2 * capacity * sizeof(*stack));
      if (!grown)
        goto done;
      stack = grown;
      capacity *= 2;
    }
    stack[n++] = (struct pair){al, bl};
    stack[n++] = (struct pair){ah, bh};
  }
  *out = result;
  status = 1;
done:
  kh_destroy(intersection68mt, seen);
  mt_free(stack);
  mt_leave();
  return status;
}
