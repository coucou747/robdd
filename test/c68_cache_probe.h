/* Standalone as well as OCaml-driven, with deterministic native allocation faults. */
#include <stdlib.h>
#include <assert.h>
#include <stdint.h>
static long fail_after68 = -1;
static int fail_alloc68(void) {
  if (fail_after68 < 0) return 0;
  if (fail_after68-- == 0) { fail_after68 = -1; return 1; }
  return 0;
}
static void *probe_malloc68(size_t n) { return fail_alloc68() ? NULL : malloc(n); }
static void *probe_calloc68(size_t n, size_t z) { return fail_alloc68() ? NULL : calloc(n, z); }
static void *probe_realloc68(void *p, size_t n) { return fail_alloc68() ? NULL : realloc(p, n); }
#define malloc probe_malloc68
#define calloc probe_calloc68
#define realloc probe_realloc68
#include "backend_68.c"
#undef malloc
#undef calloc
#undef realloc

static int evaluate68(robdd r, unsigned assignment) {
  if (r.i == table) return (r.r.table >> (assignment & 63)) & 1;
  robdd child = assignment & (1U << robdd_var(r.r.binary)) ? r.r.binary->true : r.r.binary->false;
  return evaluate68(child, assignment) ^ !!r.not;
}
static void test_native_count68(void) {
#ifdef B68_NOALLOC
  const struct robdd_backend *backend = &backend_68_noalloc;
#else
  const struct robdd_backend *backend = &backend_68;
#endif
  assert(backend->count != NULL);
  robdd x = make(200, true, false);
  robdd a = make(255, x, robdd_of_table(UINT64_C(0xaaaaaaaaaaaaaaaa)));
  robdd inverse = not(a);
  int sparse[] = {INT_MAX, 255, 200, 100, 5, 0};
  int missing_binary[] = {255, 0};
  int missing_table[] = {255, 200};
  uintptr_t out;
  for (int fault = 0; fault < 12; ++fault) {
    fail_after68 = fault;
    assert(backend->count(&a, sparse, 6, &out) == COUNT_OK && out == 32);
    fail_after68 = -1;
    assert(backend->count(&inverse, sparse, 6, &out) == COUNT_OK && out == 32);
  }
  assert(backend->count(&a, missing_binary, 2, &out) == COUNT_MISSING_VARIABLE);
  assert(backend->count(&a, missing_table, 2, &out) == COUNT_MISSING_VARIABLE);
  int wide[256];
  for (int i = 0; i < 256; ++i) wide[i] = 255 - i;
  assert(backend->count(&a, wide, 256, &out) == COUNT_OK && out == 0);
  assert(backend->count(&true, wide, 256, &out) == COUNT_OK && out == 0);
  assert(backend->count(&false, NULL, 0, &out) == COUNT_OK && out == 0);
  assert(backend->count(&true, NULL, 0, &out) == COUNT_OK && out == 1);
  release(a); release(x);
  assert(live_nodes68 == 0);
}

static void test_cache68(void) {
  init_terminals();
  and_configured68 = 1;
  and_limit68 = 2;
  test_native_count68();
  for (int fault = 0; fault < 8; ++fault) {
    allocation_failed68 = 0;
    fail_after68 = fault;
    void *result = node(6, &true, &false);
    fail_after68 = -1;
    if (result) destroy(result);
    assert(live_nodes68 == 0);
    kh_destroy(unique68, tab_hash_make); tab_hash_make = NULL;
  }
  allocation_failed68 = 0;
  /* Resize, canonical polarity, deletion and tombstone reuse. */
  robdd roots[2048];
  for (int i = 0; i < 2048; ++i) {
    roots[i] = make(6, robdd_of_table((uint64_t)i + 1), false);
    robdd same = make(6, robdd_of_table((uint64_t)i + 1), false);
    robdd opposite = make(6, robdd_of_table(~((uint64_t)i + 1)), true);
    assert(robdd_eq(roots[i], same));
    assert(robdd_eq(roots[i], not(opposite)));
    release(same); release(opposite);
  }
  assert(kh_size(tab_hash_make) == 2048);
  for (int i = 0; i < 2048; ++i) release(roots[i]);
  assert(live_nodes68 == 0 && kh_size(tab_hash_make) == 0);

  robdd a = make(20, true, false);
  robdd b = make(19, true, false);
  robdd c = make(18, true, false);
  robdd ab = and(a, b);
  uint64_t hit = hits_new68;
  robdd ba = and(b, a);
  assert(robdd_eq(ab, ba) && hits_new68 == hit + 1);
  release(ba);
  robdd ac = and(a, c);
  robdd bc = and(b, c); /* rotates ab/ac into old */
  assert(rotations68 > 0);
  uint64_t promoted = promotions68;
  ba = and(b, a);
  assert(robdd_eq(ab, ba) && promotions68 == promoted + 1);
  assert(kh_get(and68, and_old68, and_key68(a,b)) == kh_end(and_old68));
  assert(kh_size(and_new68) == 2 && kh_size(and_old68) == 1);
  release(ba); release(ab); release(ac); release(bc);
  and_clear68();
  release(a); release(b); release(c);
  assert(live_nodes68 == 0);

  /* One-entry generations rotate while both recursive results remain live. */
  and_limit68 = 1;
  a = true; b = true;
  for (int i = 6; i < 60; ++i) {
    robdd next = make(i, i % 2 ? true : a, i % 2 ? a : false);
    release(a); a = next;
    next = make(i, i % 3 ? b : true, i % 3 ? false : b);
    release(b); b = next;
  }
  ab = and(a,b); ba = and(b,a);
  assert(robdd_eq(ab,ba));
  and_clear68();
  assert(count_positions(ab,1) == count_positions(ba,1));
  release(ab); release(ba); release(a); release(b);
  assert(created_and_cache == 0 && live_nodes68 == 0);

  /* Exhaustive truth oracle for complemented binary/table pairs and OR. */
  for (int limit = 1; limit <= 3; ++limit) {
    and_limit68 = limit;
    a = make(6, robdd_of_table(UINT64_C(0x53a58b792a13eac0)),
                   robdd_of_table(UINT64_C(0x8ee177a5532c901b)));
    b = make(7, not(a), robdd_of_table(UINT64_C(0x0f0f37a2ae53ff00)));
    for (int signs = 0; signs < 4; ++signs) {
      robdd x = signs & 1 ? not(a) : a, y = signs & 2 ? not(b) : b;
      ab = and(x,y); ba = or(x,y);
      robdd args[] = {x,y,robdd_of_table(UINT64_C(0xfafafafafafafafa))};
      robdd many = multi_and(args,3);
      for (unsigned assignment = 0; assignment < 256; ++assignment) {
        int av = evaluate68(x,assignment), bv = evaluate68(y,assignment);
        assert(evaluate68(ab,assignment) == (av & bv));
        assert(evaluate68(ba,assignment) == (av | bv));
        assert(evaluate68(many,assignment) == (av & bv & ((UINT64_C(0xfa) >> (assignment & 7)) & 1)));
      }
      release(ab); release(ba); release(many);
    }
    release(a); release(b); and_clear68();
    assert(live_nodes68 == 0);
  }

  /* Promotion from a full new generation can destroy old storage immediately. */
  and_limit68 = 1;
  a = make(6, robdd_of_table(42), false);
  b = make(7, true, false);
  c = make(8, true, false);
  ab = and(a,b); release(ab);
  ac = and(a,c); release(ac); /* ab is now owned only by old */
  uint64_t rotated = rotations68;
  ab = and(b,a); /* promote while new is full */
  assert(rotations68 == rotated + 1 && evaluate68(ab, 255) == 0);
  assert(kh_size(and_new68) == 1 && kh_size(and_old68) == 1);
  release(a); release(b); release(c); and_clear68();
  assert(ab.i == binary); release(ab);
  assert(live_nodes68 == 0);

  /* Recycled addresses must never resurrect stale operand keys. */
  for (int i = 1; i < 400; ++i) {
    a = make(6, robdd_of_table((uint64_t)i << 1), false);
    b = make(7, true, false);
    ab = and(a,b);
    assert(ab.i == binary && robdd_eq(ab.r.binary->true, a));
    release(ab); release(a); release(b);
  }
  and_clear68();
  assert(live_nodes68 == 0);

  /* Each allocation position: mandatory unique failures unwind cleanly;
     optional AND/count/transform memo failures may still succeed. */
  for (int fault = 0; fault < 100; ++fault) {
    allocation_failed68 = 0;
    a = make(8, robdd_of_table(UINT64_C(0xaaaaaaaaaaaaaaaa)), false);
    b = make(9, true, false);
    kh_destroy(unique68, tab_hash_make); /* rebuild a valid set before faults */
    tab_hash_make = kh_init(unique68);
    int added;
    kh_put(unique68, tab_hash_make, a.r.binary, &added);
    kh_put(unique68, tab_hash_make, b.r.binary, &added);
    fail_after68 = fault;
    void *result = conjunction(&a, &b);
    fail_after68 = -1;
    if (result) { assert(count_positions(*(robdd *)result,1) == 128); destroy(result); }
    and_clear68(); release(a); release(b);
    assert(live_nodes68 == 0 && created_and_cache == 0 && kh_size(tab_hash_make) == 0);
  }
  allocation_failed68 = 0;
  a = make(8, true, false);
  b = make(9, a, false);
  for (int fault = 0; fault < 80; ++fault) {
    int indices[] = {8};
    fail_after68 = fault;
    void *result = remove_variables_native(&b, indices, 1);
    fail_after68 = -1;
    if (result) { assert(count_positions(*(robdd *)result,1) == 512); destroy(result); }
    and_clear68();
    assert(live_nodes68 == 2 && created_and_cache == 0);
  }
  for (int fault = 0; fault < 50; ++fault) {
    int from[] = {8}, to[] = {7}, *support = NULL;
    size_t support_count = 0;
    void *result = NULL;
    fail_after68 = fault;
    int status = rename_variables_native(&b, from, to, 1, &result, &support, &support_count);
    fail_after68 = -1;
    if (!status) {
      assert(count_positions(*(robdd *)result,1) == 256);
      destroy(result); free(support);
    }
    assert(live_nodes68 == 2);
    fail_after68 = fault;
    assert(count_positions(b,1) == 256);
    fail_after68 = -1;
  }
  allocation_failed68 = 0;
  uint64_t saved = global_uid;
  global_uid = (uint64_t)UINT32_MAX + 1;
  robdd failed = make(10, b, false);
  assert(allocation_failed68 && failed.i == table && live_nodes68 == 2);
  global_uid = saved; allocation_failed68 = 0;
  release(a); release(b);
  assert(live_nodes68 == 0);
  kh_destroy(unique68, tab_hash_make); tab_hash_make = NULL;
}

#ifdef C68_STANDALONE
int main(void) { test_cache68(); return 0; }
#else
#include <caml/mlvalues.h>
#include <caml/memory.h>
#ifdef B68_NOALLOC
CAMLprim value caml_test_c68_noalloc_cache(value unit)
#else
CAMLprim value caml_test_c68_cache(value unit)
#endif
{ CAMLparam1(unit); test_cache68(); CAMLreturn(Val_unit); }
#endif
