/* Standalone as well as OCaml-driven, with deterministic native allocation faults. */
#include <stdlib.h>
#include <assert.h>
#include <stdint.h>
static long fail_after68 = -1;
static int fail_alloc68(void) {
  if (fail_after68 == -2)
    return 1;
  if (fail_after68 < 0)
    return 0;
  if (fail_after68-- == 0) {
    fail_after68 = -1;
    return 1;
  }
  return 0;
}
static void *probe_malloc68(size_t n) {
  return fail_alloc68() ? NULL : malloc(n);
}
static void *probe_calloc68(size_t n, size_t z) {
  return fail_alloc68() ? NULL : calloc(n, z);
}
static void *probe_realloc68(void *p, size_t n) {
  return fail_alloc68() ? NULL : realloc(p, n);
}
#define malloc probe_malloc68
#define calloc probe_calloc68
#define realloc probe_realloc68
/* Keep tiny deterministic generations for the historical ownership tests. */
static int fixed_cache_capacity68 = 1;
#define C68_CACHE_CAPACITY68(cache)                                                                \
  (fixed_cache_capacity68 && (cache)->limit ? (cache)->limit : result_cache_capacity68())
#include "c68/backend_68.c"
#undef malloc
#undef calloc
#undef realloc

static int evaluate68(robdd r, unsigned assignment) {
  if (r.i == table)
    return (r.r.table >> (assignment & 63)) & 1;
  robdd child = assignment & (1U << robdd_var(r.r.binary)) ? r.r.binary->true : r.r.binary->false;
  return evaluate68(child, assignment) ^ !!r.not ;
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
  for (int i = 0; i < 256; ++i)
    wide[i] = 255 - i;
  assert(backend->count(&a, wide, 256, &out) == COUNT_OK && out == 0);
  assert(backend->count(&true, wide, 256, &out) == COUNT_OK && out == 0);
  assert(backend->count(&false, NULL, 0, &out) == COUNT_OK && out == 0);
  assert(backend->count(&true, NULL, 0, &out) == COUNT_OK && out == 1);
  release(a);
  release(x);
  assert(live_nodes68 == 0);
}

static void test_and_exists68(void) {
  and_exists_cache68.limit = 1;
  robdd x = make(6, robdd_of_table(UINT64_C(0x53a58b792a13eac0)),
                 robdd_of_table(UINT64_C(0x8ee177a5532c901b)));
  robdd a = make(7, not(x), robdd_of_table(UINT64_C(0x123456789abcdef0)));
  robdd b = make(7, robdd_of_table(UINT64_C(0xafa53a267ff080fe)), x);
  for (unsigned mask = 0; mask < 256; ++mask) {
    int vars[8], n = 0;
    for (int v = 0; v < 8; ++v)
      if (mask & (1u << v))
        vars[n++] = v;
    setcachevars_andexists(vars, n);
    robdd out = and_exists(a, b);
    for (unsigned assignment = 0; assignment < 256; ++assignment) {
      int expected = 0;
      unsigned bits = mask;
      do {
        unsigned candidate = (assignment & ~mask) | bits;
        expected |= evaluate68(a, candidate) & evaluate68(b, candidate);
        if (!bits)
          break;
        bits = (bits - 1) & mask;
      } while (!expected);
      assert(evaluate68(out, assignment) == expected);
    }
    release(out);
  }
  assert(and_exists_cache68.rotations > 0);
  int vars[] = {0};
  setcachevars_andexists(vars, 1);
  robdd out = and_exists(a, b);
  uint64_t changed = and_exists_vars_changes68;
  int duplicate[] = {0, 0};
  setcachevars_andexists(duplicate, 2);
  assert(changed == and_exists_vars_changes68);
  result_cache_insert68(&and_exists_cache68, and_key68(a, false), false);
  uint64_t promoted = and_exists_cache68.promotions;
  robdd same = and_exists(b, a);
  assert(robdd_eq(out, same) && and_exists_cache68.promotions == promoted + 1);
  release(same);
  khash_t(and68) *and_storage = and_new68;
  size_t and_size = and_new68 ? kh_size(and_new68) : 0;
  int other[] = {1};
  setcachevars_andexists(other, 1);
  assert(!and_exists_cache68.new_generation && !and_exists_cache68.old_generation);
  assert(and_new68 == and_storage && (!and_new68 || kh_size(and_new68) == and_size));
  assert(changed + 1 == and_exists_vars_changes68);
  /* The previous result is still an owned, valid root. */
  for (unsigned i = 0; i < 256; ++i)
    (void)evaluate68(out, i);
  release(out);
  robdd joined = and(a, b);
  void *expected_box = remove_variables_native(&joined, vars, 1);
  assert(expected_box);
  unsigned char expected_values[256];
  for (unsigned i = 0; i < 256; ++i)
    expected_values[i] = evaluate68(*(robdd *)expected_box, i);
  destroy(expected_box);
  release(joined);
  int failures = 0;
  for (int fault = 0; fault < 100; ++fault) {
    and_clear68();
    result_cache_clear68(&and_exists_cache68);
    result_cache_clear68(&polarity_flip_cache68);
    fail_after68 = fault;
    void *result = and_exists_native(&a, &b, vars, 1);
    fail_after68 = -1;
    if (result) {
      for (unsigned i = 0; i < 256; ++i)
        assert(evaluate68(*(robdd *)result, i) == expected_values[i]);
      destroy(result);
    } else
      ++failures;
    assert(created_and_cache == 0);
  }
  assert(failures >= 1); /* at least the result box */
#ifndef NOMALLOC
  /* One-shot native faults are retried after reclaiming old generations. */
#else
  /* A nonempty reserve does not call malloc for nodes. Force its refill. */
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  union robdd_s_list *saved_free = free_robdds;
  free_robdds = NULL;
  fail_after68 = 1; /* result box succeeds, reserve allocation fails */
  void *failed_refill = and_exists_native(&a, &b, vars, 1);
  fail_after68 = -1;
  assert(failed_refill && free_robdds && created_and_cache == 0);
  destroy(failed_refill);
  union robdd_s_list *tail = free_robdds;
  while (tail->next)
    tail = tail->next;
  tail->next = saved_free;
#endif
  allocation_failed68 = 0;
  release(a);
  release(b);
  release(x);
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  assert(live_nodes68 == 0);

  /* Address reuse under NOMALLOC while cache keys outlive their operands. */
  for (int i = 1; i < 300; ++i) {
    a = make(6, robdd_of_table((uint64_t)i << 1), false);
    b = make(7, true, false);
    setcachevars_andexists(vars, 1);
    out = and_exists(a, b);
    robdd combined = and(a, b);
    expected_box = remove_variables_native(&combined, vars, 1);
    assert(expected_box && robdd_eq(out, *(robdd *)expected_box));
    release(out);
    destroy(expected_box);
    release(combined);
    release(a);
    release(b);
  }
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  assert(live_nodes68 == 0);
}

static void seed_old68(struct result_cache68 *cache, robdd result) {
  cache->limit = 1;
  result_cache_insert68(cache, and_key68(robdd_of_table(2), false), result);
  result_cache_insert68(cache, and_key68(robdd_of_table(4), false), false);
  assert(cache->old_generation);
}
static void test_polarity_flip68(void) {
  polarity_flip_cache68.limit = 1; /* force rotations during recursion */
  robdd x = make(6, robdd_of_table(UINT64_C(0x53a58b792a13eac0)),
                 robdd_of_table(UINT64_C(0x8ee177a5532c901b)));
  robdd a = make(7, not(x), robdd_of_table(UINT64_C(0x123456789abcdef0)));
  for (unsigned mask = 0; mask < 256; ++mask) {
    int vars[8], n = 0;
    for (int v = 0; v < 8; ++v)
      if (mask & (1u << v))
        vars[n++] = v;
    void *boxed = polarity_flip_native(&a, vars, n);
    assert(boxed);
    robdd out = *(robdd *)boxed;
    for (unsigned bits = 0; bits < 256; ++bits)
      assert(evaluate68(out, bits) == evaluate68(a, bits ^ mask));
    robdd negated = not(a);
    void *inverse = polarity_flip_native(&negated, vars, n);
    assert(inverse && robdd_eq(*(robdd *)inverse, not(out)));
    destroy(inverse);
    destroy(boxed);
  }
  int vars[] = {0, 6};
  polarity_flip_cache68.limit = 100;
  void *out = polarity_flip_native(&a, vars, 2);
  assert(out);
  uint64_t hits = polarity_flip_cache68.hits_new;
  int duplicate[] = {6, 0, 6};
  void *same = polarity_flip_native(&a, duplicate, 3);
  assert(same && robdd_eq(*(robdd *)same, *(robdd *)out));
  assert(polarity_flip_cache68.hits_new == hits + 1);
  destroy(same);
  for (int fault = 0; fault < 30; ++fault) {
    result_cache_clear68(&polarity_flip_cache68);
    fail_after68 = fault;
    same = polarity_flip_native(&a, vars, 2);
    fail_after68 = -1;
    if (same) {
      assert(robdd_eq(*(robdd *)same, *(robdd *)out));
      destroy(same);
    }
  }
  result_cache_clear68(&polarity_flip_cache68);
  for (unsigned bits = 0; bits < 256; ++bits)
    assert(evaluate68(*(robdd *)out, bits) == evaluate68(a, bits ^ 65));
  destroy(out);
  release(a);
  release(x);
  assert(live_nodes68 == 0);
}

static void test_memory68(void) {
  size_t parsed;
  assert(memory_parse68("50Go", &parsed) && parsed == UINT64_C(50000000000));
  assert(memory_parse68("1MiB", &parsed) && parsed == 1048576);
  const char *bad[] = {"",
                       "0",
                       "-1",
                       "+1",
                       " 1",
                       "1 ",
                       "1.5Go",
                       "1GBx",
                       "18446744073709551616",
                       "18446744073709551615Go"};
  for (size_t i = 0; i < sizeof(bad) / sizeof(*bad); ++i) {
    assert(!memory_parse68(bad[i], &parsed));
    setenv("ROBDD_C68_MEMORY_LIMIT", bad[i], 1);
    memory_configured68 = 0;
    assert(!and_configure68() && !and_exists_configure68());
  }
  setenv("ROBDD_C68_MEMORY_LIMIT", "50Go", 1);
  memory_configured68 = 0;
  assert(and_configure68() && memory_limit68 == UINT64_C(50000000000));
  unsetenv("ROBDD_C68_MEMORY_LIMIT");
  memory_configured68 = 0;
  size_t available = memory_available68();
  assert(and_configure68() && memory_limit68 > 0);
  /* Availability can move between reads, but the default remains bounded. */
  assert(memory_limit68 <= available);
  size_t saved_limit = memory_limit68;
  memory_limit68 = memory_used68 + 8 * 65536;
  size_t capacity = result_cache_capacity68();
  assert(capacity > 0);
  size_t buckets = 4;
  while ((size_t)(buckets * __ac_HASH_UPPER + 0.5) < capacity)
    buckets *= 2;
  assert(sizeof(khash_t(and68)) + 4 * sizeof(union memory_header68) +
             buckets * (sizeof(struct and_key68) + sizeof(robdd)) +
             __ac_fsize(buckets) * sizeof(khint32_t) <=
         65536);
  memory_limit68 = saved_limit;
  /* Exercise actual adaptive insertions, including repeated table growth. */
  fixed_cache_capacity68 = 0;
  memory_limit68 = memory_used68 + 1024 * 1024;
  size_t initial_capacity = result_cache_capacity68();
  for (unsigned i = 1; i <= 5000; ++i) {
    result_cache_insert68(&and_cache68, and_key68(robdd_of_table(i), false), true);
    assert(memory_used68 <= memory_limit68);
  }
  assert(and_new68 && and_new68->n_buckets > 4);
  assert(and_cache68.limit <= initial_capacity);
  assert(and_cache68.rotations > 0);
  and_clear68();
  memory_limit68 = saved_limit;
  fixed_cache_capacity68 = 1;

  robdd root = make(8, true, false);
  seed_old68(&and_cache68, root);
  seed_old68(&and_exists_cache68, root);
  seed_old68(&polarity_flip_cache68, root);
  memory_limit68 = memory_used68;
  void *p = memory_malloc68(1); /* exceeds budget, clears both old generations */
  assert(p && !and_old68 && !and_exists_cache68.old_generation &&
         !polarity_flip_cache68.old_generation);
  assert(memory_used68 <= memory_limit68 && evaluate68(root, 256));
  memory_free68(p);
  /* Persistent pressure: optional cache allocation is skipped. */
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  memory_limit68 = memory_used68;
  result_cache_insert68(&and_cache68, and_key68(root, false), root);
  assert(!and_new68 && !allocation_failed68);
  /* A required unique-table expansion cannot publish a noninterned node. */
  assert(kh_resize(unique68, tab_hash_make, 65536) == -1);
  assert(memory_used68 <= memory_limit68 && evaluate68(root, 256));
  memory_limit68 = saved_limit;

  /* Fault each khash growth allocation (flags, keys, values). Reclaiming
     either cache must also release the other cache's old generation. */
  for (int fault = 0; fault < 3; ++fault) {
    and_clear68();
    result_cache_clear68(&and_exists_cache68);
    result_cache_clear68(&polarity_flip_cache68);
    seed_old68(&and_cache68, root);
    seed_old68(&and_exists_cache68, root);
    seed_old68(&polarity_flip_cache68, root);
    fail_after68 = fault;
    assert(kh_resize(and68, and_new68, 64) == 0);
    fail_after68 = -1;
    assert(!and_old68 && !and_exists_cache68.old_generation &&
           !polarity_flip_cache68.old_generation);
    assert(kh_size(and_new68) == 1 && evaluate68(root, 256));
    assert(memory_used68 <= memory_limit68);
  }
  seed_old68(&and_cache68, root);
  seed_old68(&and_exists_cache68, root);
  seed_old68(&polarity_flip_cache68, root);
  fail_after68 = 0;
  assert(kh_resize(unique68, tab_hash_make, 128) == 0);
  assert(!and_old68 && !and_exists_cache68.old_generation && !polarity_flip_cache68.old_generation);
  assert(kh_get(unique68, tab_hash_make, root.r.binary) != kh_end(tab_hash_make));
  fail_after68 = -2;
  size_t before = memory_used68;
  assert(kh_resize(and68, and_new68, 256) == -1);
  assert(memory_used68 == before && kh_size(and_new68) == 1);
  fail_after68 = -1;

  seed_old68(&and_cache68, root);
  seed_old68(&and_exists_cache68, root);
  seed_old68(&polarity_flip_cache68, root);
  fail_after68 = 0;
  p = memory_malloc68(10); /* actual allocator fault, retry succeeds */
  assert(p && !and_old68 && !and_exists_cache68.old_generation &&
         !polarity_flip_cache68.old_generation);
  memory_free68(p);
  fail_after68 = -2;
  p = memory_malloc68(10);
  assert(!p);
  void *failed = node(9, &root, &false);
  assert(!failed);
  fail_after68 = -1;
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);

#ifdef NOMALLOC
  /* An empty free list is refilled by releasing cache-owned nodes, even
     when the reserve itself cannot grow under the budget. */
  robdd cached = make(9, root, false);
  struct robdd_s *address = cached.r.binary;
  seed_old68(&and_cache68, cached);
  release(cached);
  union robdd_s_list *saved_free = free_robdds;
  free_robdds = NULL;
  memory_limit68 = memory_used68;
  struct robdd_s *reused = malloc_robdd_s();
  assert(reused == address && !and_old68);
  free_robdd_s(reused);
  free_robdds->next = saved_free;
  saved_free = free_robdds;
  free_robdds = NULL;
  allocation_failed68 = 0;
  failed = node(10, &root, &false);
  assert(!failed && allocation_failed68 && !free_robdds);
  free_robdds = saved_free;
#else
  robdd cached = make(9, root, false);
  seed_old68(&and_cache68, cached);
  seed_old68(&and_exists_cache68, cached);
  release(cached);
  memory_limit68 = memory_used68;
  void *recovered = node(10, &root, &false);
  assert(recovered && !and_old68 && !and_exists_cache68.old_generation &&
         !polarity_flip_cache68.old_generation);
  assert(memory_used68 <= memory_limit68 && evaluate68(root, 256));
  destroy(recovered);
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  memory_limit68 = memory_used68;
  allocation_failed68 = 0;
  failed = node(10, &root, &false);
  assert(!failed && allocation_failed68);
#endif
  allocation_failed68 = 0;
  memory_limit68 = saved_limit;
  size_t before_release = memory_used68;
  release(root);
#ifdef NOMALLOC
  assert(memory_used68 == before_release); /* reserve remains allocated */
#else
  assert(memory_used68 == before_release - sizeof(struct robdd_s));
#endif
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
  assert(live_nodes68 == 0);
  kh_destroy(unique68, tab_hash_make);
  tab_hash_make = NULL;
#ifndef NOMALLOC
  assert(memory_used68 == 0);
#endif
}

static void test_cache68(void) {
  init_terminals();
  test_memory68();
  test_polarity_flip68();
  and_limit68 = 2;
  test_native_count68();
  test_and_exists68();
  for (int fault = 0; fault < 8; ++fault) {
    allocation_failed68 = 0;
    fail_after68 = fault;
    void *result = node(6, &true, &false);
    fail_after68 = -1;
    if (result)
      destroy(result);
    assert(live_nodes68 == 0);
    kh_destroy(unique68, tab_hash_make);
    tab_hash_make = NULL;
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
    release(same);
    release(opposite);
  }
  assert(kh_size(tab_hash_make) == 2048);
  for (int i = 0; i < 2048; ++i)
    release(roots[i]);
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
  assert(kh_get(and68, and_old68, and_key68(a, b)) == kh_end(and_old68));
  assert(kh_size(and_new68) == 2 && kh_size(and_old68) == 1);
  release(ba);
  release(ab);
  release(ac);
  release(bc);
  and_clear68();
  release(a);
  release(b);
  release(c);
  assert(live_nodes68 == 0);

  /* One-entry generations rotate while both recursive results remain live. */
  and_limit68 = 1;
  a = true;
  b = true;
  for (int i = 6; i < 60; ++i) {
    robdd next = make(i, i % 2 ? true : a, i % 2 ? a : false);
    release(a);
    a = next;
    next = make(i, i % 3 ? b : true, i % 3 ? false : b);
    release(b);
    b = next;
  }
  ab = and(a, b);
  ba = and(b, a);
  assert(robdd_eq(ab, ba));
  and_clear68();
  assert(count_positions(ab, 1) == count_positions(ba, 1));
  release(ab);
  release(ba);
  release(a);
  release(b);
  assert(created_and_cache == 0 && live_nodes68 == 0);

  /* Exhaustive truth oracle for complemented binary/table pairs and OR. */
  for (int limit = 1; limit <= 3; ++limit) {
    and_limit68 = limit;
    a = make(6, robdd_of_table(UINT64_C(0x53a58b792a13eac0)),
             robdd_of_table(UINT64_C(0x8ee177a5532c901b)));
    b = make(7, not(a), robdd_of_table(UINT64_C(0x0f0f37a2ae53ff00)));
    for (int signs = 0; signs < 4; ++signs) {
      robdd x = signs & 1 ? not(a) : a, y = signs & 2 ? not(b) : b;
      ab = and(x, y);
      ba = or (x, y);
      robdd args[] = {x, y, robdd_of_table(UINT64_C(0xfafafafafafafafa))};
      robdd many = multi_and(args, 3);
      for (unsigned assignment = 0; assignment < 256; ++assignment) {
        int av = evaluate68(x, assignment), bv = evaluate68(y, assignment);
        assert(evaluate68(ab, assignment) == (av & bv));
        assert(evaluate68(ba, assignment) == (av | bv));
        assert(evaluate68(many, assignment) ==
               (av & bv & ((UINT64_C(0xfa) >> (assignment & 7)) & 1)));
      }
      release(ab);
      release(ba);
      release(many);
    }
    release(a);
    release(b);
    and_clear68();
    assert(live_nodes68 == 0);
  }

  /* Promotion from a full new generation can destroy old storage immediately. */
  and_limit68 = 1;
  a = make(6, robdd_of_table(42), false);
  b = make(7, true, false);
  c = make(8, true, false);
  ab = and(a, b);
  release(ab);
  ac = and(a, c);
  release(ac); /* ab is now owned only by old */
  uint64_t rotated = rotations68;
  ab = and(b, a); /* promote while new is full */
  assert(rotations68 == rotated + 1 && evaluate68(ab, 255) == 0);
  assert(kh_size(and_new68) == 1 && kh_size(and_old68) == 1);
  release(a);
  release(b);
  release(c);
  and_clear68();
  assert(ab.i == binary);
  release(ab);
  assert(live_nodes68 == 0);

  /* Recycled addresses must never resurrect stale operand keys. */
  for (int i = 1; i < 400; ++i) {
    a = make(6, robdd_of_table((uint64_t)i << 1), false);
    b = make(7, true, false);
    ab = and(a, b);
    assert(ab.i == binary && robdd_eq(ab.r.binary->true, a));
    release(ab);
    release(a);
    release(b);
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
    if (result) {
      assert(count_positions(*(robdd *)result, 1) == 128);
      destroy(result);
    }
    and_clear68();
    release(a);
    release(b);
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
    if (result) {
      assert(count_positions(*(robdd *)result, 1) == 512);
      destroy(result);
    }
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
      assert(count_positions(*(robdd *)result, 1) == 256);
      destroy(result);
      free(support);
    }
    assert(live_nodes68 == 2);
    fail_after68 = fault;
    assert(count_positions(b, 1) == 256);
    fail_after68 = -1;
  }
  allocation_failed68 = 0;
  uint64_t saved = global_uid;
  global_uid = (uint64_t)UINT32_MAX + 1;
  robdd failed = make(10, b, false);
  assert(allocation_failed68 && failed.i == table && live_nodes68 == 2);
  global_uid = saved;
  allocation_failed68 = 0;
  release(a);
  release(b);
  assert(live_nodes68 == 0);
  kh_destroy(unique68, tab_hash_make);
  tab_hash_make = NULL;
}

#ifdef C68_STANDALONE
int main(void) {
  test_cache68();
  return 0;
}
#else
#include <caml/mlvalues.h>
#include <caml/memory.h>
#ifdef B68_NOALLOC
CAMLprim value caml_test_c68_noalloc_cache(value unit)
#else
CAMLprim value caml_test_c68_cache(value unit)
#endif
{
  CAMLparam1(unit);
  test_cache68();
  CAMLreturn(Val_unit);
}
#endif
