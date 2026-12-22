#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
/* Also executable without OCaml: cc -pthread -std=gnu11 -O1 -g
   -DC68MT_STANDALONE -Ilib/robdd/c test/c/c68mt_probe.c -o /tmp/c68mt */
#include <errno.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
static int mt_fail_affinity_after = -1, mt_fail_getaffinity, mt_grow_affinity_mask;
static unsigned mt_getaffinity_calls;
static int mt_probe_setaffinity(pthread_t thread, size_t bytes, const cpu_set_t *mask) {
  if (mt_fail_affinity_after >= 0 && mt_fail_affinity_after-- == 0)
    return EINVAL;
  return pthread_setaffinity_np(thread, bytes, mask);
}
static int mt_probe_attr_affinity(pthread_attr_t *attr, size_t bytes, const cpu_set_t *mask) {
  if (mt_fail_affinity_after >= 0 && mt_fail_affinity_after-- == 0)
    return EINVAL;
  return pthread_attr_setaffinity_np(attr, bytes, mask);
}
static int mt_probe_getaffinity(pid_t pid, size_t bytes, cpu_set_t *mask) {
  ++mt_getaffinity_calls;
  if (mt_fail_getaffinity) {
    errno = EPERM;
    return -1;
  }
  if (mt_grow_affinity_mask) {
    mt_grow_affinity_mask = 0;
    errno = EINVAL;
    return -1;
  }
  return sched_getaffinity(pid, bytes, mask);
}
static int mt_fail_thread_after = -1;
static _Atomic long mt_fail_alloc_after = -1;
static int mt_fail_alloc_persistent;
static _Thread_local uint64_t mt_probe_malloc_calls, mt_probe_calloc_calls;
static int mt_fail_mutex_after = -1;
static int mt_fail_cond_after = -1;
static int mt_probe_allocation_fails(void) {
  long left = atomic_load(&mt_fail_alloc_after);
  for (;;) {
    if (left < 0)
      return left == -2;
    long next = left ? left - 1 : mt_fail_alloc_persistent ? 0 : -1;
    if (atomic_compare_exchange_weak(&mt_fail_alloc_after, &left, next))
      return left == 0;
  }
}
static void *mt_probe_malloc(size_t size) {
  ++mt_probe_malloc_calls;
  if (mt_probe_allocation_fails())
    return NULL;
  return malloc(size);
}
static void *mt_probe_calloc(size_t n, size_t size) {
  ++mt_probe_calloc_calls;
  if (mt_probe_allocation_fails())
    return NULL;
  return calloc(n, size);
}
static int mt_probe_thread(pthread_t *t, const pthread_attr_t *a, void *(*fn)(void *), void *arg) {
  if (mt_fail_thread_after >= 0 && mt_fail_thread_after-- == 0)
    return EAGAIN;
  return pthread_create(t, a, fn, arg);
}
static int mt_probe_mutex_init(pthread_mutex_t *mutex, const pthread_mutexattr_t *attr) {
  if (mt_fail_mutex_after >= 0 && mt_fail_mutex_after-- == 0)
    return ENOMEM;
  return pthread_mutex_init(mutex, attr);
}
static int mt_probe_cond_init(pthread_cond_t *condition, const pthread_condattr_t *attr) {
  if (mt_fail_cond_after >= 0 && mt_fail_cond_after-- == 0)
    return ENOMEM;
  return pthread_cond_init(condition, attr);
}
static _Thread_local unsigned mt_probe_world_broadcasts;
static _Thread_local unsigned mt_probe_pool_broadcasts, mt_probe_pool_signals;
static _Thread_local uint64_t mt_probe_pool_targets;
static _Atomic unsigned mt_probe_world_locks[1025];
static int mt_probe_mutex_lock(pthread_mutex_t *mutex);
#define pthread_mutex_lock mt_probe_mutex_lock
static int mt_probe_cond_broadcast(pthread_cond_t *condition);
#define pthread_cond_broadcast mt_probe_cond_broadcast
static int mt_probe_cond_signal(pthread_cond_t *condition);
#define pthread_cond_signal mt_probe_cond_signal
#define pthread_cond_init mt_probe_cond_init
#define pthread_setaffinity_np mt_probe_setaffinity
#define pthread_attr_setaffinity_np mt_probe_attr_affinity
#define sched_getaffinity mt_probe_getaffinity
#define pthread_mutex_init mt_probe_mutex_init
#define calloc mt_probe_calloc
#define malloc mt_probe_malloc
#define pthread_create mt_probe_thread
#include "c68mt/backend_68mt.c"
#undef calloc
#undef malloc
#undef pthread_create
#undef pthread_mutex_init
#undef pthread_setaffinity_np
#undef pthread_attr_setaffinity_np
#undef sched_getaffinity
#undef pthread_mutex_lock
#undef pthread_cond_broadcast
#undef pthread_cond_signal
#undef pthread_cond_init
static int mt_probe_mutex_lock(pthread_mutex_t *mutex) {
  if (mutex == &mt.world_lock && mt_worker_id)
    atomic_fetch_add(&mt_probe_world_locks[mt_worker_id], 1);
  return pthread_mutex_lock(mutex);
}
static int mt_probe_cond_broadcast(pthread_cond_t *condition) {
  if (condition == &mt.world_cond)
    ++mt_probe_world_broadcasts;
  for (unsigned i = 0; i < mt.worker_wakes_ready; i++)
    if (condition == &mt.worker_wakes[i].condition)
      ++mt_probe_pool_broadcasts;
  return pthread_cond_broadcast(condition);
}
static int mt_probe_cond_signal(pthread_cond_t *condition) {
  for (unsigned i = 0; i < mt.worker_wakes_ready; i++)
    if (condition == &mt.worker_wakes[i].condition) {
      ++mt_probe_pool_signals;
      if (i < 64)
        mt_probe_pool_targets |= UINT64_C(1) << i;
    }
  return pthread_cond_signal(condition);
}

_Static_assert(MT_PARALLEL_THRESHOLD >= 7 && MT_PARALLEL_THRESHOLD < 61,
               "64-bit test assignment domain");
static int evaluate_mt_body(mt_bdd a, uint64_t bits) {
  if (a.i == table)
    return (a.r.table >> (bits & 63)) & 1;
  mt_bdd child = (bits & (UINT64_C(1) << robdd_var(a.r.binary))) ? robdd_high(a.r.binary)
                                                                 : robdd_low(a.r.binary);
  return evaluate_mt_body(child, bits) ^ a.not ;
}
static int evaluate_mt(mt_bdd a, uint64_t bits) {
  /* Raw traversals participate in stop-the-world, like the native backend
     callbacks; root retention alone does not park a reader during marking. */
  mt_enter();
  int out = evaluate_mt_body(a, bits);
  mt_leave();
  return out;
}
static mt_bdd build_mt(unsigned depth, unsigned seed) {
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd layer[16], next[16];
  for (unsigned i = 0; i < 16; i++)
    layer[i] = mt_table(mt_mix(seed + i));
  for (unsigned v = 6; v < depth; v++) {
    for (unsigned i = 0; i < 16; i++)
      next[i] = mt_make(v, layer[(i * 5 + v) % 16], mt_not(layer[(i * 3 + 1) % 16]), &ctx);
    for (unsigned i = 0; i < 16; i++) {
      mt_unpin(layer[i]);
      layer[i] = next[i];
    }
  }
  mt_bdd out = layer[0];
  for (unsigned i = 1; i < 16; i++)
    mt_unpin(layer[i]);
  assert(!atomic_load(&ctx.failed));
  return out;
}
/* Reproduce a full temporary hash at a budget where flags fit but the larger
   key array does not. Recovery must evict old result-cache generations. */
static void test_transform_hash_pressure_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct key_set seen = {0};
  uint64_t id = 1;
  do {
    struct transform_key key = {.identity = id++};
    assert(key_set_insert(&seen, key) == 1);
  } while (seen.h->n_buckets < 1024 || seen.h->size < seen.h->upper_bound);
  for (unsigned op = 0; op < 2; op++) {
    struct mt_generation old = {.slots = mt_alloc(4096 * sizeof(struct mt_entry)), .cap = 4096};
    struct mt_generation recent = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
    assert(old.slots && recent.slots);
    struct mt_key key = {.a = 11, .b = 13, .op = op};
    mt_gen_add(&old, &key, 0, mt_table(7));
    mt_gen_add(&recent, &key, 0, mt_table(9 + op));
    mt_cache_set_old(&mt.shards[0].cache[op], old);
    mt.shards[0].cache[op].recent = recent;
  }
  pthread_mutex_lock(&mt.memory_lock);
  size_t saved = mt.limit;
  mt.limit = mt.used + 8192;
  pthread_mutex_unlock(&mt.memory_lock);
  uint64_t purges = mt.purges_old, collections = mt.collections;
  uint64_t mallocs = mt_probe_malloc_calls, callocs = mt_probe_calloc_calls;
  struct transform_key key = {.identity = id++};
  assert(key_set_insert(&seen, key) == 1);
  assert(seen.h->n_buckets == 2048 && mt.purges_old > purges && mt.collections == collections);
  /* The flags initialize themselves and keys are copied. Neither buffer
     needs a calloc of its complete capacity before that work. */
  assert(mt_probe_calloc_calls == callocs && mt_probe_malloc_calls >= mallocs + 2);
  assert(mt.used <= mt.limit);
  for (unsigned op = 0; op < 2; op++) {
    struct mt_cache *cache = &mt.shards[0].cache[op];
    assert(!cache->old.slots && cache->recent.cap == 16 && cache->recent.count == 1);
    struct mt_key retained = {.a = 11, .b = 13, .op = op};
    mt_bdd out;
    assert(mt_cache_find_hashed(&retained, 0, &out) && mt_eq(out, mt_table(9 + op)));
  }
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  kh_destroy(seen68, seen.h);
  mt_leave();
  backend_68mt_collect();

  /* If both recovery stages fail, preserve the existing hash and latch the
     failure. A hundred more insertions must perform no allocation or GC. */
  for (unsigned memo = 0; memo < 2; memo++) {
    mt_enter();
    struct transform_context ctx = {0};
    id = 1;
    for (;;) {
      struct transform_key item = {.identity = id++};
      if (memo)
        assert(memo_insert(&ctx.memo, item, mt_table(0x123)));
      else
        assert(key_set_insert(&ctx.seen, item) == 1);
      unsigned cap = memo ? ctx.memo.h->n_buckets : ctx.seen.h->n_buckets;
      unsigned size = memo ? ctx.memo.h->size : ctx.seen.h->size;
      unsigned bound = memo ? ctx.memo.h->upper_bound : ctx.seen.h->upper_bound;
      if (cap == 1024 && size == bound)
        break;
    }
    pthread_mutex_lock(&mt.memory_lock);
    saved = mt.limit;
    mt.limit = mt.used + 8192;
    pthread_mutex_unlock(&mt.memory_lock);
    struct transform_key item = {.identity = id++};
    if (memo)
      assert(!memo_insert(&ctx.memo, item, mt_table(7)));
    else
      assert(key_set_insert(&ctx.seen, item) < 0);
    uint64_t refused = mt.refused;
    purges = mt.purges_old;
    collections = mt.collections;
    for (unsigned i = 0; i < 100; i++) {
      item.identity = id++;
      if (memo)
        assert(!memo_insert(&ctx.memo, item, mt_table(7)));
      else
        assert(key_set_insert(&ctx.seen, item) < 0);
    }
    assert(mt.refused == refused && mt.purges_old == purges && mt.collections == collections);
    item.identity = 1;
    if (memo) {
      mt_bdd out;
      assert(memo_find(&ctx.memo, item, &out) && mt_eq(out, mt_table(0x123)));
    } else
      assert(kh_get(seen68, ctx.seen.h, item) != kh_end(ctx.seen.h));
    assert(mt.used <= mt.limit);
    pthread_mutex_lock(&mt.memory_lock);
    mt.limit = saved;
    pthread_mutex_unlock(&mt.memory_lock);
    transform_context_clear(&ctx);
    mt_leave();
    backend_68mt_collect();
  }
}
static void test_transforms_mt(void) {
  assert(backend_68mt.rename_variables && backend_68mt.remove_variables &&
         backend_68mt.free_support);
  mt_bdd constant = mt_table(UINT64_MAX);
  int constant_from[] = {6}, constant_to[] = {7};
  void *constant_out = NULL;
  int *constant_support = NULL;
  size_t constant_count = 1;
  assert(!mt_rename_native(&constant, constant_from, constant_to, 1, &constant_out,
                           &constant_support, &constant_count));
  assert(constant_out && mt_eq(*(mt_bdd *)constant_out, constant) && !constant_count);
  mt_destroy(constant_out);
  mt_free_support(constant_support);
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd x = mt_make(6, mt_table(UINT64_C(0x53a58b792a13eac0)),
                     mt_table(UINT64_C(0x8ee177a5532c901b)), &ctx);
  mt_bdd a = mt_make(7, mt_not(x), mt_table(UINT64_C(0x123456789abcdef0)), &ctx);
  assert(!atomic_load(&ctx.failed));
  mt_leave();
  int vars[] = {0, 6}, from[] = {6, 7}, to[] = {7, 8};
  unsigned char expected[256], original[256];
  for (unsigned bits = 0; bits < 256; bits++) {
    original[bits] = evaluate_mt(a, bits);
    expected[bits] = 0;
    for (unsigned choice = 0; choice < 4; choice++) {
      unsigned assignment = (bits & ~65u) | (choice & 1) | ((choice >> 1) << 6);
      expected[bits] |= evaluate_mt(a, assignment);
    }
  }
  for (int persistent = 0; persistent < 2; persistent++)
    for (int fault = 0; fault < 30; fault++) {
      mt_fail_alloc_persistent = persistent;
      mt_fail_alloc_after = fault;
      void *removed = mt_remove_native(&a, vars, 2);
      mt_fail_alloc_after = -1;
      if (removed) {
        for (unsigned bits = 0; bits < 256; bits++)
          assert(evaluate_mt(*(mt_bdd *)removed, bits) == expected[bits]);
        mt_destroy(removed);
      }
      void *renamed = NULL;
      int *support = NULL;
      size_t count = 0;
      mt_fail_alloc_after = fault;
      int status = mt_rename_native(&a, from, to, 2, &renamed, &support, &count);
      mt_fail_alloc_after = -1;
      assert(status == 0 || status == 1);
      if (!status) {
        assert(count == 8);
        for (unsigned i = 0; i < 8; i++)
          assert(support[i] == (int)i);
        for (unsigned bits = 0; bits < 256; bits++) {
          unsigned assignment = (bits & 63) | ((bits & 64) << 1) | ((bits & 128) << 1);
          assert(evaluate_mt(*(mt_bdd *)renamed, assignment) == evaluate_mt(a, bits));
        }
        backend_68mt.free_support(support);
        mt_destroy(renamed);
      } else
        assert(!renamed && !support && !count);
      for (unsigned bits = 0; bits < 256; bits++)
        assert(evaluate_mt(a, bits) == original[bits]);
    }
  mt_fail_alloc_persistent = 0;
  mt_bdd negated = mt_not(a);
  void *removed = mt_remove_native(&negated, vars, 2);
  assert(removed);
  for (unsigned bits = 0; bits < 256; bits++) {
    int expected_negated = 0;
    for (unsigned choice = 0; choice < 4; choice++)
      expected_negated |= evaluate_mt(negated, (bits & ~65u) | (choice & 1) | ((choice >> 1) << 6));
    assert(evaluate_mt(*(mt_bdd *)removed, bits) == expected_negated);
  }
  mt_destroy(removed);
  void *renamed = NULL;
  int *support = NULL;
  size_t count = 0;
  int invalid_to[] = {5, 8}, reverse[] = {8, 7}, out_of_range[] = {7, 65536};
  assert(mt_rename_native(&a, from, invalid_to, 2, &renamed, &support, &count) == 2);
  assert(mt_rename_native(&a, from, reverse, 2, &renamed, &support, &count) == 2);
  assert(mt_rename_native(&a, from, out_of_range, 2, &renamed, &support, &count) == 2);
  int absent_from[] = {200}, absent_to[] = {0};
  assert(!mt_rename_native(&a, absent_from, absent_to, 1, &renamed, &support, &count));
  assert(mt_eq(a, *(mt_bdd *)renamed));
  mt_destroy(renamed);
  mt_free_support(support);
  /* Both directions across the truth-table / binary-node boundary. */
  mt_enter();
  mt_bdd literal = mt_make(6, mt_table(UINT64_MAX), mt_table(0), &ctx);
  mt_leave();
  int six[] = {6}, five[] = {5};
  assert(!mt_rename_native(&literal, six, five, 1, &renamed, &support, &count));
  assert(((mt_bdd *)renamed)->i == table && count == 1 && support[0] == 6);
  mt_destroy(renamed);
  mt_free_support(support);
  mt_bdd table_literal = mt_table(UINT64_C(0xffffffff00000000));
  assert(!mt_rename_native(&table_literal, five, six, 1, &renamed, &support, &count));
  assert(((mt_bdd *)renamed)->i == binary && count == 1 && support[0] == 5);
  assert(mt_eq(*(mt_bdd *)renamed, literal));
  mt_destroy(renamed);
  mt_free_support(support);
  mt_fail_alloc_after = -2;
  assert(!mt_remove_native(&a, vars, 2));
  assert(mt_rename_native(&a, from, to, 2, &renamed, &support, &count) == 1);
  assert(!renamed && !support && !count);
  mt_fail_alloc_after = -1;
  backend_68mt_collect();
  for (unsigned bits = 0; bits < 256; bits++)
    (void)evaluate_mt(a, bits);
  mt_enter();
  mt_unpin(literal);
  mt_unpin(a);
  mt_unpin(x);
  mt_leave();
  backend_68mt_collect();
}

static mt_bdd build_walk_mt(unsigned width, unsigned depth) {
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd *layer = malloc(width * sizeof(*layer)), *next = malloc(width * sizeof(*next));
  assert(layer && next);
  uint64_t seed = UINT64_C(0xdeadbeef);
  for (unsigned i = 0; i < width; i++)
    layer[i] = mt_table(mt_mix(seed + i));
  for (unsigned v = 6; v < depth; v++) {
    for (unsigned i = 0; i < width; i++) {
      seed = mt_mix(seed);
      unsigned a = seed % width;
      seed = mt_mix(seed);
      unsigned b = seed % width;
      next[i] = mt_make(v, layer[a], mt_not(layer[b]), &ctx);
    }
    for (unsigned i = 0; i < width; i++) {
      mt_unpin(layer[i]);
      layer[i] = next[i];
    }
  }
  mt_bdd out = layer[0];
  for (unsigned i = 1; i < width; i++)
    mt_unpin(layer[i]);
  free(layer);
  free(next);
  assert(!atomic_load(&ctx.failed));
  return out;
}
static void test_exact_count_mt(void) {
  backend_68mt_collect();
  mt_enter();
  mt_bdd root = build_mt(12, 17);
  mt_leave();
  int vars[13];
  for (unsigned i = 0; i < 13; i++)
    vars[i] = 12 - i;
  uintptr_t expected = 0, nodes = 0, physical = 0;
  char decimal[79], reference[79];
  assert(mt_count_native(&root, vars, 13, &expected) == COUNT_OK);
  snprintf(reference, sizeof(reference), "%llu", (unsigned long long)expected);
  assert(backend_68mt_count_nodes(&root, &physical) == COUNT_OK);
  mt_enter();
  size_t before = mt.used;
  mt_leave();
  for (unsigned i = 0; i < 5; i++) {
    assert(backend_68mt_count_exact(&root, vars, 13, decimal, &nodes) == COUNT_OK);
    assert(!strcmp(decimal, reference) && nodes == physical);
  }
  mt_enter();
  assert(mt.used == before);
  size_t saved = mt.limit;
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = 1;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  assert(backend_68mt_count_exact(&root, vars, 13, decimal, &nodes) == COUNT_OUT_OF_MEMORY);
  mt_bdd truth = mt_table(UINT64_MAX);
  assert(backend_68mt_count_exact(&truth, vars, 13, decimal, &nodes) == COUNT_OK);
  assert(!strcmp(decimal, "8192") && !nodes);
  mt_enter();
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  assert(backend_68mt_count_exact(&root, vars, 13, decimal, &nodes) == COUNT_OK);
  assert(!strcmp(decimal, reference));
  mt_enter();
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
}
static void test_count_memo_purge_mt(void) {
  backend_68mt_collect();
  mt_enter();
  assert(!mt.reclaimables);
  size_t saved = mt.limit;
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 16 * 1024 * 1024;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_recover(1);
  struct mt_context contexts[2];
  struct mt_walk_job jobs[2] = {0};
  for (unsigned j = 0; j < 2; j++) {
    mt_context_init(&contexts[j], NULL, 0);
    jobs[j].ctx = &contexts[j];
    jobs[j].mode = MT_WALK_COUNT;
    assert(mt_walk_cache_init(&jobs[j], MT_WALK_COUNT));
    jobs[j].cache.serial = 1;
    for (unsigned i = 1; i <= 65536; i++)
      assert(mt_walk_put(&jobs[j], i, 0, i * 7 + j, 0) >= 0);
  }
  size_t before = mt.used;
  uint64_t value;
  unsigned tags;
  mt_recover(0);
  for (unsigned j = 0; j < 2; j++)
    assert(mt_walk_get(&jobs[j], 777, 0, &value, &tags) && value == 777 * 7 + j);
  /* Even with no old generation, an admission failure in another operation
     must reclaim both active count memos as well as the recent caches. */
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 4096;
  pthread_mutex_unlock(&mt.memory_lock);
  uint64_t collections = mt.collections;
  struct mt_key trigger = {.a = 123, .b = 456, .op = 0};
  mt_cache_insert_hashed(&trigger, 0, mt_table(7));
  assert(mt.collections == collections + 1 && mt.used < before);
  mt_bdd found;
  assert(mt_cache_find_hashed(&trigger, 0, &found) && mt_eq(found, mt_table(7)));
  for (unsigned j = 0; j < 2; j++) {
    assert(!mt_walk_get(&jobs[j], 777, 0, &value, &tags));
    for (unsigned s = 0; s < mt.segments; s++)
      assert(!jobs[j].cache.count_shards[s].cap);
    assert(mt_walk_put(&jobs[j], 777, 0, 777 * 7 + j, 0) == 1);
    assert(mt_walk_get(&jobs[j], 777, 0, &value, &tags) && value == 777 * 7 + j);
  }
  mt_walk_cache_clear(&jobs[0].cache);
  assert(mt.reclaimables == &jobs[1].cache.reclaimable);
  mt_recover(1); /* the first memo has been unregistered and may be destroyed */
  mt_walk_cache_clear(&jobs[1].cache);
  assert(!mt.reclaimables);
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
}
static size_t node_count_reference_mt(mt_bdd value, unsigned char *seen) {
  if (value.i == table || seen[value.r.binary->uid])
    return 0;
  seen[value.r.binary->uid] = 1;
  return 1 + node_count_reference_mt(robdd_high(value.r.binary), seen) +
         node_count_reference_mt(robdd_low(value.r.binary), seen);
}
static size_t node_count_oracle_mt(mt_bdd value) {
  unsigned char *seen = calloc(mt.next_uid + 1, 1);
  assert(seen);
  size_t nodes = node_count_reference_mt(value, seen);
  free(seen);
  return nodes;
}
struct count_gc_mt {
  mt_bdd root;
  uint64_t expected;
  size_t nodes;
  pthread_barrier_t barrier;
};
static void *count_gc_client_mt(void *arg) {
  struct count_gc_mt *test = arg;
  int vars[40];
  for (unsigned i = 0; i < 40; i++)
    vars[i] = 39 - i;
  pthread_barrier_wait(&test->barrier);
  for (unsigned i = 0; i < 8; i++) {
    uintptr_t result;
    assert(mt_count_native(&test->root, vars, 40, &result) == COUNT_OK && result == test->expected);
    assert(backend_68mt_count_nodes(&test->root, &result) == COUNT_OK && result == test->nodes);
  }
  return NULL;
}
static void test_count_concurrent_gc_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct count_gc_mt test = {.root = build_walk_mt(128, 40)};
  test.nodes = node_count_oracle_mt(test.root);
  int vars[40];
  for (unsigned i = 0; i < 40; i++)
    vars[i] = 39 - i;
  assert(count_positions_domain68(test.root, vars, 40, &test.expected));
  mt_leave();
  pthread_t clients[3];
  assert(!pthread_barrier_init(&test.barrier, NULL, 4));
  for (unsigned i = 0; i < 3; i++)
    assert(!pthread_create(&clients[i], NULL, count_gc_client_mt, &test));
  pthread_barrier_wait(&test.barrier);
  for (unsigned i = 0; i < 32; i++) {
    backend_68mt_collect();
    sched_yield();
  }
  for (unsigned i = 0; i < 3; i++)
    assert(!pthread_join(clients[i], NULL));
  pthread_barrier_destroy(&test.barrier);
  mt_enter();
  assert(!mt.reclaimables);
  mt_unpin(test.root);
  mt_leave();
  backend_68mt_collect();
}
static void test_parallel_walks_mt(void) {
  backend_68mt_collect();
  mt_enter();
  mt_bdd root = build_walk_mt(256, 45), negated = mt_not(root);
  size_t expected_nodes = node_count_oracle_mt(root), memory_before = mt.used;
  assert(expected_nodes > 256);
  int vars[47];
  vars[0] = 300;
  vars[1] = 270;
  for (unsigned i = 0; i < 45; i++)
    vars[i + 2] = 44 - i;
  uint64_t reference, opposite;
  assert(count_positions_domain68(root, vars + 2, 45, &reference));
  assert(count_positions_domain68(negated, vars + 2, 45, &opposite));
  assert(reference + opposite == (UINT64_C(1) << 45));
  mt_leave();
  uintptr_t nodes;
  uint64_t node_tasks = atomic_load(&mt.tasks);
  assert(backend_68mt_count_nodes(&root, &nodes) == COUNT_OK && nodes == expected_nodes);
  if (mt.workers > 1)
    assert(atomic_load(&mt.tasks) > node_tasks + 1);
  assert(backend_68mt_count_nodes(&negated, &nodes) == COUNT_OK && nodes == expected_nodes);
  mt_enter();
  assert(mt.used == memory_before);
  mt_leave(); /* per-call memo is gone */
  mt_bdd node_leaf = mt_table(UINT64_C(0xaaaaaaaaaaaaaaaa));
  assert(backend_68mt_count_nodes(&node_leaf, &nodes) == COUNT_OK && nodes == 0);
  uint64_t tasks = atomic_load(&mt.tasks);
  uintptr_t count = 0;
  assert(mt_count_native(&root, vars + 2, 45, &count) == COUNT_OK && count == reference);
  if (mt.workers > 1)
    assert(atomic_load(&mt.tasks) > tasks + 1); /* recursive forks, not just a root job */
  assert(mt_count_native(&negated, vars + 2, 45, &count) == COUNT_OK && count == opposite);
  assert(mt_count_native(&root, vars, 47, &count) == COUNT_OK && count == reference * 4);
  assert(mt_count_native(&root, vars + 3, 44, &count) == COUNT_MISSING_VARIABLE);
  int overflow_domain[70];
  for (unsigned i = 0; i < 25; i++)
    overflow_domain[i] = 300 - i;
  for (unsigned i = 0; i < 45; i++)
    overflow_domain[i + 25] = 44 - i;
  assert(mt_count_native(&root, overflow_domain, 70, &count) == COUNT_OK &&
         count == (reference << 25));
  assert(mt_count_native(&negated, overflow_domain, 70, &count) == COUNT_OK &&
         count == (opposite << 25));
  int shifted[45], from[45], to[45];
  for (unsigned i = 0; i < 45; i++) {
    from[i] = i;
    to[i] = i + 1;
    shifted[i] = 45 - i;
  }
  void *renamed = NULL, *sequential = NULL;
  int *support = NULL, *sequential_support = NULL;
  size_t n = 0, m = 0;
  tasks = atomic_load(&mt.tasks);
  assert(!mt_rename_native(&root, from, to, 45, &renamed, &support, &n));
  if (mt.workers > 1)
    assert(atomic_load(&mt.tasks) > tasks + 2); /* support and transform both fork */
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_context *saved = mt_current_context;
  mt_current_context = &ctx;
  assert(!mt_rename_sequential_impl(&root, from, to, 45, &sequential, &sequential_support, &m));
  mt_current_context = saved;
  mt_leave();
  assert(mt_eq(*(mt_bdd *)renamed, *(mt_bdd *)sequential) && n == m);
  for (size_t i = 0; i < n; i++)
    assert(support[i] == sequential_support[i]);
  assert(mt_count_native(renamed, shifted, 45, &count) == COUNT_OK && count == reference);
  uint64_t bits = 19;
  for (unsigned i = 0; i < 512; i++) {
    bits = mt_mix(bits) & ((UINT64_C(1) << 45) - 1);
    assert(evaluate_mt(root, bits) == evaluate_mt(*(mt_bdd *)renamed, bits << 1));
  }
  mt_free_support(support);
  mt_free_support(sequential_support);
  mt_destroy(sequential);
  backend_68mt_collect();
  assert(mt_count_native(renamed, shifted, 45, &count) == COUNT_OK && count == reference);
  mt_destroy(renamed);

  /* Sparse domains, table variables, holes, constants and modulo-64 overflow.
   */
  mt_bdd leaf = mt_table(UINT64_C(0xaaaaaaaaaaaaaaaa)), truth = mt_table(UINT64_MAX);
  int sparse[] = {300, 270, 0}, missing[] = {5};
  assert(mt_count_native(&leaf, sparse, 3, &count) == COUNT_OK && count == 4);
  assert(mt_count_native(&leaf, missing, 1, &count) == COUNT_MISSING_VARIABLE);
  assert(mt_count_native(&truth, NULL, 0, &count) == COUNT_OK && count == 1);
  int many[70];
  for (unsigned i = 0; i < 70; i++)
    many[i] = 300 - i;
  assert(mt_count_native(&truth, many, 70, &count) == COUNT_OK && count == 0);

  /* Recovery and publication lifetime: concurrent full GC while shared
     memo slots grow, followed by a hard per-call memory exhaustion. */
  const int later_faults[] = {32, 64, 128, 256, 512, 1024};
  for (unsigned attempt = 0; attempt < 18 + sizeof(later_faults) / sizeof(*later_faults);
       attempt++) {
    int fault = attempt < 18 ? (int)attempt : later_faults[attempt - 18];
    mt_fail_alloc_persistent = 1;
    mt_fail_alloc_after = fault;
    enum robdd_count_status status = mt_count_native(&root, vars + 2, 45, &count);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    assert(status == COUNT_OK || status == COUNT_OUT_OF_MEMORY);
    if (status == COUNT_OK)
      assert(count == reference);
    mt_fail_alloc_persistent = 1;
    mt_fail_alloc_after = fault;
    enum robdd_count_status node_status = backend_68mt_count_nodes(&root, &nodes);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    assert(node_status == COUNT_OK || node_status == COUNT_OUT_OF_MEMORY);
    if (node_status == COUNT_OK)
      assert(nodes == expected_nodes);
    mt_fail_alloc_persistent = 1;
    mt_fail_alloc_after = fault;
    int status_rename = mt_rename_native(&root, from, to, 45, &renamed, &support, &n);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    assert(status_rename == 0 || status_rename == 1);
    if (!status_rename) {
      mt_free_support(support);
      mt_destroy(renamed);
    } else
      assert(!renamed && !support && !n);
  }
  assert(mt_count_native(&root, vars + 2, 45, &count) == COUNT_OK && count == reference);
  mt_enter();
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
}

static uint64_t swap_assignment_mt(uint64_t bits) {
  return ((bits & UINT64_C(0x5555555555555555)) << 1) |
         ((bits >> 1) & UINT64_C(0x5555555555555555));
}
static void assert_swap_order_mt(mt_bdd value) {
  if (value.i == table)
    return;
  unsigned v = robdd_var(value.r.binary);
  mt_bdd high = robdd_high(value.r.binary), low = robdd_low(value.r.binary);
  assert(high.i == table || robdd_var(high.r.binary) < v);
  assert(low.i == table || robdd_var(low.r.binary) < v);
  /* Sample this check on a small graph only (no memo needed). */
  assert_swap_order_mt(high);
  assert_swap_order_mt(low);
}
struct swap_gc_mt {
  mt_bdd root;
};
static void *swap_gc_client_mt(void *arg) {
  struct swap_gc_mt *data = arg;
  for (unsigned i = 0; i < 12; i++) {
    void *out = backend_68mt_swap_adjacent(&data->root);
    assert(out);
    void *back = backend_68mt_swap_adjacent(out);
    assert(back);
    assert(mt_eq(*(mt_bdd *)back, data->root));
    for (unsigned j = 0; j < 64; j++) {
      uint64_t bits = mt_mix(j + i * 64);
      assert(evaluate_mt(*(mt_bdd *)out, bits) ==
             evaluate_mt(data->root, swap_assignment_mt(bits)));
    }
    mt_destroy(back);
    mt_destroy(out);
  }
  return NULL;
}
static size_t swap_live_nodes_mt(void) {
  size_t n = 0;
  for (unsigned i = 0; i < mt.segments; i++)
    n += mt.shards[i].unique.count;
  return n;
}
static void test_swap_adjacent_mt(void) {
  backend_68mt_collect();
  mt_enter();
  mt_bdd root = build_walk_mt(128, 44);
  mt_leave();
  void *out = backend_68mt_swap_adjacent(&root);
  assert(out);
  void *back = backend_68mt_swap_adjacent(out);
  assert(back && mt_eq(root, *(mt_bdd *)back));
  mt_destroy(back);
  mt_destroy(out);
  /* Compact tables: every assignment, arbitrary truth tables, complements. */
  for (unsigned i = 0; i < 30; i++) {
    mt_bdd leaf = mt_table(mt_mix(i));
    out = backend_68mt_swap_adjacent(&leaf);
    assert(out);
    for (unsigned mask = 0; mask < 64; mask++)
      assert(evaluate_mt(*(mt_bdd *)out, mask) == evaluate_mt(leaf, swap_assignment_mt(mask)));
    mt_destroy(out);
  }
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd small = mt_make(7, mt_table(UINT64_C(0x0123456789abcdef)),
                         mt_table(UINT64_C(0xfedcba9876543210)), &ctx);
  mt_leave();
  out = backend_68mt_swap_adjacent(&small);
  assert(out);
  assert_swap_order_mt(*(mt_bdd *)out);
  mt_destroy(out);
  mt_enter();
  mt_unpin(small);
  mt_leave();
  const int faults[] = {0, 1, 2, 3, 4, 5, 6, 8, 12, 16, 32, 64, 128, 256, 512, 1024};
  for (unsigned i = 0; i < sizeof(faults) / sizeof(*faults); i++) {
    mt_fail_alloc_persistent = 1;
    mt_fail_alloc_after = faults[i];
    out = backend_68mt_swap_adjacent(&root);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    if (out) {
      back = backend_68mt_swap_adjacent(out);
      assert(back && mt_eq(root, *(mt_bdd *)back));
      mt_destroy(back);
      mt_destroy(out);
    }
    backend_68mt_collect();
    /* No result/cache reference survives a failed call or completed call. */
    mt_enter();
    assert(node_count_oracle_mt(root) == swap_live_nodes_mt());
    mt_leave();
  }
  struct swap_gc_mt data = {root};
  pthread_t clients[3];
  for (unsigned i = 0; i < 3; i++)
    assert(!pthread_create(&clients[i], NULL, swap_gc_client_mt, &data));
  for (unsigned i = 0; i < 48; i++) {
    backend_68mt_collect();
    sched_yield();
  }
  for (unsigned i = 0; i < 3; i++)
    assert(!pthread_join(clients[i], NULL));
  mt_enter();
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
  assert(!swap_live_nodes_mt());
}

struct concurrent_mt {
  mt_bdd a, b, expected;
  int flip;
};
static void *concurrent_mt(void *arg) {
  struct concurrent_mt *data = arg;
  for (int i = 0; i < 30; i++) {
    uint64_t high_assignment = (uint64_t)(i & 3) << (MT_PARALLEL_THRESHOLD + 1);
    int vars[] = {data->flip ? 7 : 6, 13};
    void *out = mt_exists_native(&data->a, &data->b, vars, 2);
    assert(out);
    for (uint64_t bits = 0; bits < 128; bits++) {
      int expected = 0;
      for (unsigned j = 0; j < 4; j++) {
        uint64_t val = (bits & ~((UINT64_C(1) << vars[0]) | (UINT64_C(1) << 13))) |
                       ((uint64_t)(j & 1) << vars[0]) | ((uint64_t)(j >> 1) << 13) |
                       high_assignment;
        expected |= evaluate_mt(data->a, val) & evaluate_mt(data->b, val);
      }
      assert(evaluate_mt(*(mt_bdd *)out, bits | high_assignment) == expected);
    }
    mt_destroy(out);
    out = mt_and_native(&data->a, &data->b);
    assert(out);
    assert(mt_eq(*(mt_bdd *)out, data->expected));
    mt_destroy(out);
    if (i % 5 == 0) {
      int from[] = {18}, to[] = {19};
      void *renamed = NULL;
      int *support = NULL;
      size_t count = 0;
      assert(!mt_rename_native(&data->a, from, to, 1, &renamed, &support, &count));
      for (unsigned bits = 0; bits < 128; bits++) {
        uint64_t original = bits | ((uint64_t)(i & 1) << 18) | high_assignment;
        uint64_t mapped =
            (original & ~(UINT64_C(1) << 18)) | ((original & (UINT64_C(1) << 18)) << 1);
        assert(evaluate_mt(*(mt_bdd *)renamed, mapped) == evaluate_mt(data->a, original));
      }
      mt_free_support(support);
      mt_destroy(renamed);
      void *removed = mt_remove_native(&data->a, vars, 2);
      assert(removed);
      mt_bdd truth = mt_table(UINT64_MAX);
      void *expected = mt_exists_native(&data->a, &truth, vars, 2);
      assert(expected);
      assert(mt_eq(*(mt_bdd *)removed, *(mt_bdd *)expected));
      mt_destroy(removed);
      mt_destroy(expected);
    }
    if (i % 3 == 0)
      backend_68mt_collect();
    if (i % 4 == 0) {
      size_t n = backend_68mt_stats(NULL, 0);
      uint64_t *snapshot = calloc(n, sizeof(*snapshot));
      assert(snapshot);
      backend_68mt_stats(snapshot, n);
      assert(snapshot[0] <= snapshot[2]);
      free(snapshot);
    }
  }
  return NULL;
}
struct same_triplet_mt {
  pthread_barrier_t *barrier;
  mt_bdd a, b;
  void *result;
};
static void *same_triplet_mt(void *arg) {
  struct same_triplet_mt *data = arg;
  pthread_barrier_wait(data->barrier);
  data->result = mt_node_native(31, &data->a, &data->b);
  assert(data->result);
  return NULL;
}
static void test_join_selection_mt(void) {
#if MT_JOIN_POLICY
  struct mt_context ctx, foreign;
  mt_context_init(&ctx, NULL, 0);
  mt_context_init(&foreign, NULL, 0);
  struct mt_task wanted = {.ctx = &ctx, .depth = 3, .priority = 20};
  struct mt_task deep = {.ctx = &ctx, .depth = 4, .priority = 31, .next = &wanted};
  struct mt_task shallow = {.ctx = &ctx, .depth = 1, .priority = 30, .next = &deep};
  struct mt_task other = {.ctx = &foreign, .depth = 5, .next = &shallow};
  struct mt_task root = {.ctx = &ctx, .root = 1, .target = mt.workers, .next = &other};
  pthread_mutex_lock(&mt.pool_lock);
  assert(!mt.queue && !mt.queued);
  mt.queue = &root;
#if MT_JOIN_POLICY == 4
  wanted.priority = 50;
  assert(*mt_find_waited_locked(&wanted) == &shallow);
  wanted.priority = 20;
#endif
  /* Find the most urgent task despite its position behind other work. */
  assert(*mt_find_waited_locked(&wanted) == &wanted);
  deep.next = NULL; /* wanted has already been claimed by another worker */
  assert(*mt_find_waited_locked(&wanted) == &shallow);
#if MT_ADAPTIVE_SPLIT
  /* Logical depth and helper count no longer reject a runnable sibling. */
  mt_join_help_depth = 100;
  assert(*mt_find_waited_locked(&wanted) == &shallow);
  uintptr_t saved_anchor = mt_stack_anchor;
  mt_stack_anchor = (uintptr_t)__builtin_frame_address(0) + MT_STACK;
  assert(!*mt_find_waited_locked(&wanted)); /* native stack margin is independent */
  mt_stack_anchor = saved_anchor;
#else
  mt_join_help_depth = 2;
  assert(*mt_find_waited_locked(&wanted) == &deep);
  shallow.next = NULL;
  assert(!*mt_find_waited_locked(&wanted));
#endif
  /* Foreign operations and assigned roots are never borrowed, at any limit. */
  mt_join_help_depth = 0;
  other.next = NULL;
  assert(!*mt_find_waited_locked(&wanted));
  mt.queue = NULL;
  pthread_mutex_unlock(&mt.pool_lock);
#endif
}
#if MT_JOIN_POLICY >= 3
static void *test_parked_join_thread_mt(void *arg) {
  struct mt_task *task = arg;
  mt_enter();
  mt_wait_progress(task);
  assert(atomic_load_explicit(&task->done, memory_order_acquire));
  mt_leave();
  return NULL;
}
static void test_targeted_notifications_mt(void) {
  struct mt_context ctx, other;
  mt_context_init(&ctx, NULL, 0);
  mt_context_init(&other, NULL, 0);
  struct mt_task a = {.ctx = &ctx}, b = {.ctx = &ctx}, c = {.ctx = &other},
                 work = {.ctx = &ctx, .depth = 5};
  struct mt_join_waiter third = {
      .task = &c, .ctx = &other, .can_help = 1, .condition = PTHREAD_COND_INITIALIZER};
  struct mt_join_waiter second = {.next = &third,
                                  .task = &b,
                                  .ctx = &ctx,
                                  .can_help = 1,
                                  .condition = PTHREAD_COND_INITIALIZER};
  struct mt_join_waiter first = {.next = &second,
                                 .task = &a,
                                 .ctx = &ctx,
                                 .can_help = 1,
                                 .condition = PTHREAD_COND_INITIALIZER};
  pthread_mutex_lock(&mt.pool_lock);
  assert(!mt.waiters);
  mt.waiters = &first;
  mt_notify_done_locked(&b);
  assert(!first.notified && second.notified && !third.notified);
  second.notified = 0;
  mt_notify_work_locked(&work);
  assert(first.notified && !second.notified && !third.notified);
  mt_notify_work_locked(&work);
  assert(first.notified && second.notified && !third.notified);
  first.notified = second.notified = 0;
  first.can_help = second.can_help = 0;
  mt_notify_work_locked(&work);
  assert(!first.notified && !second.notified && !third.notified);
  mt_notify_work_locked(&a);
  assert(first.notified && !second.notified && !third.notified);
  first.notified = 0;
  first.can_help = 1;
  first.minimum_depth = 6;
  mt_notify_work_locked(&work);
  assert(!first.notified && !second.notified && !third.notified);
  first.minimum_depth = 0;
  work.root = 1;
  mt_notify_work_locked(&work);
  assert(!first.notified && !second.notified && !third.notified);
  mt.waiters = NULL;
  pthread_mutex_unlock(&mt.pool_lock);
  assert(!pthread_cond_destroy(&first.condition));
  assert(!pthread_cond_destroy(&second.condition));
  assert(!pthread_cond_destroy(&third.condition));
}
static void test_parked_join_mt(void) {
  struct mt_context ctx[2];
  struct mt_task task[2];
  pthread_t thread[2];
  for (unsigned i = 0; i < 2; i++) {
    mt_context_init(&ctx[i], NULL, 0);
    task[i] = (struct mt_task){.ctx = &ctx[i], .depth = 1};
    atomic_init(&task[i].done, 0);
    assert(!pthread_create(&thread[i], NULL, test_parked_join_thread_mt, &task[i]));
  }
  uint64_t deadline = mt_now() + UINT64_C(5000000000);
  for (;;) {
    pthread_mutex_lock(&mt.pool_lock);
    unsigned waiting = mt.join_waiters;
    pthread_mutex_unlock(&mt.pool_lock);
    if (waiting == 2)
      break;
    assert(mt_now() < deadline);
    struct timespec delay = {.tv_nsec = 50000};
    nanosleep(&delay, NULL);
  }
  /* Two unrelated parents are asleep outside the GC world. Completing the
     second must wake exactly that parent, without waking or stranding first. */
  uint64_t collections = mt.collections;
  backend_68mt_collect();
  assert(mt.collections == collections + 1);
  pthread_mutex_lock(&mt.pool_lock);
  assert(mt.join_waiters == 2);
  atomic_store_explicit(&task[1].done, 1, memory_order_release);
  mt_notify_done_locked(&task[1]);
  for (struct mt_join_waiter *w = mt.waiters; w; w = w->next)
    assert(w->notified == (w->task == &task[1]));
  pthread_mutex_unlock(&mt.pool_lock);
  assert(!pthread_join(thread[1], NULL));
  pthread_mutex_lock(&mt.pool_lock);
  assert(mt.join_waiters == 1);
  atomic_store_explicit(&task[0].done, 1, memory_order_release);
  mt_notify_done_locked(&task[0]);
  pthread_mutex_unlock(&mt.pool_lock);
  assert(!pthread_join(thread[0], NULL));
  assert(!mt.join_waiters);
  mt_enter();
  mt_wait_progress(&task[0]);
  mt_leave();
}

#endif
/* Exercise the full 8-bit variable range, including long native recursion
   beneath borrowed helper frames; retain and validate every result after GC. */
static int evaluate_wide_mt(mt_bdd a, const uint64_t bits[4]) {
  if (a.i == table)
    return (a.r.table >> (bits[0] & 63)) & 1;
  unsigned var = robdd_var(a.r.binary);
  mt_bdd child =
      ((bits[var / 64] >> (var % 64)) & 1) ? robdd_high(a.r.binary) : robdd_low(a.r.binary);
  return evaluate_wide_mt(child, bits) ^ a.not ;
}
static void test_deep_join_mt(void) {
  mt_enter();
  mt_bdd a = build_mt(256, 17), b = build_mt(256, 947);
  mt_leave();
  void *both = mt_and_native(&a, &b);
  assert(both);
  int vars[] = {254};
  void *exists = mt_exists_native(&a, &b, vars, 1);
  assert(exists);
  const void *values[] = {&a, &b, &a, &b, &a, &b, &a, &b};
  void *multi = mt_multi_native(values, 8);
  assert(multi && mt_eq(*(mt_bdd *)multi, *(mt_bdd *)both));
  backend_68mt_collect();
  mt_enter();
  for (unsigned sample = 0; sample < 32; sample++) {
    uint64_t bits[4];
    for (unsigned j = 0; j < 4; j++)
      bits[j] = mt_mix(4 * sample + j);
    int expected = evaluate_wide_mt(a, bits) & evaluate_wide_mt(b, bits);
    assert(evaluate_wide_mt(*(mt_bdd *)both, bits) == expected);
    bits[3] ^= UINT64_C(1) << 62;
    expected |= evaluate_wide_mt(a, bits) & evaluate_wide_mt(b, bits);
    assert(evaluate_wide_mt(*(mt_bdd *)exists, bits) == expected);
  }
  mt_unpin(a);
  mt_unpin(b);
  mt_leave();
  mt_destroy(both);
  mt_destroy(exists);
  mt_destroy(multi);
  backend_68mt_collect();
}
static void test_task_reservations_mt(void) {
#if MT_ADAPTIVE_SPLIT
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_enter();
  struct mt_task rejected = {.a = mt_table(UINT64_MAX), .b = mt_table(UINT64_MAX), .ctx = &ctx};
  if (mt.workers == 1)
    assert(!mt_submit(&rejected));
  else {
    unsigned limit = 4 * mt.workers;
    struct mt_task *tasks = calloc(limit + 1, sizeof(*tasks));
    assert(tasks);
    pthread_mutex_lock(&mt.pool_lock);
    size_t saved_cap = mt.queue_cap;
    mt.queue_cap = 0;
    assert(!mt_submit_locked(&rejected) && !atomic_load(&ctx.tasks));
    mt.queue_cap = saved_cap;
    unsigned saved_seeking = atomic_load(&mt.seeking);
    atomic_store(&mt.seeking, 0);
    assert(!mt_need_work(&ctx));
    atomic_store(&mt.seeking, saved_seeking);
    pthread_mutex_unlock(&mt.pool_lock);
    for (unsigned wave = 0; wave < 3; wave++) {
      atomic_store(&ctx.failed, wave == 1);
      pthread_mutex_lock(&mt.pool_lock);
      assert(!mt.queue && !mt.queued);
      for (unsigned i = 0; i <= limit; i++) {
        tasks[i] = (struct mt_task){.a = mt_table(UINT64_MAX),
                                    .b = mt_table(UINT64_MAX),
                                    .ctx = &ctx,
                                    .depth = mt.split_depth + 10 + wave};
        atomic_init(&tasks[i].done, 0);
        assert(mt_submit_locked(&tasks[i]) == (i < limit));
        assert(atomic_load(&ctx.tasks) == (i < limit ? i + 1 : limit));
      }
      mt.queue_cap = limit + 1; /* independently exercise the per-context bound */
      assert(!mt_submit_locked(&tasks[limit]));
      mt.queue_cap = saved_cap;
      struct mt_task *help = mt.queue;
      mt.queue = help->next;
      --mt.queued;
      mt_unqueue_task(help);
      assert(atomic_load(&ctx.tasks) == limit - 1);
      /* A claimed but unfinished task no longer blocks a deeper refill. */
      assert(mt_submit_locked(&tasks[limit]));
      assert(atomic_load(&ctx.tasks) == limit);
      pthread_mutex_unlock(&mt.pool_lock);
      atomic_fetch_add(&mt.helped, 1);
      mt_execute(help);
      for (unsigned i = 0; i <= limit; i++) {
        mt_join(&tasks[i]);
        assert(mt_eq(tasks[i].result, mt_table(wave == 1 ? 0 : UINT64_MAX)));
      }
      assert(!atomic_load(&ctx.tasks));
    }
    free(tasks);
    atomic_store(&ctx.failed, 0);
    struct mt_task deep = {.a = mt_table(UINT64_MAX),
                           .b = mt_table(UINT64_MAX),
                           .ctx = &ctx,
                           .depth = mt.split_depth + 50};
    atomic_init(&deep.done, 0);
    atomic_fetch_add(&mt.seeking, 1); /* keep one deterministic demand token */
    assert(mt_submit(&deep));
    atomic_fetch_sub(&mt.seeking, 1);
    mt_join(&deep);
    assert(mt_eq(deep.result, mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  }
  struct mt_task root = {.a = mt_table(UINT64_MAX), .b = mt_table(UINT64_MAX), .ctx = &ctx};
  mt_run_tasks(&root, 1);
  assert(mt_eq(root.result, mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  root.target = mt.workers;
  mt_run_tasks(&root, 1);
  assert(mt_eq(root.result, mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  mt_leave();
#else

  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_task rejected = {.a = mt_table(UINT64_MAX),
                             .b = mt_table(UINT64_MAX),
                             .ctx = &ctx,
                             .depth = mt.split_depth + 1};
  mt_enter();
  assert(!mt_submit(&rejected) && !atomic_load(&ctx.tasks));
  if (mt.workers > 1) {
    /* A full queue must return a reservation acquired before checking it. */
    pthread_mutex_lock(&mt.pool_lock);
    unsigned saved_cap = mt.queue_cap;
    mt.queue_cap = 0;
    pthread_mutex_unlock(&mt.pool_lock);
    rejected.depth = 1;
    assert(!mt_submit(&rejected) && !atomic_load(&ctx.tasks));
    pthread_mutex_lock(&mt.pool_lock);
    mt.queue_cap = saved_cap;
    pthread_mutex_unlock(&mt.pool_lock);
    unsigned limit = 4 * mt.workers;
    struct mt_task *tasks = calloc(limit + 1, sizeof(*tasks));
    assert(tasks);
    for (unsigned wave = 0; wave < 3; wave++) {
      atomic_store(&ctx.failed, wave == 1);
      /* Park the idle pool so this client deterministically fills the limit.
         No allocation, collection or graph traversal happens while parked. */
      pthread_mutex_lock(&mt.world_lock);
      mt.collecting = 1;
      pthread_mutex_unlock(&mt.world_lock);
      for (unsigned i = 0; i <= limit; i++) {
        tasks[i] = (struct mt_task){
            .a = mt_table(UINT64_MAX), .b = mt_table(UINT64_MAX), .ctx = &ctx, .depth = 1};
        atomic_init(&tasks[i].done, 0);
        assert(mt_submit(&tasks[i]) == (i < limit));
        assert(atomic_load(&ctx.tasks) == (i < limit ? i + 1 : limit));
      }
      /* Exercise both pool execution and the caller helping queued work. */
      struct mt_task *help = mt_pop(&ctx, 0);
      assert(help);
      pthread_mutex_lock(&mt.world_lock);
      mt.collecting = 0;
      pthread_cond_broadcast(&mt.world_cond);
      pthread_mutex_unlock(&mt.world_lock);
      atomic_fetch_add(&mt.helped, 1);
      mt_execute(help);
      for (unsigned i = 0; i < limit; i++) {
        mt_join(&tasks[i]);
        assert(mt_eq(tasks[i].result, mt_table(wave == 1 ? 0 : UINT64_MAX)));
      }
      /* Reuse this exact context for the next wave, including after failure. */
      assert(!atomic_load(&ctx.tasks));
    }
    free(tasks);
  }
  atomic_store(&ctx.failed, 0);
  struct mt_task root = {.a = mt_table(UINT64_MAX), .b = mt_table(UINT64_MAX), .ctx = &ctx};
  mt_run_tasks(&root, 1);
  assert(mt_eq(root.result, mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  root.target = mt.workers; /* The last worker must receive its targeted wakeup. */
  mt_run_tasks(&root, 1);
  assert(mt_eq(root.result, mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  mt_leave();
#endif
}
/* Mandatory node failure must not memoize the false placeholder in a cache
   generation that already has free slots (no optional allocation to fail). */
static void test_failed_cache_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd x = mt_make(10, mt_table(UINT64_MAX), mt_table(0), &ctx);
  mt_bdd y = mt_make(11, mt_table(UINT64_MAX), mt_table(0), &ctx);
  struct mt_key key = mt_key_make(x, y, 0);
  struct mt_shard *shard = &mt.shards[mt_key_hash(&key) & (mt.segments - 1)];
  struct mt_entry *slots = mt_alloc(16 * sizeof(*slots));
  assert(slots);
  mt_cache_lock(&shard->cache[0]);
  assert(!shard->cache[0].recent.cap);
  shard->cache[0].recent = (struct mt_generation){.slots = slots, .cap = 16};
  pthread_mutex_unlock(&shard->cache[0].lock);
  pthread_mutex_lock(&mt.slab_lock);
  uint64_t saved = mt.next_uid;
  mt.next_uid = UINT64_MAX;
  pthread_mutex_unlock(&mt.slab_lock);
  mt_leave();
  assert(!mt_and_native(&x, &y));
  mt_enter();
  pthread_mutex_lock(&mt.slab_lock);
  mt.next_uid = saved;
  pthread_mutex_unlock(&mt.slab_lock);
  mt_leave();
  void *result = mt_and_native(&x, &y);
  assert(result);
  for (unsigned i = 0; i < 4; i++)
    assert(evaluate_mt(*(mt_bdd *)result, (uint64_t)i << 10) == (i == 3));
  mt_destroy(result);
  mt_enter();
  mt_unpin(x);
  mt_unpin(y);
  mt_leave();
  backend_68mt_collect();
}
static struct mt_key test_table_key_mt(uint64_t *seed, unsigned shard) {
  for (;;) {
    mt_bdd a = mt_table(mt_mix(++*seed)), b = mt_table(mt_mix(++*seed));
    struct mt_key key = mt_key_make(a, b, 0);
    if ((mt_key_hash(&key) & (mt.segments - 1)) == shard)
      return key;
  }
}
/* Deliberately supply the same hash for distinct keys. Equality must still
   compare both operands and tags, preserve cache namespaces, and survive a
   rehash using the stored hash instead of recomputing it from the key. */
static void test_cache_hash_collisions_mt(void) {
  backend_68mt_collect();
  mt_enter();
  const uint64_t hash = UINT64_C(1) << mt.segment_shift;
  struct mt_key keys[32];
  for (unsigned i = 0; i < 32; i++) {
    keys[i] = (struct mt_key){.a = 100 + i, .b = 1000, .op = 0};
    if (i < 4)
      keys[i] = (struct mt_key){
          .a = i == 1 ? 12 : 11, .b = i == 2 ? 23 : 22, .tags = i == 3 ? 4 : 0, .op = 0};
    mt_cache_insert_hashed(&keys[i], hash, mt_table(UINT64_C(1) << i));
  }
  struct mt_cache *cache = &mt.shards[0].cache[0];
  assert(cache->recent.cap >= 64 && cache->recent.count == 32);
  struct mt_key other = keys[0];
  other.op = 1;
  mt_cache_insert_hashed(&other, hash, mt_table(UINT64_MAX));
  for (unsigned i = 0; i < 32; i++) {
    mt_bdd value;
    assert(mt_cache_find_hashed(&keys[i], hash, &value) &&
           mt_eq(value, mt_table(UINT64_C(1) << i)));
  }
  mt_bdd value;
  assert(mt_cache_find_hashed(&other, hash, &value) && mt_eq(value, mt_table(UINT64_MAX)));
  struct mt_key missing = keys[0];
  missing.tags = 8;
  assert(!mt_cache_find_hashed(&missing, hash, &value));
  missing = keys[0];
  missing.op = 2;
  assert(!mt_cache_find_hashed(&missing, hash, &value));
  /* Same bucket and logical key, different stored full hash: reject it. */
  assert(!mt_cache_find_hashed(&keys[0], hash ^ (UINT64_C(1) << 63), &value));
  mt_cache_insert_hashed(&missing, 0, mt_table(0));
  assert(mt_cache_find_hashed(&missing, 0, &value) && mt_eq(value, mt_table(0)));
  mt_leave();
  backend_68mt_collect();
}
/* Colliding buckets with every short fingerprint, plus a false positive for
   the fingerprint itself. Canonical equality must still compare the node. */
static void test_unique_fingerprints_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd held[9];
  uint64_t bits[9], seed = 1;
  unsigned used = 0, count = 0;
  uint64_t bucket_mask = (uint64_t)mt.segments * 16 - 1;
  while (count < 9) {
    uint64_t high = mt_mix(seed++);
    if (!high)
      continue;
    uint64_t hash = mt_node_hash(6, mt_table(high), mt_table(0));
    if (hash & bucket_mask)
      continue;
    unsigned tag = hash >> 61;
    if (count < 8 ? !!(used & (1u << tag)) : tag != 0)
      continue;
    used |= 1u << tag;
    bits[count] = high;
    held[count++] = mt_make(6, mt_table(high), mt_table(0), &ctx);
  }
  assert(used == 255 && !atomic_load(&ctx.failed));
  for (unsigned pass = 0; pass < 2; pass++) {
    for (unsigned i = 0; i < 9; i++) {
      mt_bdd duplicate = mt_make(6, mt_table(bits[i]), mt_table(0), &ctx);
      assert(mt_eq(duplicate, held[i]));
      mt_unpin(duplicate);
      for (uint64_t assignment = 0; assignment < 128; assignment++)
        assert(evaluate_mt(held[i], assignment) ==
               (int)(((assignment >> 6) & 1) & ((bits[i] >> (assignment & 63)) & 1)));
    }
    if (!pass) {
      /* Force table growth, then rebuild it during GC with only held roots. */
      for (unsigned i = 0; i < 100;) {
        uint64_t high = mt_mix(seed++);
        if (!high || (mt_node_hash(6, mt_table(high), mt_table(0)) & (mt.segments - 1)))
          continue;
        mt_bdd extra = mt_make(6, mt_table(high), mt_table(0), &ctx);
        mt_unpin(extra);
        ++i;
      }
      assert(mt.shards[0].unique.cap >= 256 && !atomic_load(&ctx.failed));
      mt_leave();
      backend_68mt_collect();
      mt_enter();
      assert(mt.shards[0].unique.count == 9);
    }
  }
  for (unsigned i = 0; i < 9; i++)
    mt_unpin(held[i]);
  mt_leave();
  backend_68mt_collect();
}

static size_t allocation_bytes_mt(void *block) {
  return block ? ((union mt_header *)block - 1)->bytes : 0;
}
static void test_cache_alignment_mt(void) {
  assert((uintptr_t)mt.shards % MT_CACHE_LINE == 0);
  assert((char *)mt.shards >= (char *)mt.shards_storage);
  assert((size_t)((char *)mt.shards - (char *)mt.shards_storage) < MT_CACHE_LINE);
  size_t storage = allocation_bytes_mt(mt.shards_storage);
  assert(storage == mt.segments * sizeof(*mt.shards) + MT_CACHE_LINE - 1 + sizeof(union mt_header));
  assert((char *)(mt.shards + mt.segments) <=
         (char *)mt.shards_storage + storage - sizeof(union mt_header));
  for (unsigned i = 0; i < mt.segments; i++) {
    assert((uintptr_t)&mt.shards[i].lock % MT_CACHE_LINE == 0);
    for (unsigned op = 0; op < 3; op++)
      assert((uintptr_t)&mt.shards[i].cache[op].lock % MT_CACHE_LINE == 0);
  }
  assert(mt.worker_wakes_ready == mt.workers);
  assert((uintptr_t)mt.worker_wakes % MT_CACHE_LINE == 0);
  assert(allocation_bytes_mt(mt.worker_wakes_storage) ==
         mt.workers * sizeof(*mt.worker_wakes) + MT_CACHE_LINE - 1 + sizeof(union mt_header));
  for (unsigned i = 0; i < mt.workers; i++)
    assert((uintptr_t)&mt.worker_wakes[i].condition % MT_CACHE_LINE == 0);
  /* The aligned interior pointer is not an allocation header. The raw block
     and all padding stay charged, with no extra allocation or hidden bytes. */
  size_t expected = sizeof(mt) + mt.stack_bytes;
  void *blocks[] = {mt.shards_storage,       mt.threads,        mt.worker_stats,
                    mt.worker_wakes_storage, mt.worker_metrics, mt.worker_cpus};
  for (unsigned i = 0; i < sizeof(blocks) / sizeof(*blocks); i++)
    expected += allocation_bytes_mt(blocks[i]);
  assert(mt.used == expected);
}
/* Packed edges must hide collector bits; packed cache results must retain
   both value tags when the slot changes state or ownership is transferred. */
static void test_compact_layout_mt(void) {
  assert(sizeof(struct robdd_s) == 32 && sizeof(struct mt_entry) == 40);
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd root = mt_make(9, mt_table(UINT64_MAX), mt_table(0), &ctx);
  mt_bdd values[] = {mt_table(0), mt_table(UINT64_MAX), mt_table(UINT64_C(0xa53ac981f07b246d)),
                     root, mt_not(root)};
  struct mt_generation source = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
  struct mt_generation target = {.slots = mt_alloc(32 * sizeof(struct mt_entry)), .cap = 32};
  assert(source.slots && target.slots);
  for (unsigned i = 0; i < sizeof(values) / sizeof(*values); i++) {
    struct robdd_s node = {0};
    mt_candidate_init(&node, 10, values[i], values[(i + 1) % 5]);
    node.high_flags |= MT_MARK | MT_PUBLISHED;
    assert(mt_eq(robdd_high(&node), values[i]) && robdd_high(&node).flags == (values[i].flags & 3));
    assert(mt_eq(robdd_low(&node), values[(i + 1) % 5]));
    struct mt_key key = {.a = i, .b = 123, .tags = UINT32_MAX - i};
    uint64_t hash = mt_key_hash(&key);
    mt_gen_add(&source, &key, hash, values[i]);
    size_t k = mt_gen_pos(&source, &key, hash);
    assert(source.slots[k].tags == key.tags);
    mt_gen_move(&target, &source.slots[k]);
    source.slots[k].used = 2;
    --source.count;
    assert(mt_eq(mt_entry_result(&source.slots[k]), values[i]));
    k = mt_gen_pos(&target, &key, hash);
    mt_bdd result = mt_entry_result(&target.slots[k]);
    assert(mt_eq(result, values[i]) && result.flags == (values[i].flags & 3));
  }
  assert(robdd_refcount(root.r.binary) == 3);
  mt_drop_generation(&source); /* Tombstones must not release transferred pins. */
  assert(robdd_refcount(root.r.binary) == 3);
  mt_drop_generation(&target);
  assert(robdd_refcount(root.r.binary) == 1);
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
}
/* Rehash transfers cache ownership instead of retaining and releasing every
   moved result. Verify exact reference/counter deltas and survival after GC. */
static void test_cache_rehash_ownership_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  uint64_t seed = 987;
  mt_bdd x = mt_make(9, mt_table(UINT64_MAX), mt_table(0), &ctx);
  struct mt_key keys[24];
  for (unsigned i = 0; i < 23; i++) {
    keys[i] = test_table_key_mt(&seed, 0);
    mt_cache_insert(&keys[i], x);
  }
  struct mt_cache *cache = &mt.shards[0].cache[0];
  assert(cache->recent.cap == 32 && cache->recent.count == 23);
  assert(robdd_refcount(x.r.binary) == 24);
  uint64_t retains = atomic_load(&mt.caller_metrics[MT_RETAINS]);
  uint64_t releases = atomic_load(&mt.caller_metrics[MT_RELEASES]);
  keys[23] = test_table_key_mt(&seed, 0);
  mt_cache_insert(&keys[23], x);
  assert(cache->recent.cap == 64 && cache->recent.count == 24);
  assert(robdd_refcount(x.r.binary) == 25);
  if (mt.metrics_enabled) {
    assert(atomic_load(&mt.caller_metrics[MT_RETAINS]) == retains + 1);
    assert(atomic_load(&mt.caller_metrics[MT_RELEASES]) == releases);
  }
  for (unsigned i = 0; i < 24; i++) {
    mt_bdd found;
    assert(mt_cache_find(&keys[i], &found) && mt_eq(found, x));
    mt_unpin(found);
  }
  mt_leave();
  backend_68mt_collect();
  mt_enter();
  assert(robdd_refcount(x.r.binary) == 1 && evaluate_mt(x, UINT64_C(1) << 9));
  struct mt_generation old = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
  struct mt_generation recent = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
  assert(old.slots && recent.slots);
  mt_gen_add(&old, &keys[0], mt_key_hash(&keys[0]), x);
  mt_cache_lock(cache);
  cache->recent = recent;
  mt_cache_set_old(cache, old);
  pthread_mutex_unlock(&cache->lock);
  retains = atomic_load(&mt.caller_metrics[MT_RETAINS]);
  releases = atomic_load(&mt.caller_metrics[MT_RELEASES]);
  mt_bdd promoted;
  assert(mt_cache_find(&keys[0], &promoted) && mt_eq(promoted, x));
  assert(cache->recent.count == 1 && !cache->old.count && robdd_refcount(x.r.binary) == 3);
  if (mt.metrics_enabled) {
    assert(atomic_load(&mt.caller_metrics[MT_RETAINS]) ==
           retains + 1); /* only the returned value */
    assert(atomic_load(&mt.caller_metrics[MT_RELEASES]) == releases);
  }
  mt_unpin(promoted);
  mt_leave();
  backend_68mt_collect();
  mt_enter();
  assert(robdd_refcount(x.r.binary) == 1);
  mt_unpin(x);
  mt_leave();
  backend_68mt_collect();
}
static void test_local_rotation_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  uint64_t seed = 0;
  struct mt_generation recent = {.slots = mt_alloc(128 * sizeof(struct mt_entry)), .cap = 128};
  struct mt_generation old = {.slots = mt_alloc(64 * sizeof(struct mt_entry)), .cap = 64};
  struct mt_generation other = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
  assert(recent.slots && old.slots && other.slots);
  struct mt_key retained = {0};
  for (unsigned i = 0; i < 95; i++) {
    retained = test_table_key_mt(&seed, 0);
    mt_gen_add(&recent, &retained, mt_key_hash(&retained), mt_table(retained.a & retained.b));
  }
  struct mt_key k = test_table_key_mt(&seed, 0);
  mt_gen_add(&old, &k, mt_key_hash(&k), mt_table(k.a & k.b));
  k = test_table_key_mt(&seed, 1);
  mt_gen_add(&other, &k, mt_key_hash(&k), mt_table(k.a & k.b));
  mt.shards[0].cache[0].recent = recent;
  mt_cache_set_old(&mt.shards[0].cache[0], old);
  mt_cache_set_old(&mt.shards[1].cache[0], other);
  pthread_mutex_lock(&mt.memory_lock);
  size_t saved = mt.limit;
  mt.limit = (mt.used + 16384) * 10 / 9 + 1;
  pthread_mutex_unlock(&mt.memory_lock);
  uint64_t purges = mt.purges_old;
  k = test_table_key_mt(&seed, 0);
  mt_cache_insert(&k, mt_table(k.a & k.b));
  assert(mt.purges_old == purges && mt.used <= mt.limit);
  assert(mt.shards[0].cache[0].recent.cap == 16 && mt.shards[0].cache[0].recent.count == 1);
  assert(mt.shards[0].cache[0].old.cap == 128 && mt.shards[0].cache[0].old.count == 95);
  assert(mt.shards[1].cache[0].old.slots == other.slots);
  mt_bdd value;
  assert(mt_cache_find(&k, &value) && mt_eq(value, mt_table(k.a & k.b)));
  assert(mt_cache_find(&retained, &value) && mt_eq(value, mt_table(retained.a & retained.b)));
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  backend_68mt_collect();
}
static pthread_barrier_t empty_purge_barrier_mt;
static void *empty_purge_client_mt(void *arg) {
  unsigned lane = (unsigned)(uintptr_t)arg;
  mt_enter();
  pthread_barrier_wait(&empty_purge_barrier_mt);
  mt_recover(0); /* Concurrent requests must share a useful purge, or skip it. */
  for (unsigned i = 0; i < 400; i++) {
    mt_safe();
    struct mt_key key = {.a = 100 + lane * 1000 + i, .b = 900, .op = i % 3};
    mt_cache_insert_hashed(&key, 0, mt_table(7));
  }
  mt_leave();
  return NULL;
}
static void empty_purge_clients_mt(void) {
  pthread_t clients[4];
  assert(!mt_entered);
  assert(!pthread_barrier_init(&empty_purge_barrier_mt, NULL, 4));
  for (unsigned i = 0; i < 4; i++)
    assert(!pthread_create(&clients[i], NULL, empty_purge_client_mt, (void *)(uintptr_t)i));
  for (unsigned i = 0; i < 4; i++)
    pthread_join(clients[i], NULL);
  pthread_barrier_destroy(&empty_purge_barrier_mt);
}
/* Optional allocation refuses even 16 slots above its 90% ceiling. A full GC
   has just run, with insufficient mandatory progress to retry another one.
   Preserve recent entries and roots without repeated world stops. */
static void test_empty_old_recovery_mt(void) {
  backend_68mt_collect();
  mt_enter();
  assert(!atomic_load(&mt.old_generations));
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd root = mt_make(9, mt_table(UINT64_MAX), mt_table(0), &ctx);
  for (unsigned op = 0; op < 3; op++)
    for (unsigned i = 0; i < 11; i++) {
      struct mt_key key = {.a = i + 1, .b = 900, .op = op};
      mt_cache_insert_hashed(&key, 0, root);
    }
  pthread_mutex_lock(&mt.memory_lock);
  size_t saved = mt.limit;
  mt.limit = mt.used + 4096;
  pthread_mutex_unlock(&mt.memory_lock);
  uint64_t purges = mt.purges_old, collections = mt.collections;
  mt_recover(0);
  assert(mt.purges_old == purges); /* mandatory callers share the guard */
  mt_leave();
  empty_purge_clients_mt();
  mt_enter();
  assert(mt.purges_old == purges && mt.collections == collections &&
         !atomic_load(&mt.old_generations));
  for (unsigned op = 0; op < 3; op++) {
    struct mt_cache *cache = &mt.shards[0].cache[op];
    assert(cache->recent.cap == 16 && cache->recent.count == 11 && !cache->old.cap);
    struct mt_key key = {.a = 1, .b = 900, .op = op};
    mt_bdd found;
    assert(mt_cache_find_hashed(&key, 0, &found) && mt_eq(found, root));
    mt_unpin(found);
  }
  struct mt_cache *cache = &mt.shards[0].cache[1];
  for (unsigned tombstone = 0; tombstone < 2; tombstone++) {
    struct mt_generation old = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
    assert(old.slots);
    if (tombstone)
      old.slots[0].used = 2; /* count=0 still owns reclaimable storage */
    else {
      struct mt_key key = {.a = 1, .b = 900, .op = 1};
      mt_gen_add(&old, &key, 0, root);
    }
    mt_cache_lock(cache);
    mt_cache_set_old(cache, old);
    pthread_mutex_unlock(&cache->lock);
    assert(atomic_load(&mt.old_generations) == 1);
    uint64_t reclaimed = mt.reclaimed;
    mt_leave();
    empty_purge_clients_mt();
    mt_enter();
    assert(mt.purges_old == ++purges && mt.collections == collections);
    assert(!cache->old.cap && !atomic_load(&mt.old_generations) && mt.reclaimed > reclaimed);
  }
  /* Cache admission failure must not change actual AND/AndExists results. */
  mt_bdd y = mt_make(10, mt_table(UINT64_MAX), mt_table(0), &ctx);
  assert(!atomic_load(&ctx.failed));
  void *product = mt_and_native(&root, &y);
  assert(product);
  for (uint64_t bits = 0; bits < 4096; bits++)
    assert(evaluate_mt(*(mt_bdd *)product, bits) ==
           (evaluate_mt(root, bits) & evaluate_mt(y, bits)));
  int quantified[] = {9};
  mt_bdd truth = mt_table(UINT64_MAX);
  void *projected = mt_exists_native(product, &truth, quantified, 1);
  assert(projected && mt_eq(*(mt_bdd *)projected, y));
  mt_destroy(projected);
  mt_destroy(product);
  mt_unpin(y);
  assert(mt.purges_old == purges && mt.collections == collections);
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  /* Full mandatory recovery remains available with no old generation. */
  mt_recover(1);
  assert(mt.collections == collections + 1 && robdd_refcount(root.r.binary) == 1);
  assert(evaluate_mt(root, UINT64_C(1) << 9));
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
}

/* No old generation exists, but recent caches across every operation retain
   otherwise dead nodes. Optional pressure must escalate to a complete GC. */
static void test_recent_pressure_gc_mt(void) {
  backend_68mt_collect();
  mt_enter();
  size_t saved = mt.limit;
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 8 * 1024 * 1024;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_recover(1);
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd root = mt_make(9, mt_table(UINT64_MAX), mt_table(0), &ctx);
  for (unsigned shard = 1; shard <= 2; shard++)
    for (unsigned op = 0; op < 3; op++) {
      struct mt_cache *cache = &mt.shards[shard].cache[op];
      struct mt_generation recent = {.slots = mt_alloc(16384 * sizeof(struct mt_entry)),
                                     .cap = 16384};
      assert(recent.slots);
      mt_bdd only_cached = mt_make(20 + shard * 3 + op, root, mt_table(0), &ctx);
      struct mt_key key = {.a = shard, .b = op, .op = op};
      mt_gen_add(&recent, &key, 0, only_cached);
      mt_unpin(only_cached);
      cache->recent = recent;
    }
  assert(!atomic_load(&ctx.failed) && !atomic_load(&mt.old_generations));
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 4096;
  pthread_mutex_unlock(&mt.memory_lock);
  uint64_t collections = mt.collections, purges = mt.purges_new, reclaimed = mt.reclaimed;
  struct mt_key trigger = {.a = 100, .b = 200, .op = 0};
  mt_cache_insert_hashed(&trigger, 0, root);
  assert(mt.collections == collections + 1 && mt.purges_new == purges + 1 &&
         mt.reclaimed > reclaimed);
  assert(!atomic_load(&mt.old_generations));
  for (unsigned shard = 1; shard <= 2; shard++)
    for (unsigned op = 0; op < 3; op++)
      assert(!mt.shards[shard].cache[op].recent.cap && !mt.shards[shard].cache[op].old.cap);
  size_t live = 0;
  for (unsigned shard = 0; shard < mt.segments; shard++)
    live += mt.shards[shard].unique.count;
  assert(live == 1); /* all six nodes retained only by caches were collected */
  mt_bdd found;
  assert(mt_cache_find_hashed(&trigger, 0, &found) && mt_eq(found, root));
  mt_unpin(found);
  assert(evaluate_mt(root, UINT64_C(1) << 9) && !evaluate_mt(root, 0));
  /* All that remains is pinned. Thousands of concurrent admission failures
     must not repeatedly collect without mandatory allocation progress. */
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  collections = mt.collections;
  mt_leave();
  empty_purge_clients_mt();
  mt_enter();
  assert(mt.collections == collections && mt.used <= mt.limit);
  assert(evaluate_mt(root, UINT64_C(1) << 9));
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_unpin(root);
  mt_leave();
  backend_68mt_collect();
}

struct cache_totals_mt {
  size_t entries;
  uint64_t hits, evictions;
};
static struct cache_totals_mt cache_totals_mt(unsigned op) {
  struct cache_totals_mt totals = {0};
  mt_enter();
  for (unsigned i = 0; i < mt.segments; i++) {
    mt_safe();
    struct mt_cache *cache = &mt.shards[i].cache[op];
    mt_cache_lock(cache);
    totals.entries += cache->recent.count + cache->old.count;
    totals.hits += cache->hits_new + cache->hits_old;
    totals.evictions += cache->evictions;
    pthread_mutex_unlock(&cache->lock);
  }
  mt_leave();
  return totals;
}
static void test_cache_tombstones_mt(void) {
  mt_enter();
  struct mt_generation generation = {.cap = 16};
  generation.slots = mt_alloc(generation.cap * sizeof(*generation.slots));
  assert(generation.slots);
  for (size_t i = 0; i < generation.cap; ++i)
    generation.slots[i].used = 2;
  struct mt_key key = mt_key_make(mt_table(3), mt_table(5), 0);
  uint64_t hash = mt_key_hash(&key);
  assert(mt_gen_pos(&generation, &key, hash) < generation.cap);
  mt_gen_add(&generation, &key, hash, mt_table(7));
  mt_gen_add(&generation, &key, hash, mt_table(7));
  assert(generation.count == 1);
  size_t position = mt_gen_pos(&generation, &key, hash);
  assert(position < generation.cap && generation.slots[position].used == 1);
  assert(mt_eq(mt_entry_result(&generation.slots[position]), mt_table(7)));
  size_t moved = (position + 1) & (generation.cap - 1);
  generation.slots[moved] = generation.slots[position];
  generation.slots[position].used = 2;
  mt_gen_add(&generation, &key, hash, mt_table(7));
  assert(generation.count == 1 && mt_gen_pos(&generation, &key, hash) == moved);
  for (size_t i = 0; i < generation.cap; ++i)
    if (generation.slots[i].used == 2) {
      generation.slots[i] =
          (struct mt_entry){.used = 1, .result_flags = table, .a = 100 + i};
      ++generation.count;
    }
  struct mt_key missing = mt_key_make(mt_table(17), mt_table(19), 0);
  assert(mt_gen_pos(&generation, &missing, mt_key_hash(&missing)) ==
         generation.cap);
  mt_gen_add(&generation, &missing, mt_key_hash(&missing), mt_table(11));
  assert(generation.count == generation.cap);
  mt_drop_generation(&generation);
  mt_leave();
}

static void test_cache_compaction_mt(void) {
  mt_enter();
  struct mt_generation generation = {.cap = 16};
  generation.slots = mt_alloc(generation.cap * sizeof(*generation.slots));
  assert(generation.slots);
  struct mt_key keys[11];
  unsigned erased[11] = {0};
  /* A single collision chain wraps through slot zero. Every removal must
     preserve all remaining keys and transfer their references exactly once. */
  uint64_t hash = UINT64_C(14) << mt.segment_shift;
  for (unsigned i = 0; i < 11; ++i) {
    keys[i] = mt_key_make(mt_table(i + 1), mt_table(i + 17), 0);
    mt_gen_add(&generation, &keys[i], hash, mt_table(i + 33));
  }
  for (unsigned step = 0; step < 11; ++step) {
    unsigned victim = (step * 3) % 11;
    mt_gen_erase_recent(&generation, mt_gen_pos(&generation, &keys[victim], hash));
    erased[victim] = 1;
    assert(generation.count == 10 - step);
    for (unsigned i = 0; i < 11; ++i) {
      size_t slot = mt_gen_pos(&generation, &keys[i], hash);
      assert(slot < generation.cap);
      assert((generation.slots[slot].used == 1) == !erased[i]);
      if (!erased[i])
        assert(mt_eq(mt_entry_result(&generation.slots[slot]), mt_table(i + 33)));
    }
  }
  mt_drop_generation(&generation);
  mt_leave();
}
static void test_deadlines_mt(void) {
  mt_enter();
  mt_bdd a = build_mt(36, 44), b = build_mt(36, 67);
  mt_leave();
  backend_68mt_collect();
  assert(backend_68mt_deadline_begin(0));
  void *cancelled = mt_and_native(&a, &b);
  assert(!cancelled && backend_68mt_deadline_expired());
  backend_68mt_deadline_end();
  assert(backend_68mt_deadline_begin(60));
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  assert(ctx.deadline == mt_deadline_scope);
  /* Expire after context creation, then dispatch to the real worker pool. */
  atomic_store(&mt_deadline_scope->expired, 1);
  struct mt_task task = {.a = a, .b = b, .ctx = &ctx};
  mt_bdd result = mt_run(&task);
  assert(atomic_load(&ctx.failed));
  mt_unpin(result);
  mt_leave();
  backend_68mt_deadline_end();
  void *retry = mt_and_native(&a, &b);
  assert(retry);
  for (uint64_t bits = 0; bits < 256; ++bits)
    assert(evaluate_mt(*(mt_bdd *)retry, bits) == (evaluate_mt(a, bits) && evaluate_mt(b, bits)));
  mt_destroy(retry);
  assert(backend_68mt_deadline_begin(60));
  assert(backend_68mt_deadline_begin(0));
  assert(!mt_and_native(&a, &b));
  backend_68mt_deadline_end();
  assert(!backend_68mt_deadline_expired());
  retry = mt_and_native(&a, &b);
  assert(retry);
  mt_destroy(retry);
  backend_68mt_deadline_end();
  mt_enter();
  mt_unpin(a);
  mt_unpin(b);
  mt_leave();
  backend_68mt_collect();
}

static void test_cache_context_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd truth = mt_table(UINT64_MAX), zero = mt_table(0);
  /* The mixed operand must reach the cache boundary to test its lifetime. */
  mt_bdd x = mt_make(6, truth, zero, &ctx), y = mt_make(10, truth, zero, &ctx);
  mt_bdd a = mt_make(10, x, zero, &ctx);
  assert(!atomic_load(&ctx.failed));
  mt_leave();
  int first[] = {0, 6}, same[] = {6, 0, 6}, second[] = {10};
  void *result = mt_exists_native(&a, &truth, first, 2);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  /* Populate both generations: switching contexts must preserve both. */
  mt_enter();
  struct mt_key ae_key = mt_key_make(a, truth, 1);
  struct mt_cache *cache = &mt.shards[mt_key_hash(&ae_key) & (mt.segments - 1)].cache[1];
  struct mt_generation old = {.slots = mt_alloc(16 * sizeof(struct mt_entry)), .cap = 16};
  assert(old.slots);
  mt_cache_lock(cache);
  assert(!cache->old.cap);
  mt_gen_add(&old, &ae_key, mt_key_hash(&ae_key), y);
  mt_cache_set_old(cache, old);
  pthread_mutex_unlock(&cache->lock);
  struct mt_key and_key = mt_key_make(x, y, 0);
  mt_cache_insert(&and_key, a);
  mt_leave();
  void *flipped = mt_flip_native(&a, first, 2);
  assert(flipped);
  struct cache_totals_mt before = cache_totals_mt(1), flip_before = cache_totals_mt(2);
  assert(before.entries > 1 && flip_before.entries);
  mt_bdd leaf = mt_table(UINT64_C(0x5555555555555555));
  result = mt_exists_native(&leaf, &truth, second, 1);
  assert(result && mt_eq(*(mt_bdd *)result, leaf));
  mt_destroy(result);
  result = mt_exists_native(&a, &truth, same, 3);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  struct cache_totals_mt warm = cache_totals_mt(1);
  assert(warm.entries == before.entries && warm.evictions == before.evictions &&
         warm.hits > before.hits);
  int extended[] = {0, 6, 20};
  result = mt_exists_native(&a, &truth, extended, 3);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  struct cache_totals_mt suffix = cache_totals_mt(1);
  assert(suffix.entries == warm.entries && suffix.hits > warm.hits);
  result = mt_exists_native(&a, &truth, second, 1);
  assert(result && mt_eq(*(mt_bdd *)result, x));
  mt_destroy(result);
  struct cache_totals_mt changed = cache_totals_mt(1), flip_after = cache_totals_mt(2);
  assert(changed.evictions == warm.evictions &&
         changed.entries >= warm.entries);
  result = mt_exists_native(&a, &truth, first, 2);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  assert(cache_totals_mt(1).hits > changed.hits);
  assert(flip_before.entries == flip_after.entries &&
         flip_before.evictions == flip_after.evictions);
  mt_enter();
  mt_bdd kept;
  assert(mt_cache_find(&and_key, &kept) && mt_eq(kept, a));
  mt_unpin(kept);
  mt_leave();
  /* Empty quantification must preserve the other cached contexts. */
  result = mt_exists_native(&a, &truth, NULL, 0);
  assert(result && mt_eq(*(mt_bdd *)result, a));
  mt_destroy(result);
  assert(cache_totals_mt(1).entries >= changed.entries);
  result = mt_exists_native(&a, &truth, first, 2);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  before = cache_totals_mt(1);
  void *flipped_same = mt_flip_native(&a, same, 3);
  assert(flipped_same && mt_eq(*(mt_bdd *)flipped_same, *(mt_bdd *)flipped));
  mt_destroy(flipped_same);
  struct cache_totals_mt flip_warm = cache_totals_mt(2);
  assert(flip_warm.entries == flip_before.entries && flip_warm.evictions == flip_before.evictions &&
         flip_warm.hits > flip_before.hits);
  void *flipped_other = mt_flip_native(&a, second, 1);
  assert(flipped_other);
  for (uint64_t bits = 0; bits < 2048; bits++)
    assert(evaluate_mt(*(mt_bdd *)flipped_other, bits) ==
           evaluate_mt(a, bits ^ (UINT64_C(1) << 10)));
  assert(cache_totals_mt(2).evictions == flip_warm.evictions );
  assert(cache_totals_mt(1).entries == before.entries &&
         cache_totals_mt(1).evictions == before.evictions);
  mt_destroy(flipped_other);
  mt_destroy(flipped);
  /* Exceed the context bound. Eviction removes both generations of the
     selected slot, keeps all other slots, and permits tombstone reuse. */
  uint64_t cleared_before = mt.cache_context[0].cleared_entries;
  for (int i = 0; i < 2 * MT_CONTEXT_SLOTS; ++i) {
    int vars[] = {0, 6, 20 + i};
    result = mt_exists_native(&a, &truth, vars, 3);
    assert(result && mt_eq(*(mt_bdd *)result, y));
    mt_destroy(result);
    for (unsigned shard = 0; shard < mt.segments; ++shard) {
      struct mt_generation *recent = &mt.shards[shard].cache[MT_CACHE_EXISTS].recent;
      size_t occupied = 0;
      for (size_t slot = 0; slot < recent->cap; ++slot)
        occupied += recent->slots[slot].used != 0;
      /* Retained live entries determine the load factor. Repeated context
         eviction must not turn every empty slot into a deleted probe slot. */
      assert(occupied == recent->count);
    }
  }
  assert(mt.cache_context[0].cleared_entries > cleared_before);
  result = mt_exists_native(&a, &truth, second, 1);
  assert(result && mt_eq(*(mt_bdd *)result, x));
  mt_destroy(result);
  /* A failed call must release its entry gate and preserve the next context. */
  mt_fail_alloc_after = -2;
  assert(!mt_exists_native(&a, &truth, second, 1));
  mt_fail_alloc_after = -1;
  result = mt_exists_native(&a, &truth, first, 2);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  backend_68mt_collect();
  result = mt_exists_native(&a, &truth, first, 2);
  assert(result && mt_eq(*(mt_bdd *)result, y));
  mt_destroy(result);
  mt_enter();
  mt_unpin(a);
  mt_unpin(x);
  mt_unpin(y);
  mt_leave();
  backend_68mt_collect();
}
struct cache_lock_check_mt {
  struct mt_key key;
  _Atomic int done;
};
static void *cache_lock_check_mt(void *arg) {
  struct cache_lock_check_mt *check = arg;
  mt_enter();
  mt_bdd out;
  assert(mt_cache_find(&check->key, &out) && mt_eq(out, mt_table(UINT64_MAX)));
  mt_unpin(out);
  mt_leave();
  atomic_store_explicit(&check->done, 1, memory_order_release);
  return NULL;
}
static void test_cache_locks_mt(void) {
  backend_68mt_collect();
  mt_enter();
  for (unsigned op = 0; op < 3; op++) {
    struct cache_lock_check_mt check = {
        .key = mt_key_make(mt_table(UINT64_MAX), mt_table(op == 2 ? 0 : UINT64_MAX), op)};
    atomic_init(&check.done, 0);
    mt_cache_insert(&check.key, mt_table(UINT64_MAX));
    struct mt_shard *shard = &mt.shards[mt_key_hash(&check.key) & (mt.segments - 1)];
    /* Actual lookups must succeed while the unique and both other cache
       locks of this exact segment are held by another thread. */
    pthread_mutex_lock(&shard->lock);
    for (unsigned other = 0; other < 3; other++)
      if (other != op)
        pthread_mutex_lock(&shard->cache[other].lock);
    pthread_t thread;
    assert(!pthread_create(&thread, NULL, cache_lock_check_mt, &check));
    uint64_t deadline = mt_now() + UINT64_C(2000000000);
    while (!atomic_load_explicit(&check.done, memory_order_acquire) && mt_now() < deadline) {
      struct timespec delay = {.tv_nsec = 50000};
      nanosleep(&delay, NULL);
    }
    int independent = atomic_load_explicit(&check.done, memory_order_acquire);
    for (unsigned other = 0; other < 3; other++)
      if (other != op)
        pthread_mutex_unlock(&shard->cache[other].lock);
    pthread_mutex_unlock(&shard->lock);
    assert(!pthread_join(thread, NULL));
    assert(independent);
  }
  mt_leave();
  backend_68mt_collect();
}
#if MT_ADAPTIVE_SPLIT
static void wait_idle_pool_mt(void) {
  uint64_t deadline = mt_now() + UINT64_C(5000000000);
  while (atomic_load(&mt.seeking) != mt.workers) {
    assert(mt_now() < deadline);
    struct timespec delay = {.tv_nsec = 50000};
    nanosleep(&delay, NULL);
  }
}
#endif
static void test_dispatch_mt(mt_bdd a, mt_bdd b, mt_bdd expected) {
  size_t n = backend_68mt_stats(NULL, 0);
  uint64_t *before = calloc(n, sizeof(*before)), *after = calloc(n, sizeof(*after));
  assert(before && after);
  const void *inputs[65];
  for (unsigned i = 0; i < 65; i++)
    inputs[i] = i % 2 ? &b : &a;
  assert(!mt_multi_native(inputs, 0));
  assert(!mt_multi_native(inputs, (size_t)INT_MAX + 1));
  assert(!mt_multi_native(inputs, SIZE_MAX));
  unsigned sizes[] = {1, 2, 3, 4, 5, 8, 17, 33, 65};
  for (unsigned i = 0; i < sizeof(sizes) / sizeof(*sizes); i++) {
    backend_68mt_stats(before, n);
    unsigned broadcasts = mt_probe_pool_broadcasts, signals = mt_probe_pool_signals;
    mt_probe_pool_targets = 0;
    void *out = mt_multi_native(inputs, sizes[i]);
    assert(out);
    assert(mt_eq(*(mt_bdd *)out, sizes[i] == 1 ? a : expected));
    backend_68mt_stats(after, n);
    /* These operands are below the recursive split cutoff. Every pool task
       must therefore belong to a useful parallel reduction partition; the
       final reduction uses one worker; a single operand needs no task. */
    unsigned tasks = 0, count = sizes[i];
    if (count > 1)
      for (;;) {
        unsigned groups = count / 2 < mt.workers ? count / 2 : mt.workers;
        if (!groups)
          groups = 1;
        tasks += groups;
        if (groups == 1)
          break;
        count = groups;
      }
    assert(after[9] - before[9] == tasks);
    assert(mt_probe_pool_broadcasts == broadcasts);
    assert(mt_probe_pool_signals - signals == tasks);
    unsigned targets = sizes[i] / 2 < mt.workers ? sizes[i] / 2 : mt.workers;
    assert(mt_probe_pool_targets == (sizes[i] == 1 ? 0 : (UINT64_C(1) << targets) - 1));
    backend_68mt_collect();
    assert(mt_eq(*(mt_bdd *)out, sizes[i] == 1 ? a : expected));
    mt_destroy(out);
  }
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd at_cutoff = mt_make(MT_PARALLEL_THRESHOLD, mt_table(UINT64_MAX), mt_table(0), &ctx);
  mt_bdd below_cutoff = mt_make(MT_PARALLEL_THRESHOLD - 1, mt_table(UINT64_MAX), mt_table(0), &ctx);
  mt_bdd above_cutoff = mt_make(MT_PARALLEL_THRESHOLD + 1, mt_table(UINT64_MAX), mt_table(0), &ctx);
  assert(!atomic_load(&ctx.failed));
  mt_leave();
  /* Large final reductions stay within the pool's compute-thread budget.
     Equal operands keep the recursion trivial, making task counts exact. */
  const void *high_inputs[] = {&above_cutoff, &above_cutoff, &above_cutoff, &above_cutoff};
  for (unsigned count = 1; count <= 4; count++) {
    backend_68mt_stats(before, n);
    void *out = mt_multi_native(high_inputs, count);
    assert(out);
    assert(mt_eq(*(mt_bdd *)out, above_cutoff));
    backend_68mt_stats(after, n);
    unsigned expected_tasks = count == 1 ? 0 : count == 4 && mt.workers > 1 ? 3 : 1;
    assert(after[9] - before[9] == expected_tasks);
    mt_destroy(out);
  }
  int vars[] = {0};
  for (unsigned exists = 0; exists < 2; exists++) {
    backend_68mt_collect();
    backend_68mt_stats(before, n);
    void *out = exists ? mt_exists_native(&at_cutoff, &below_cutoff, vars, 1)
                       : mt_and_native(&at_cutoff, &below_cutoff);
    assert(out);
    backend_68mt_stats(after, n);
    assert(after[9] == before[9]); /* cutoff never submits even a root task */
    for (unsigned bits = 0; bits < 4; bits++) {
      uint64_t assignment = ((uint64_t)(bits & 1) << MT_PARALLEL_THRESHOLD) |
                            ((uint64_t)(bits >> 1) << (MT_PARALLEL_THRESHOLD - 1));
      assert(evaluate_mt(*(mt_bdd *)out, assignment) == (bits == 3));
    }
    mt_destroy(out);
    backend_68mt_collect();
    backend_68mt_stats(before, n);
    out = exists ? mt_exists_native(&above_cutoff, &at_cutoff, vars, 1)
                 : mt_and_native(&above_cutoff, &at_cutoff);
    assert(out);
    backend_68mt_stats(after, n);
    assert(after[9] >= before[9] + 1);
    uint64_t dispatched = after[9];
    void *warm = exists ? mt_exists_native(&above_cutoff, &at_cutoff, vars, 1)
                        : mt_and_native(&above_cutoff, &at_cutoff);
    assert(warm && mt_eq(*(mt_bdd *)warm, *(mt_bdd *)out));
    backend_68mt_stats(after, n);
    assert(after[9] == dispatched);
    mt_destroy(warm);
    mt_destroy(out);
    backend_68mt_stats(before, n);
    mt_bdd truth = mt_table(UINT64_MAX);
    out = exists ? mt_exists_native(&above_cutoff, &truth, NULL, 0)
                 : mt_and_native(&above_cutoff, &above_cutoff);
    assert(out && mt_eq(*(mt_bdd *)out, above_cutoff));
    backend_68mt_stats(after, n);
    assert(after[9] == before[9]);
    mt_destroy(out);
  }
  /* Nontrivial branches above the threshold still reach the worker pool. */
  mt_enter();
  mt_bdd branch_a = mt_make(MT_PARALLEL_THRESHOLD + 1, at_cutoff, below_cutoff, &ctx),
         branch_b = mt_make(MT_PARALLEL_THRESHOLD + 1, below_cutoff, at_cutoff, &ctx);
  assert(!atomic_load(&ctx.failed));
  mt_leave();
  backend_68mt_collect();
  backend_68mt_stats(before, n);
#if MT_ADAPTIVE_SPLIT
  /* Completion precedes the worker's return to its idle loop. Wait for demand
     before asserting that this tiny computation forks a second task. */
  wait_idle_pool_mt();
#endif
  void *branched = mt_and_native(&branch_a, &branch_b);
  assert(branched);
  backend_68mt_stats(after, n);
  assert(after[9] >= before[9] + (mt.workers > 1 ? 2 : 1));
  for (unsigned bits = 0; bits < 8; bits++) {
    uint64_t assignment = (uint64_t)bits << (MT_PARALLEL_THRESHOLD - 1);
    assert(evaluate_mt(*(mt_bdd *)branched, assignment) == ((bits & 3) == 3));
  }
  mt_destroy(branched);
  mt_enter();
  mt_unpin(branch_a);
  mt_unpin(branch_b);
  mt_leave();
  mt_enter();
  mt_unpin(at_cutoff);
  mt_unpin(below_cutoff);
  mt_unpin(above_cutoff);
  mt_leave();
  free(before);
  free(after);
}
static void test_worker_batching_mt(void) {
#if MT_ADAPTIVE_SPLIT
  wait_idle_pool_mt();
#endif
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  struct mt_task tasks[4];
  for (unsigned i = 0; i < 4; i++)
    tasks[i] = (struct mt_task){
        .a = mt_table(UINT64_MAX), .b = mt_table(UINT64_MAX), .ctx = &ctx, .target = 1};
  unsigned before = atomic_load(&mt_probe_world_locks[1]);
  mt_run_tasks(tasks, 4);
  unsigned locks = atomic_load(&mt_probe_world_locks[1]) - before;
  /* One entry and at most one exit for the whole pre-published batch. The
     former per-job enter/leave path needs at least seven acquisitions here. */
  assert(locks >= 1 && locks <= 2);
  for (unsigned i = 0; i < 4; i++)
    assert(mt_eq(tasks[i].result, mt_table(UINT64_MAX)));
  mt_leave();
  backend_68mt_collect();
}
/* Real worker jobs exercise the single-lock publication and both reservation
   fallbacks. Table-only children keep each AND to exactly one intern call. */
static void test_local_intern_mt(void) {
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd held[5];
  for (unsigned scenario = 0; scenario < 5; scenario++) {
    unsigned var = 6 + scenario;
    mt_bdd a = mt_make(var, mt_table(UINT64_C(0xaaaaaaaaaaaaaaaa)),
                       mt_table(UINT64_C(0xcccccccccccccccc)), &ctx);
    mt_bdd b = mt_make(var, mt_table(UINT64_C(0xcccccccccccccccc)),
                       mt_table(UINT64_C(0xf0f0f0f0f0f0f0f0)), &ctx);
    uint64_t hash = mt_node_hash(var, mt_table(UINT64_C(0x8888888888888888)),
                                 mt_table(UINT64_C(0xc0c0c0c0c0c0c0c0)));
    struct mt_shard *shard = &mt.shards[hash & (mt.segments - 1)];
    /* Ensure the result's unique table has room without allocating in the job.
     */
    uintptr_t *slots = mt_alloc(128 * sizeof(*slots));
    assert(slots);
    mt_lock(shard);
    struct mt_unique *u = &shard->unique;
    assert(u->count < 64);
    for (size_t i = 0; i < u->cap; i++)
      if (u->slots[i]) {
        struct robdd_s *n = mt_unique_node(u->slots[i]);
        size_t k =
            (mt_node_hash(robdd_var(n), robdd_high(n), robdd_low(n)) >> mt.segment_shift) & 127;
        while (slots[k])
          k = (k + 1) & 127;
        slots[k] = u->slots[i];
      }
    uintptr_t *old = u->slots;
    u->slots = slots;
    u->cap = 128;
    pthread_mutex_unlock(&shard->lock);
    mt_free(old);
    mt_bdd fillers[96];
    unsigned filler_count = 0;
    if (scenario == 4)
      for (uint64_t j = 1; u->count < 95; j++) {
        mt_bdd high = mt_table(j * 2 + 1), low = mt_table(0);
        if ((mt_node_hash(var, high, low) & (mt.segments - 1)) == (hash & (mt.segments - 1))) {
          assert(filler_count < 96);
          fillers[filler_count++] = mt_make(var, high, low, &ctx);
        }
      }
#if MT_ADAPTIVE_SPLIT
    wait_idle_pool_mt();
#endif
    pthread_mutex_lock(&mt.pool_lock);
    struct mt_worker_stats *worker = &mt.worker_stats[0];
    if (scenario)
      assert(worker->local_free && worker->uid_next < worker->uid_end);
    if (scenario == 2)
      worker->uid_next = worker->uid_end; /* force UID refill */
    struct robdd_s *returned = NULL;
    if (scenario == 3) {
      returned = worker->local_free;
      worker->local_free = NULL;
    }
    pthread_mutex_unlock(&mt.pool_lock);
    while (returned) {
      struct robdd_s *next = mt_next(returned);
      mt_return_slot(returned);
      returned = next;
    }
    if (scenario == 1) {
      struct mt_key key = mt_key_make(a, b, 0);
      uint64_t h = mt_key_hash(&key);
      struct mt_cache *cache = &mt.shards[h & (mt.segments - 1)].cache[0];
      struct mt_entry *entries = mt_alloc(16 * sizeof(*entries));
      assert(entries);
      pthread_mutex_lock(&cache->lock);
      struct mt_generation recent = cache->recent, oldgen = cache->old;
      cache->recent = (struct mt_generation){.slots = entries, .cap = 16};
      mt_cache_set_old(cache, (struct mt_generation){0});
      pthread_mutex_unlock(&cache->lock);
      mt_drop_generation(&recent);
      mt_drop_generation(&oldgen);
      mt_fail_alloc_after = -2; /* The fast job must succeed with all allocations failing. */
    }
    uint64_t attempts = shard->make_calls;
    uint64_t fast = mt.worker_metrics ? mt.worker_metrics[0].local_interned : 0;
    struct mt_task task = {.a = a, .b = b, .ctx = &ctx, .target = 1};
    mt_run_tasks(&task, 1);
    mt_fail_alloc_after = -1;
    assert(!atomic_load(&ctx.failed) && task.result.i == binary);
    assert(shard->make_calls - attempts == (scenario == 1 ? 1 : scenario == 4 ? 3 : 2));
    if (mt.metrics_enabled)
      assert(mt.worker_metrics[0].local_interned - fast == (scenario == 1 ? 1 : 0));
    /* A cache miss with an already interned result must reuse its identity. */
    struct mt_key key = mt_key_make(a, b, 0);
    uint64_t cache_hash = mt_key_hash(&key);
    struct mt_cache *cache = &mt.shards[cache_hash & (mt.segments - 1)].cache[0];
    pthread_mutex_lock(&cache->lock);
    struct mt_generation recent = cache->recent, oldgen = cache->old;
    cache->recent = (struct mt_generation){0};
    mt_cache_set_old(cache, (struct mt_generation){0});
    pthread_mutex_unlock(&cache->lock);
    mt_drop_generation(&recent);
    mt_drop_generation(&oldgen);
    attempts = shard->make_calls;
    struct mt_task hit = {.a = a, .b = b, .ctx = &ctx, .target = 1};
    mt_run_tasks(&hit, 1);
    assert(mt_eq(task.result, hit.result) && shard->make_calls - attempts == 1);
    held[scenario] = task.result;
    mt_unpin(hit.result);
    mt_unpin(a);
    mt_unpin(b);
    for (unsigned i = 0; i < filler_count; i++)
      mt_unpin(fillers[i]);
  }
  mt_leave();
  backend_68mt_collect();
  mt_enter();
  for (unsigned i = 0; i < 5; i++) {
    assert(held[i].i == binary && !held[i].not &&robdd_var(held[i].r.binary) == (int)(6 + i));
    assert(mt_eq(robdd_high(held[i].r.binary), mt_table(UINT64_C(0x8888888888888888))));
    assert(mt_eq(robdd_low(held[i].r.binary), mt_table(UINT64_C(0xc0c0c0c0c0c0c0c0))));
    mt_unpin(held[i]);
  }
  mt_leave();
  backend_68mt_collect();
}
static void test_socket_policy_mt(void) {
  /* Sparse CPU IDs, SMT siblings and an unavailable core's first thread. */
  struct mt_cpu_topology cpus[] = {{3, 2, 10},    {5, 7, 20},    {65, 2, 11},  {129, 7, 21},
                                   {1537, 2, 10}, {1793, 7, 20}, {2048, 2, 11}};
  int order[7], socket;
  unsigned cores, logical;
  assert(!mt_order_socket(cpus, 7, order, &socket, &cores, &logical));
  assert(socket == 2 && cores == 2 && logical == 4);
  assert(order[0] == 3 && order[1] == 65 && order[2] == 1537 && order[3] == 2048);
  struct mt_cpu_topology physical[] = {{1, 2, 0}, {2, 2, 0},  {3, 2, 1}, {4, 2, 1},
                                       {9, 8, 0}, {13, 8, 1}, {31, 8, 2}};
  assert(!mt_order_socket(physical, 7, order, &socket, &cores, &logical));
  assert(socket == 8 && cores == 3 && logical == 3 && order[0] == 9 && order[1] == 13 &&
         order[2] == 31);
  struct mt_cpu_topology tie[] = {{2, 9, 0}, {8, 4, 0}};
  assert(!mt_order_socket(tie, 2, order, &socket, &cores, &logical) && socket == 4 &&
         order[0] == 8);
  assert(mt_order_socket(cpus, 0, order, &socket, &cores, &logical) == 3);
}
static void test_actual_affinity_mt(const cpu_set_t *incoming) {
  cpu_set_t caller;
  assert(!sched_getaffinity(0, sizeof(caller), &caller));
  assert(CPU_COUNT(&caller) == (int)(mt.workers < mt.socket_cpus ? mt.workers : mt.socket_cpus));
  assert(mt.socket_id >= 0 && mt.socket_cores && mt.socket_cores <= mt.socket_cpus);
  for (unsigned w = 0; w < mt.workers; w++) {
    int cpu = mt.worker_cpus[w], socket, core;
    assert(cpu < CPU_SETSIZE && CPU_ISSET(cpu, incoming) && CPU_ISSET(cpu, &caller));
    assert(mt_cpu_topology_value(cpu, "physical_package_id", &socket) && socket == mt.socket_id);
    assert(mt_cpu_topology_value(cpu, "core_id", &core));
    cpu_set_t actual;
    assert(!pthread_getaffinity_np(mt.threads[w], sizeof(actual), &actual));
    assert(CPU_COUNT(&actual) == 1 && CPU_ISSET(cpu, &actual));
    if (w < mt.socket_cores)
      for (unsigned previous = 0; previous < w; previous++) {
        int previous_core;
        assert(mt_cpu_topology_value(mt.worker_cpus[previous], "core_id", &previous_core));
        assert(core != previous_core);
      }
    if (w >= mt.socket_cpus)
      assert(cpu == mt.worker_cpus[w % mt.socket_cpus]);
  }
}
static void assert_original_affinity_mt(const cpu_set_t *expected) {
  cpu_set_t actual;
  assert(!sched_getaffinity(0, sizeof(actual), &actual));
  assert(CPU_EQUAL(expected, &actual));
}
/* Descendants have no explicit references: occupied state must survive GC. */
static void test_wide_domain_mt(void) {
  _Static_assert(sizeof(struct robdd_s) == 32, "16-bit variables preserve node size");
  _Static_assert(offsetof(struct robdd_s, variable) == 26, "variable uses padding");
  _Static_assert(offsetof(struct robdd_s, high_payload) == 8, "aligned high edge");
  _Static_assert(offsetof(struct robdd_s, low_payload) == 16, "aligned low edge");
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_enter();
  mt_bdd root = mt_table(UINT64_C(1) << 63);
  for (unsigned v = 6; v < 65536; ++v) {
    mt_bdd next = mt_make(v, root, mt_table(0), &ctx);
    assert(!atomic_load(&ctx.failed));
    mt_unpin(root);
    root = next;
  }
  assert(robdd_var(root.r.binary) == 65535 && robdd_refcount(root.r.binary) == 1);
  struct robdd_s *descendant = robdd_high(root.r.binary).r.binary;
  assert(robdd_var(descendant) == 65534 && !robdd_refcount(descendant) && mt_used(descendant));
  mt_leave();
  backend_68mt_collect();
  assert(mt_used(descendant) && !robdd_refcount(descendant));
  uintptr_t nodes, count;
  assert(backend_68mt_count_nodes(&root, &nodes) == COUNT_OK && nodes == 65530);
  int *domain = malloc(65536 * sizeof(*domain));
  assert(domain);
  for (unsigned i = 0; i < 65536; ++i)
    domain[i] = 65535 - (int)i;
  assert(mt_count_native(&root, domain, 65536, &count) == COUNT_OK && count == 1);
  assert(mt_count_native(&root, domain, 65535, &count) == COUNT_MISSING_VARIABLE);
  char decimal[79];
  assert(backend_68mt_count_exact(&root, domain, 1, decimal, &nodes) == COUNT_MISSING_VARIABLE);
  assert(!mt_node_native(65536, &root, &root));
  /* Every failed continuation/memo growth releases temporary budget. */
  backend_68mt_collect();
  size_t before = mt.used;
  for (int fault = 0; fault < 20; ++fault) {
    mt_fail_alloc_after = fault;
    mt_fail_alloc_persistent = 1;
    enum robdd_count_status status = backend_68mt_count_nodes(&root, &nodes);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    assert(status == COUNT_OK || status == COUNT_OUT_OF_MEMORY);
    assert(mt.used == before);
  }
  assert(backend_68mt_count_nodes(&root, &nodes) == COUNT_OK && nodes == 65530);
  const int faults[] = {0, 8, 24, 64, 128};
  int selected[] = {0};
  for (size_t i = 0; i < sizeof(faults) / sizeof(*faults); ++i) {
    mt_fail_alloc_after = faults[i];
    mt_fail_alloc_persistent = 1;
    void *result = mt_remove_native(&root, selected, 1);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    if (result)
      mt_destroy(result);
    backend_68mt_collect();
    size_t live = 0;
    for (struct mt_slab *slab = mt.slabs; slab; slab = slab->next)
      for (unsigned j = 0; j < MT_SLAB_N; ++j)
        live += !!mt_used(&slab->nodes[j]);
    assert(live == 65530 && robdd_refcount(root.r.binary) == 1);
  }
  int value = 0;
  void *restricted = backend_68mt_restrict(&root, selected, &value, 1);
  assert(restricted && mt_eq(*(mt_bdd *)restricted, mt_table(0)));
  mt_destroy(restricted);
  for (size_t i = 0; i < sizeof(faults) / sizeof(*faults); ++i) {
    mt_fail_alloc_after = faults[i];
    mt_fail_alloc_persistent = 1;
    int value = 1;
    void *result = backend_68mt_restrict(&root, selected, &value, 1);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    if (result)
      mt_destroy(result);
    backend_68mt_collect();
    size_t live = 0;
    for (struct mt_slab *slab = mt.slabs; slab; slab = slab->next)
      for (unsigned j = 0; j < MT_SLAB_N; ++j)
        live += !!mt_used(&slab->nodes[j]);
    assert(live == 65530 && robdd_refcount(root.r.binary) == 1);
  }
  mt_bdd truth = mt_table(UINT64_MAX), zero = mt_table(0);
  const void *sources[] = {&truth, &zero, &root};
  for (int fault = 0; fault <= 3; ++fault) {
    void *outputs[3] = {0};
    mt_fail_alloc_after = fault;
    mt_fail_alloc_persistent = 1;
    int success = backend_68mt_exists_many(&root, sources, 3, NULL, 0, outputs);
    mt_fail_alloc_after = -1;
    mt_fail_alloc_persistent = 0;
    assert(success == (fault == 3));
    if (success) {
      assert(mt_eq(*(mt_bdd *)outputs[0], root));
      assert(mt_eq(*(mt_bdd *)outputs[1], zero));
      assert(mt_eq(*(mt_bdd *)outputs[2], root));
      for (unsigned i = 0; i < 3; ++i)
        mt_destroy(outputs[i]);
    } else
      for (unsigned i = 0; i < 3; ++i)
        assert(!outputs[i]);
    backend_68mt_collect();
    assert(robdd_refcount(root.r.binary) == 1);
  }
  const void *failing_sources[] = {&zero, &truth};
  void *failed_outputs[2] = {0};
  mt_fail_alloc_after = 1;
  mt_fail_alloc_persistent = 1;
  int batch_success = backend_68mt_exists_many(&root, failing_sources, 2,
                                               selected, 1, failed_outputs);
  mt_fail_alloc_after = -1;
  mt_fail_alloc_persistent = 0;
  assert(!batch_success && !failed_outputs[0] && !failed_outputs[1]);
  backend_68mt_collect();
  assert(robdd_refcount(root.r.binary) == 1);
  mt_enter();
  mt_unpin(root);
  mt_leave();
  free(domain);
  backend_68mt_collect();
}

static void test_fused_projection_failures_mt(void) {
  backend_68mt_collect();
  mt_enter();
  struct mt_context ctx;
  mt_context_init(&ctx, NULL, 0);
  mt_bdd truth=mt_table(UINT64_MAX), zero=mt_table(0);
  mt_bdd x=mt_make(10,truth,zero,&ctx), y=mt_make(12,truth,zero,&ctx);
  mt_bdd a=mt_make(14,x,zero,&ctx), assigned=mt_make(14,zero,truth,&ctx);
  mt_leave();
  int vars[]={14};
  void *expected=backend_68mt_project_assign(&a,&truth,&assigned,&zero,vars,1,&(int){0});
  assert(expected);
  for (int fault=0;fault<8;++fault) {
    for (unsigned except=0;except<2;++except) {
      int unsupported=0;
      mt_fail_alloc_after=fault;
      mt_fail_alloc_persistent=1;
      void *result=backend_68mt_project_assign(&a,&truth,&assigned,except?&y:&zero,
                                                 vars,1,&unsupported);
      mt_fail_alloc_after=-1;
      mt_fail_alloc_persistent=0;
      assert(!unsupported);
      if (result) {
        for (unsigned bits=0;bits<32768;bits+=17)
          assert(evaluate_mt(*(mt_bdd *)result,bits)==
                 (evaluate_mt(*(mt_bdd *)expected,bits) && (!except || !evaluate_mt(y,bits))));
        mt_destroy(result);
      }
      backend_68mt_collect();
      assert(mt.used<=mt.limit);
    }
  }
  mt_destroy(expected);
  mt_enter();
  mt_unpin(a);mt_unpin(assigned);mt_unpin(x);mt_unpin(y);
  mt_leave();
  backend_68mt_collect();
}

static void test_c68mt(unsigned workers) {
  cpu_set_t incoming;
  assert(!sched_getaffinity(0, sizeof(incoming), &incoming));
  test_socket_policy_mt();
  mt_fail_getaffinity = 1;
  assert(backend_68mt_init(workers, 16) == 3);
  mt_fail_getaffinity = 0;
  assert(!mt.initialized && !mt.used);
  assert_original_affinity_mt(&incoming);
  unsigned calls = mt_getaffinity_calls;
  mt_grow_affinity_mask = 1;
  mt_fail_affinity_after = 0;
  assert(backend_68mt_init(workers, 16) == 3);
  mt_fail_affinity_after = -1;
  assert(mt_getaffinity_calls == calls + 2 && !mt.used);
  assert_original_affinity_mt(&incoming);
  for (unsigned fault = 0; fault <= workers; fault++) {
    mt_fail_affinity_after = (int)fault;
    assert(backend_68mt_init(workers, 16) == 3);
    mt_fail_affinity_after = -1;
    assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
    assert_original_affinity_mt(&incoming);
  }
  assert(backend_68mt_init(0, 16) == 1);
  assert(backend_68mt_init(workers, 3) == 1);
  const char *metrics_setting = getenv("ROBDD_C68MT_METRICS");
  int allocation_count = metrics_setting && !strcmp(metrics_setting, "1") ? 7 : 6;
  for (int fault = 0; fault < allocation_count; fault++) {
    mt_fail_alloc_after = fault;
    assert(backend_68mt_init(workers, 16) == 2);
    mt_fail_alloc_after = -1;
    assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
    assert_original_affinity_mt(&incoming);
  }
  for (unsigned fault = 0; fault < workers; fault++) {
    mt_fail_cond_after = (int)fault;
    assert(backend_68mt_init(workers, 16) == 2);
    mt_fail_cond_after = -1;
    assert(!mt.initialized && !mt.used && !mt.worker_wakes_ready && !mt.worker_wakes);
    assert_original_affinity_mt(&incoming);
  }
  unsigned mutex_faults[] = {0, 1, 2, 3, 4, 63};
  for (unsigned i = 0; i < sizeof(mutex_faults) / sizeof(*mutex_faults); i++) {
    mt_fail_mutex_after = (int)mutex_faults[i];
    assert(backend_68mt_init(workers, 16) == 2);
    mt_fail_mutex_after = -1;
    assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
    assert_original_affinity_mt(&incoming);
  }
  mt_fail_thread_after = workers > 1 ? 1 : 0;
  assert(backend_68mt_init(workers, 16) == 2);
  mt_fail_thread_after = -1;
  assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
  assert_original_affinity_mt(&incoming);
  assert(backend_68mt_init(workers, 16) == 0);
  test_actual_affinity_mt(&incoming);
  test_cache_alignment_mt();
  assert(backend_68mt_init(workers, 16) == 0);
  assert(backend_68mt_init(workers + 1, 16) == 1);
  unsigned broadcasts = mt_probe_world_broadcasts;
  mt_enter();
  mt_leave();
  assert(mt_probe_world_broadcasts == broadcasts); /* no GC coordinator to notify */
  test_join_selection_mt();
#if MT_JOIN_POLICY >= 3
  test_targeted_notifications_mt();
  test_parked_join_mt();
#endif
#if MT_ADAPTIVE_SPLIT
  test_worker_batching_mt();
#endif
  test_local_intern_mt();
  test_task_reservations_mt();
  test_deep_join_mt();
  test_failed_cache_mt();
  test_cache_hash_collisions_mt();
  test_unique_fingerprints_mt();
  test_compact_layout_mt();
  test_cache_rehash_ownership_mt();
  test_local_rotation_mt();
  test_empty_old_recovery_mt();
  test_recent_pressure_gc_mt();
  test_cache_tombstones_mt();
  test_cache_compaction_mt();
  test_deadlines_mt();
  test_cache_context_mt();
  test_cache_locks_mt();
  test_transform_hash_pressure_mt();
  test_transforms_mt();
  test_swap_adjacent_mt();
  test_parallel_walks_mt();
  test_exact_count_mt();
  test_count_memo_purge_mt();
  test_count_concurrent_gc_mt();
  test_wide_domain_mt();
  test_fused_projection_failures_mt();
  mt_enter();
  mt_bdd a = build_mt(19, 17), b = build_mt(19, 947);
  mt_leave();
  void *out = mt_and_native(&a, &b);
  assert(out);
  mt_bdd expected = *(mt_bdd *)out;
  for (uint64_t bits = 0; bits < 4096; bits++)
    assert(evaluate_mt(expected, bits) == (evaluate_mt(a, bits) & evaluate_mt(b, bits)));
  test_dispatch_mt(a, b, expected);
  const void *values[] = {&a, &b, &a, &b, &a, &b, &a, &b};
  void *multi = mt_multi_native(values, 8);
  assert(multi && mt_eq(*(mt_bdd *)multi, expected));
  mt_destroy(multi);
  int vars[] = {0, 5, 6, 18};
  void *flipped = mt_flip_native(&a, vars, 4);
  assert(flipped);
  for (uint64_t bits = 0; bits < 4096; bits++)
    assert(evaluate_mt(*(mt_bdd *)flipped, bits) == evaluate_mt(a, bits ^ UINT64_C(0x40061)));
  mt_destroy(flipped);
  pthread_t clients[4];
  pthread_barrier_t barrier;
  assert(!pthread_barrier_init(&barrier, NULL, 4));
  struct same_triplet_mt same[4];
  for (unsigned i = 0; i < 4; i++) {
    same[i] = (struct same_triplet_mt){.barrier = &barrier, .a = a, .b = b};
    assert(!pthread_create(&clients[i], NULL, same_triplet_mt, &same[i]));
  }
  for (unsigned i = 0; i < 4; i++)
    assert(!pthread_join(clients[i], NULL));
  for (unsigned i = 0; i < 4; i++)
    assert(mt_eq(*(mt_bdd *)same[0].result, *(mt_bdd *)same[i].result));
  for (unsigned i = 0; i < 4; i++)
    mt_destroy(same[i].result);
  pthread_barrier_destroy(&barrier);
  backend_68mt_collect();
  mt_enter();
  struct mt_context high_ctx;
  mt_context_init(&high_ctx, NULL, 0);
  mt_bdd high_a = mt_make(MT_PARALLEL_THRESHOLD + 1, a, b, &high_ctx),
         high_b = mt_make(MT_PARALLEL_THRESHOLD + 2, b, a, &high_ctx);
  assert(!atomic_load(&high_ctx.failed));
  mt_leave();
  void *high_and = mt_and_native(&high_a, &high_b);
  assert(high_and);
  mt_enter();
  size_t concurrent_limit = mt.limit;
  /* Leave room for the 10% global reserve even with sixteen worker stacks.
     The mandatory-allocation exhaustion test below uses a separate 256 KiB
     allowance; this phase exercises concurrent GC and forked operations. */
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 8 * 1024 * 1024;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  struct concurrent_mt data[4];
  for (int i = 0; i < 4; i++) {
    data[i] = (struct concurrent_mt){high_a, high_b, *(mt_bdd *)high_and, i % 2};
    assert(!pthread_create(&clients[i], NULL, concurrent_mt, &data[i]));
  }
  for (int i = 0; i < 4; i++)
    assert(!pthread_join(clients[i], NULL));
  mt_enter();
  pthread_mutex_lock(&mt.memory_lock);
  assert(mt.used <= mt.limit);
  mt.limit = concurrent_limit;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  mt_destroy(high_and);
  mt_enter();
  mt_unpin(high_a);
  mt_unpin(high_b);
  mt_leave();
  /* Same triplet, built concurrently by the clients, remains canonical. */
  void *again = mt_and_native(&a, &b);
  assert(again && mt_eq(expected, *(mt_bdd *)again));
  mt_destroy(again);
  size_t length = backend_68mt_stats(NULL, 0);
  uint64_t *stats = calloc(length, sizeof(*stats));
  assert(stats);
  backend_68mt_stats(stats, length);
  const unsigned lock_width = (MT_CACHE_COUNT + 1) * 3;
  size_t tail = 16 + mt.segments * (16 + MT_CACHE_COUNT * 9) + mt.workers * 2;
  assert(stats[tail + 4] >= stats[7] && stats[tail + 5] <= stats[tail + 4]);
  assert(stats[0] <= stats[2] && stats[1] <= stats[2] && stats[4] > 0 && stats[9] > 0);
  size_t details = tail + 6, locks = details + 2, activities = locks + mt.segments * lock_width;
  assert(stats[details] == 5 && stats[details + 1] == mt.metrics_enabled);
  for (unsigned i = 0; i < mt.segments; i++) {
    uint64_t total = 0;
    for (unsigned table = 0; table <= MT_CACHE_COUNT; table++) {
      size_t p = locks + i * lock_width + table * 3;
      total += stats[p];
      assert(stats[p + 2] <= stats[p]);
      if (!stats[p + 1])
        assert(!stats[p] && !stats[p + 2]);
    }
    assert(total == stats[16 + i * 16 + 6]);
  }
  uint64_t work = 0;
  for (unsigned lane = 0; lane <= mt.workers; lane++) {
    size_t p = activities + lane * (MT_METRIC_COUNT + 2);
    assert(stats[p + MT_PREFLIGHT_HITS] <= stats[p + MT_PREFLIGHT_LOOKUPS]);
    assert(stats[p + MT_PREFLIGHT_LOOKUPS] <= stats[p + MT_PREFLIGHT_CALLS]);
    for (unsigned k = 0; k < MT_METRIC_COUNT; k++) {
      work += stats[p + k];
      if (!mt.metrics_enabled)
        assert(!stats[p + k]);
    }
  }
  if (mt.metrics_enabled)
    assert(work > 0 && stats[activities + MT_MAKE_CALLS] > 0);
  size_t contexts = activities + (mt.workers + 1) * (MT_METRIC_COUNT + 2);
  for (unsigned op = 0; op < MT_CACHE_COUNT - 1; op++)
    assert(stats[contexts + op * 4] >= stats[contexts + op * 4 + 1]);
  size_t placement = contexts + 4 * (MT_CACHE_COUNT - 1);
  assert(stats[placement] == (uint64_t)mt.socket_id && stats[placement + 1] == mt.socket_cores &&
         stats[placement + 2] == mt.socket_cpus);
  for (unsigned w = 0; w < mt.workers; w++)
    assert(stats[placement + 3 + w] == (uint64_t)mt.worker_cpus[w]);

  for (unsigned w = 0; w < mt.workers; w++)
    assert(stats[placement + 3 + mt.workers + w] ==
           (mt.worker_metrics ? mt.worker_metrics[w].local_interned : 0));

  /* Hold enough distinct roots to exhaust a deliberately small remaining
     budget. Collection must fail cleanly instead of exceeding the limit. */
  mt_enter();
  size_t original_limit = mt.limit;
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used + 256 * 1024;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_bdd roots[32768];
  unsigned count = 0;
  struct mt_context pressure;
  mt_context_init(&pressure, NULL, 0);
  while (count < 32768) {
    mt_bdd value = mt_make(25, mt_table((uint64_t)count + 2), a, &pressure);
    if (atomic_load(&pressure.failed))
      break;
    roots[count++] = value;
  }
  assert(count > 0 && count < 32768 && atomic_load(&pressure.failed));
  for (unsigned i = 0; i < count; i++)
    mt_unpin(roots[i]);
  pthread_mutex_lock(&mt.memory_lock);
  assert(mt.used <= mt.limit);
  mt.limit = original_limit;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  backend_68mt_collect();
  /* A retained root survives mandatory allocation failures and GC. */
  mt_enter();
  size_t saved = mt.limit;
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  void *impossible = mt_alloc(saved);
  assert(!impossible);
  assert(evaluate_mt(expected, 42) == (evaluate_mt(a, 42) & evaluate_mt(b, 42)));
  pthread_mutex_lock(&mt.memory_lock);
  mt.limit = saved;
  pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  mt_enter();
  pthread_mutex_lock(&mt.slab_lock);
  uint64_t saved_uid = mt.next_uid;
  mt.next_uid = UINT64_MAX;
  pthread_mutex_unlock(&mt.slab_lock);
  assert(!mt_node_native(32, &a, &b));
  pthread_mutex_lock(&mt.slab_lock);
  mt.next_uid = saved_uid;
  pthread_mutex_unlock(&mt.slab_lock);
  mt_leave();
  mt_destroy(out);
  mt_enter();
  mt_unpin(a);
  mt_unpin(b);
  mt_leave();
  backend_68mt_collect();
  backend_68mt_stats(stats, length);
  assert(stats[15] == 0);
  free(stats);
}
#ifdef C68MT_STANDALONE
int main(int argc, char **argv) {
  test_c68mt(argc > 1 ? (unsigned)atoi(argv[1]) : 4);
  return 0;
}
#else
#include <caml/memory.h>
#include <caml/mlvalues.h>
CAMLprim value caml_test_c68mt(value unit) {
  CAMLparam1(unit);
  test_c68mt(4);
  CAMLreturn(Val_unit);
}
#endif
