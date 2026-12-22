/* C68MT concurrency state. Representation is defined in c68mt/engine.inc;
   algorithms live in c68mt/operations.inc. No alternative BDD type is defined here. */
/* Internal comparison builds: 0 original; 1 focused help; 2 short retries;
   3 event-driven joins (default); 4 experimental lowest-variable priority. */
#ifndef MT_JOIN_POLICY
#define MT_JOIN_POLICY 3
#endif
_Static_assert(MT_JOIN_POLICY >= 0 && MT_JOIN_POLICY <= 4, "invalid join policy");
/* 0 reconstructs the former fixed-depth splitter for comparisons. */
#ifndef MT_ADAPTIVE_SPLIT
#define MT_ADAPTIVE_SPLIT 1
#endif
_Static_assert(!MT_ADAPTIVE_SPLIT || MT_JOIN_POLICY >= 3,
               "adaptive splitting requires event-driven joins");
#ifndef MT_CACHE_LINE
#define MT_CACHE_LINE 64u
#endif
_Static_assert(MT_CACHE_LINE >= sizeof(pthread_mutex_t) && !(MT_CACHE_LINE & (MT_CACHE_LINE - 1)),
               "cache line alignment");
#define MT_SLAB_N 256
#define MT_STACK (2u * 1024 * 1024)
#ifndef MT_PARALLEL_THRESHOLD
#define MT_PARALLEL_THRESHOLD 30
#endif
struct mt_slab {
  struct mt_slab *next;
  struct robdd_s nodes[MT_SLAB_N];
};
/* Three alignment bits reject most collisions before touching a cold node.
   They come from the high hash bits, rather than the low shard/bucket prefix.
   Real BDD pointers remain untagged; only the unique table stores these words. */
#define MT_UNIQUE_TAG_MASK ((uintptr_t)7)
_Static_assert(_Alignof(struct robdd_s) >= 8, "unique-table pointer alignment");
_Static_assert(sizeof(uintptr_t) == sizeof(struct robdd_s *), "one-word unique slot");
struct mt_unique {
  uintptr_t *slots;
  size_t cap, count;
};
static inline uintptr_t mt_unique_pack(struct robdd_s *node, uint64_t hash) {
  assert(!((uintptr_t)node & MT_UNIQUE_TAG_MASK));
  return (uintptr_t)node | (uintptr_t)(hash >> 61);
}
static inline struct robdd_s *mt_unique_node(uintptr_t slot) {
  return (struct robdd_s *)(slot & ~MT_UNIQUE_TAG_MASK);
}
struct mt_key {
  uint64_t a, b;
  unsigned tags, op;
};
/* Operation is implicit in the selected cache. Store result flags alongside
   the slot state, rather than the seven padding bytes of a public value. */
struct mt_entry {
  /* Reject an empty slot or mismatching hash from this 16-byte prefix. */
  uint64_t hash;
  unsigned used : 2;
  unsigned result_flags : 2;
  unsigned reserved : 28;
  unsigned tags;
  uint64_t a, b;
  union robdd_content result_payload;
};
_Static_assert(sizeof(struct mt_key) == 24, "compact cache key");
_Static_assert(sizeof(struct mt_entry) == 40, "compact cache entry");
_Static_assert(offsetof(struct mt_entry, a) == 16, "compact hash/state prefix");
static inline mt_bdd mt_entry_result(const struct mt_entry *entry) {
  return (mt_bdd){.r = entry->result_payload, .flags = entry->result_flags};
}
struct mt_generation {
  struct mt_entry *slots;
  size_t cap, count;
};
struct mt_cache {
  _Alignas(MT_CACHE_LINE) pthread_mutex_t lock;
  struct mt_generation recent, old;
  uint64_t hits_new, hits_old, misses, promotions, rotations, evictions, wait_ns, lock_contentions,
      max_wait_ns;
};
/* Contexts share the existing segmented result tables. Only the exact
   parameter masks are allocated per context, within a separate soft budget. */
#define MT_CONTEXT_INITIAL 4u
#define MT_CONTEXT_SLOTS 256u
#define MT_CONTEXT_DISABLED ((1u << 28) - 1)
struct mt_context_slot {
  uint64_t *bits;
  unsigned words, capacity;
  uint64_t touched;
};
struct mt_cache_context {
  pthread_mutex_t entry_lock;
  struct mt_context_slot slots[MT_CONTEXT_SLOTS];
  _Atomic unsigned active;
  unsigned capacity, count, prefix_count;
  /* Small roots use one array access. Larger roots use a short sorted
     sequence of first differing axes, never a scan of all contexts. */
  uint16_t low_context[256], prefix_slot[MT_CONTEXT_SLOTS];
  unsigned prefix_end[MT_CONTEXT_SLOTS];
  size_t bytes;
  uint64_t clock;
  uint64_t comparisons, changes, cleared_entries, clear_ns;
  uint64_t replacements, refused;
};
enum { MT_CACHE_AND, MT_CACHE_EXISTS, MT_CACHE_POLARITY, MT_CACHE_EXISTS_FLIP, MT_CACHE_ASSIGN, MT_CACHE_COUNT };
struct mt_shard {
  pthread_mutex_t lock;
  struct mt_unique unique;
  struct mt_cache cache[MT_CACHE_COUNT];
  uint64_t make_calls, unique_hits, inserts, probes, max_probe, wait_ns, lock_contentions,
      max_wait_ns;
};
_Static_assert(_Alignof(struct mt_cache) == MT_CACHE_LINE &&
                   sizeof(struct mt_cache) % MT_CACHE_LINE == 0,
               "separate cache lines");
_Static_assert(_Alignof(struct mt_shard) == MT_CACHE_LINE &&
                   sizeof(struct mt_shard) % MT_CACHE_LINE == 0,
               "aligned segment stride");
_Static_assert(offsetof(struct mt_shard, cache) % MT_CACHE_LINE == 0, "aligned cache array");
/* Adaptive: tasks counts queued recursive tasks; executing tasks return their
   slot on claim. Suspended parent frames live on the separately bounded stack.
   Legacy comparison: tasks counts all in-flight recursive tasks. */
struct mt_deadline_scope;
struct mt_context {
  struct mt_deadline_scope *deadline;
  uint64_t vars[4], flip[4];
  const int *selected;
  size_t selected_count;
  const uint64_t *wide_flip;
  const uint64_t *fixed_mask, *fixed_values;
  unsigned fixed_words;
  unsigned flip_words, minimum_selected, sorted;
  _Atomic unsigned tasks;
  _Atomic int failed;
  unsigned limited;
  _Atomic unsigned remaining;
};
static _Thread_local struct mt_context *mt_current_context;
static _Thread_local unsigned mt_current_depth;
static _Thread_local uintptr_t mt_stack_anchor;
/* Detailed counters are optional. Workers write private lanes while active;
   external callers use atomic counters. Padding keeps the lanes apart. */
struct mt_activity {
  uint64_t counters[MT_METRIC_COUNT], pool_waits, pool_wait_ns, pool_wait_started, local_interned;
  unsigned char padding[56];
};
struct mt_worker_stats {
  uint64_t tasks, cpu_ns, uid_next, uid_end;
  struct robdd_s *local_free;
};
struct mt_worker_wake {
  _Alignas(MT_CACHE_LINE) pthread_cond_t condition;
  unsigned sleeping; /* protected by pool_lock; cleared when notified */
};
struct mt_task {
  struct mt_task *next;
  mt_bdd a, b, result;
  const void *const *values;
  size_t length;
  unsigned op, depth, root, multi, target, priority;
  struct mt_context *ctx;
  mt_bdd (*walk)(void *, mt_bdd);
  void *walk_context;
  _Atomic int done;
};
/* Each parked join owns its condition and registers only while pool_lock is
   held. The record lives on the waiting thread's stack, outside the GC world. */
struct mt_join_waiter {
  struct mt_join_waiter *next;
  struct mt_task *task;
  struct mt_context *ctx;
  pthread_cond_t condition;
  unsigned can_help, minimum_depth, notified;
};
/* Temporary numeric memos may participate in full recovery. Registration
   uses world_lock; callbacks run only after every mutator has parked. */
struct mt_reclaimable {
  struct mt_reclaimable *next;
  void (*purge)(struct mt_reclaimable *);
};
static struct {
  pthread_mutex_t init_lock, memory_lock, world_lock, pool_lock, slab_lock;
  pthread_cond_t world_cond, completion_cond;
  struct mt_join_waiter *waiters;
  struct mt_reclaimable *reclaimables;
  unsigned join_waiters;
  size_t limit, used, peak, stack_bytes;
  unsigned workers, segments, segment_shift, split_depth, initialized, stopping;
  unsigned active, recovery_full;
  _Atomic unsigned collecting, seeking;
  struct mt_shard *shards;
  void *shards_storage;
  struct mt_cache_context cache_context[MT_CACHE_COUNT - 1];
  pthread_t *threads;
  struct mt_worker_stats *worker_stats;
  struct mt_worker_wake *worker_wakes;
  void *worker_wakes_storage;
  unsigned worker_wakes_ready;
  struct mt_activity *worker_metrics;
  int *worker_cpus;
  int socket_id;
  unsigned socket_cores, socket_cpus;
  _Atomic uint64_t caller_metrics[MT_METRIC_COUNT];
  unsigned metrics_enabled;
  struct mt_task *queue;
  size_t queued, queue_cap;
  struct mt_slab *slabs;
  struct robdd_s *free_nodes;
  uint64_t next_uid;
  uint64_t refused, collections, purges_old, purges_new, gc_ns, reclaimed;
  uint64_t recovery_pause_ns, recovery_wait_ns;
  _Atomic uint64_t tasks, helped, duplicate, operations;
  _Atomic uint64_t batch_calls, batch_sources, assign_calls, assign_except_calls, rename_calls, bounded_flip_calls;
  /* Allocated old generations, including empty tables with tombstones.
     Updated only when attaching/detaching a generation, never on cache hits. */
  _Atomic size_t old_generations;
  /* Optional recovery may collect once without progress. Retry after
     mandatory allocations or net cache growth, not on every cache miss. */
  _Atomic uint64_t recovery_progress_bytes, cache_gc_retry_after;
} mt = {.cache_context = {{.entry_lock = PTHREAD_MUTEX_INITIALIZER},
                          {.entry_lock = PTHREAD_MUTEX_INITIALIZER},
                          {.entry_lock = PTHREAD_MUTEX_INITIALIZER},
                          {.entry_lock = PTHREAD_MUTEX_INITIALIZER}},
        .init_lock = PTHREAD_MUTEX_INITIALIZER,
        .memory_lock = PTHREAD_MUTEX_INITIALIZER,
        .world_lock = PTHREAD_MUTEX_INITIALIZER,
        .pool_lock = PTHREAD_MUTEX_INITIALIZER,
        .slab_lock = PTHREAD_MUTEX_INITIALIZER,
        .world_cond = PTHREAD_COND_INITIALIZER,
        .completion_cond = PTHREAD_COND_INITIALIZER};
static _Thread_local unsigned mt_entered;
static _Thread_local unsigned mt_worker_id;
static _Thread_local unsigned mt_metrics_active;
