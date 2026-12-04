/* C68MT concurrency support. ROBDD representation and algorithms live in
   robdd_68mt.c, copied from robdd_68.c; this file owns no alternative BDD type. */
/* Internal comparison builds: 0 original; 1 focused help; 2 short retries;
   3 event-driven joins (default); 4 experimental lowest-variable priority. */
#ifndef MT_JOIN_POLICY
#define MT_JOIN_POLICY 3
#endif
_Static_assert(MT_JOIN_POLICY>=0 && MT_JOIN_POLICY<=4,"invalid join policy");
/* 0 reconstructs the former fixed-depth splitter for comparisons. */
#ifndef MT_ADAPTIVE_SPLIT
#define MT_ADAPTIVE_SPLIT 1
#endif
_Static_assert(!MT_ADAPTIVE_SPLIT || MT_JOIN_POLICY>=3,"adaptive splitting requires event-driven joins");
#ifndef MT_CACHE_LINE
#define MT_CACHE_LINE 64u
#endif
_Static_assert(MT_CACHE_LINE>=sizeof(pthread_mutex_t) && !(MT_CACHE_LINE&(MT_CACHE_LINE-1)),"cache line alignment");
#define MT_SLAB_N 256
#define MT_STACK (2u * 1024 * 1024)
#ifndef MT_PARALLEL_THRESHOLD
#define MT_PARALLEL_THRESHOLD 30
#endif
struct mt_slab { struct mt_slab *next; struct robdd_s nodes[MT_SLAB_N]; };
/* Three alignment bits reject most collisions before touching a cold node.
   They come from the high hash bits, rather than the low shard/bucket prefix.
   Real BDD pointers remain untagged; only the unique table stores these words. */
#define MT_UNIQUE_TAG_MASK ((uintptr_t)7)
_Static_assert(_Alignof(struct robdd_s)>=8,"unique-table pointer alignment");
_Static_assert(sizeof(uintptr_t)==sizeof(struct robdd_s *),"one-word unique slot");
struct mt_unique { uintptr_t *slots; size_t cap, count; };
static inline uintptr_t mt_unique_pack(struct robdd_s *node,uint64_t hash) {
  assert(!((uintptr_t)node&MT_UNIQUE_TAG_MASK));
  return (uintptr_t)node|(uintptr_t)(hash>>61);
}
static inline struct robdd_s *mt_unique_node(uintptr_t slot) {
  return (struct robdd_s *)(slot&~MT_UNIQUE_TAG_MASK);
}
struct mt_key { uint64_t a, b; unsigned tags, op; };
/* Operation is implicit in the selected cache. Store result flags alongside
   the slot state, rather than the seven padding bytes of a public value. */
struct mt_entry {
  /* Reject an empty slot or mismatching hash from this 16-byte prefix. */
  uint64_t hash;
  unsigned used : 2;
  unsigned result_flags : 2;
  unsigned reserved : 28;
  unsigned tags;
  uint64_t a,b; union robdd_content result_payload;
};
_Static_assert(sizeof(struct mt_key)==24,"compact cache key");
_Static_assert(sizeof(struct mt_entry)==40,"compact cache entry");
_Static_assert(offsetof(struct mt_entry,a)==16,"compact hash/state prefix");
static inline mt_bdd mt_entry_result(const struct mt_entry *entry) {
  return (mt_bdd){.r=entry->result_payload,.flags=entry->result_flags};
}
struct mt_generation { struct mt_entry *slots; size_t cap, count; };
struct mt_cache {
  _Alignas(MT_CACHE_LINE) pthread_mutex_t lock;
  struct mt_generation recent, old;
  uint64_t hits_new,hits_old,misses,promotions,rotations,evictions,wait_ns,lock_contentions,max_wait_ns;
};
/* Compared once at the external call boundary, never in a cache entry. */
struct mt_cache_context {
  pthread_mutex_t entry_lock; uint64_t vars[4],flip[4]; unsigned valid;
  uint64_t comparisons,changes,cleared_entries,clear_ns;
};
enum { MT_CACHE_AND, MT_CACHE_EXISTS, MT_CACHE_POLARITY, MT_CACHE_EXISTS_FLIP, MT_CACHE_COUNT };
struct mt_shard {
  pthread_mutex_t lock;
  struct mt_unique unique;
  struct mt_cache cache[MT_CACHE_COUNT];
  uint64_t make_calls, unique_hits, inserts, probes, max_probe, wait_ns,lock_contentions,max_wait_ns;
};
_Static_assert(_Alignof(struct mt_cache)==MT_CACHE_LINE && sizeof(struct mt_cache)%MT_CACHE_LINE==0,"separate cache lines");
_Static_assert(_Alignof(struct mt_shard)==MT_CACHE_LINE && sizeof(struct mt_shard)%MT_CACHE_LINE==0,"aligned segment stride");
_Static_assert(offsetof(struct mt_shard,cache)%MT_CACHE_LINE==0,"aligned cache array");
/* Adaptive: tasks counts queued recursive tasks; executing tasks return their
   slot on claim. Suspended parent frames live on the separately bounded stack.
   Legacy comparison: tasks counts all in-flight recursive tasks. */
struct mt_context {
  uint64_t vars[4],flip[4]; unsigned below[256]; _Atomic unsigned tasks; _Atomic int failed;
  unsigned limited; _Atomic unsigned remaining;
};
static _Thread_local struct mt_context *mt_current_context;
static _Thread_local unsigned mt_current_depth;
static _Thread_local uintptr_t mt_stack_anchor;
/* Detailed counters are optional. Workers write private lanes while active;
   external callers use atomic counters. Padding keeps the lanes apart. */
struct mt_activity {
  uint64_t counters[MT_METRIC_COUNT],pool_waits,pool_wait_ns,pool_wait_started,local_interned;
  unsigned char padding[56];
};
struct mt_worker_stats { uint64_t tasks, cpu_ns, uid_next, uid_end; struct robdd_s *local_free; };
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
  mt_bdd (*walk)(void *,mt_bdd);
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
  struct mt_cache_context cache_context[MT_CACHE_COUNT-1];
  pthread_t *threads;
  struct mt_worker_stats *worker_stats;
  struct mt_worker_wake *worker_wakes;
  void *worker_wakes_storage;
  unsigned worker_wakes_ready;
  struct mt_activity *worker_metrics;
  int *worker_cpus;
  int socket_id; unsigned socket_cores, socket_cpus;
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
  /* Allocated old generations, including empty tables with tombstones.
     Updated only when attaching/detaching a generation, never on cache hits. */
  _Atomic size_t old_generations;
  /* Optional recovery may collect once without progress. Retry after
     mandatory allocations or net cache growth, not on every cache miss. */
  _Atomic uint64_t recovery_progress_bytes, cache_gc_retry_after;
} mt = {
  .cache_context={{.entry_lock=PTHREAD_MUTEX_INITIALIZER},{.entry_lock=PTHREAD_MUTEX_INITIALIZER},
                  {.entry_lock=PTHREAD_MUTEX_INITIALIZER}},
  .init_lock=PTHREAD_MUTEX_INITIALIZER, .memory_lock=PTHREAD_MUTEX_INITIALIZER,
  .world_lock=PTHREAD_MUTEX_INITIALIZER, .pool_lock=PTHREAD_MUTEX_INITIALIZER,
  .slab_lock=PTHREAD_MUTEX_INITIALIZER, .world_cond=PTHREAD_COND_INITIALIZER,
  .completion_cond=PTHREAD_COND_INITIALIZER
};
static _Thread_local unsigned mt_entered;
static _Thread_local unsigned mt_worker_id;
static _Thread_local unsigned mt_metrics_active;
static uint64_t mt_now(void) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec*1000000000 + t.tv_nsec;
}
static inline void mt_metric_add(enum mt_metric metric,uint64_t amount) {
  if(!mt_metrics_active) return;
  if(mt_worker_id) mt.worker_metrics[mt_worker_id-1].counters[metric]+=amount;
  else atomic_fetch_add_explicit(&mt.caller_metrics[metric],amount,memory_order_relaxed);
}
static mt_bdd mt_table(uint64_t bits) { return robdd_of_table(bits); }
/* Bits 0, 2 and 4 select the adjacent pairs within the six-variable table. */
static inline uint64_t mt_swap_table_pair(uint64_t bits,uint64_t mask,unsigned shift) {
  uint64_t changed=(bits^(bits>>shift))&mask;
  return bits^changed^(changed<<shift);
}
static inline uint64_t mt_swap_table_pairs(uint64_t bits,unsigned pairs) {
  if(pairs&1) bits=mt_swap_table_pair(bits,UINT64_C(0x2222222222222222),1);
  if(pairs&4) bits=mt_swap_table_pair(bits,UINT64_C(0x00f000f000f000f0),4);
  if(pairs&16) bits=mt_swap_table_pair(bits,UINT64_C(0x00000000ffff0000),16);
  return bits;
}
static mt_bdd mt_not(mt_bdd a) { return not(a); }
static int mt_eq(mt_bdd a,mt_bdd b) { return robdd_eq(a,b); }
static void mt_pin(mt_bdd a) { retain(a); }
static void mt_unpin(mt_bdd a) { release(a); }
/* A live node uses only its two tag bits for logical child values. The two
   unused bits below belong to its parent node, not to the child reference.
   MARK is touched only while all mutators are stopped; PUBLISHED is immutable
   after insertion. Neither changes a child's table/binary or negation tag. */
#define MT_MARK 4u
#define MT_PUBLISHED 8u
static int mt_used(const struct robdd_s *n) { return atomic_load(&n->nref_var)!=0; }
static int mt_marked(const struct robdd_s *n) { return !!(n->high_flags&MT_MARK); }
static int mt_published(const struct robdd_s *n) { return !!(n->high_flags&MT_PUBLISHED); }
/* Unused slots overlay the low edge, as C68 NOMALLOC overlays free nodes. */
static struct robdd_s *mt_next(const struct robdd_s *n) { return n->low_payload.binary; }
static void mt_set_next(struct robdd_s *n,struct robdd_s *next) { n->low_payload.binary=next; }
static mt_bdd mt_copy(mt_bdd a) { mt_pin(a); return a; }
static uint64_t mt_mix(uint64_t x) {
  x+=UINT64_C(0x9e3779b97f4a7c15); x=(x^(x>>30))*UINT64_C(0xbf58476d1ce4e5b9);
  x=(x^(x>>27))*UINT64_C(0x94d049bb133111eb); return x^(x>>31);
}
static uint64_t mt_identity(mt_bdd a) { return a.i==binary ? a.r.binary->uid : a.r.table; }
static unsigned mt_tag(mt_bdd a) { return a.i==binary ? 2+a.not : 0; }
static uint64_t mt_bdd_hash(mt_bdd a) { return mt_mix(mt_identity(a)) ^ mt_mix(mt_tag(a)); }
static uint64_t mt_node_hash(unsigned var,mt_bdd high,mt_bdd low) {
  return hash_node68(mt_identity(high),mt_identity(low),var,
                     high.i==binary,low.i==binary,high.not);
}
static uint64_t mt_key_hash(const struct mt_key *k) {
  return mt_mix(k->a)^mt_mix(k->b+17)^mt_mix(k->tags+8*k->op);
}
static int mt_entry_matches(const struct mt_entry *entry,const struct mt_key *key,uint64_t hash) {
  /* Hash collisions never establish equality: check all logical key fields. */
  return entry->hash==hash && entry->a==key->a && entry->b==key->b && entry->tags==key->tags;
}
static struct mt_key mt_key_make(mt_bdd a,mt_bdd b,unsigned op) {
  if(mt_tag(a)>mt_tag(b) || (mt_tag(a)==mt_tag(b) && mt_identity(a)>mt_identity(b))) {
    mt_bdd t=a; a=b; b=t;
  }
  return (struct mt_key){.a=mt_identity(a),.b=mt_identity(b),.tags=mt_tag(a)+4*mt_tag(b),.op=op};
}
static void mt_enter(void) {
  if(mt_entered++) return;
  mt_metrics_active=mt.metrics_enabled;
  pthread_mutex_lock(&mt.world_lock);
  while(mt.collecting) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
  ++mt.active; pthread_mutex_unlock(&mt.world_lock);
}
static void mt_leave(void) {
  assert(mt_entered);
  if(--mt_entered) return;
  pthread_mutex_lock(&mt.world_lock); --mt.active;
  /* Only a collecting/snapshot coordinator can be waiting for active==0. */
  if(mt.collecting && !mt.active) pthread_cond_broadcast(&mt.world_cond);
  pthread_mutex_unlock(&mt.world_lock);
}
static void mt_safe(void) {
  assert(mt_entered);
  if(!atomic_load_explicit(&mt.collecting,memory_order_acquire)) return;
  pthread_mutex_lock(&mt.world_lock);
  if(mt.collecting) {
    --mt.active; pthread_cond_broadcast(&mt.world_cond);
    while(mt.collecting) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
    ++mt.active;
  }
  pthread_mutex_unlock(&mt.world_lock);
}
static void mt_reclaimable_update(struct mt_reclaimable *entry,int add) {
  for(;;) {
    mt_safe(); pthread_mutex_lock(&mt.world_lock);
    if(!mt.collecting) break;
    pthread_mutex_unlock(&mt.world_lock);
  }
  if(add) { entry->next=mt.reclaimables; mt.reclaimables=entry; }
  else {
    struct mt_reclaimable **link=&mt.reclaimables;
    while(*link && *link!=entry) link=&(*link)->next;
    assert(*link==entry); *link=entry->next;
  }
  pthread_mutex_unlock(&mt.world_lock);
}
union mt_header { size_t bytes; max_align_t align; };
static void *mt_try_alloc_mode(size_t bytes,int optional,int clear) {
  if(bytes>SIZE_MAX-sizeof(union mt_header)) return NULL;
  size_t n=bytes+sizeof(union mt_header);
  pthread_mutex_lock(&mt.memory_lock);
  size_t ceiling=optional ? mt.limit-mt.limit/10 : mt.limit;
  if(n>ceiling || mt.used>ceiling-n || (optional && n>(ceiling-mt.used)/8)) {
    ++mt.refused; pthread_mutex_unlock(&mt.memory_lock); return NULL;
  }
  mt.used+=n; if(mt.used>mt.peak) mt.peak=mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  union mt_header *h=clear ? calloc(1,n) : malloc(n);
  if(!h) { pthread_mutex_lock(&mt.memory_lock); mt.used-=n; ++mt.refused;
    pthread_mutex_unlock(&mt.memory_lock); return NULL; }
  h->bytes=n;
  if(!optional) atomic_fetch_add_explicit(&mt.recovery_progress_bytes,n,memory_order_relaxed);
  return h+1;
}
static void *mt_try_alloc(size_t bytes,int optional) {
  return mt_try_alloc_mode(bytes,optional,1);
}
static void mt_free(void *p) {
  if(!p) return;
  union mt_header *h=(union mt_header *)p-1; size_t n=h->bytes; free(h);
  pthread_mutex_lock(&mt.memory_lock); assert(mt.used>=n); mt.used-=n;
  pthread_mutex_unlock(&mt.memory_lock);
}
static void mt_drop_generation(struct mt_generation *g) {
  for(size_t i=0;i<g->cap;i++) if(g->slots[i].used==1) mt_unpin(mt_entry_result(&g->slots[i]));
  mt_free(g->slots); memset(g,0,sizeof(*g));
}
/* Caller holds the cache lock, or all mutators are stopped. Detached storage
   is no longer globally reclaimable, even if its owner has not freed it yet. */
static void mt_cache_set_old(struct mt_cache *cache,struct mt_generation generation) {
  if(!cache->old.cap && generation.cap) atomic_fetch_add(&mt.old_generations,1);
  else if(cache->old.cap && !generation.cap) {
    size_t previous=atomic_fetch_sub(&mt.old_generations,1); assert(previous);
  }
  cache->old=generation;
}
static void mt_mark(struct robdd_s *n) {
  if(!n || mt_marked(n)) return;
  n->high_flags|=MT_MARK;
  if((n->high_flags&1)==binary) mt_mark(n->high_payload.binary);
  if((n->low_flags&1)==binary) mt_mark(n->low_payload.binary);
}
/* All mutators are parked. GC never allocates and never needs segment locks. */
static void mt_collect_world(int full) {
  uint64_t started=mt_now(); size_t before;
  pthread_mutex_lock(&mt.memory_lock); before=mt.used; pthread_mutex_unlock(&mt.memory_lock);
  for(unsigned s=0;s<mt.segments;s++) for(unsigned c=0;c<MT_CACHE_COUNT;c++) {
    struct mt_cache *cache=&mt.shards[s].cache[c];
    struct mt_generation old=cache->old;
    cache->evictions+=old.count;
    mt_cache_set_old(cache,(struct mt_generation){0});
    mt_drop_generation(&old);
    if(full) { cache->evictions+=cache->recent.count; mt_drop_generation(&cache->recent); }
  }
  assert(!atomic_load(&mt.old_generations));
  ++mt.purges_old; if(full) ++mt.purges_new;
  if(full) {
    for(struct mt_reclaimable *memo=mt.reclaimables;memo;memo=memo->next) memo->purge(memo);
    for(struct mt_slab *s=mt.slabs;s;s=s->next)
      for(unsigned i=0;i<MT_SLAB_N;i++) {
        struct robdd_s *n=&s->nodes[i];
        if(mt_used(n) && robdd_refcount(n)) mt_mark(n);
      }
    /* Rebuild in place: no allocation, no lost canonical nodes. */
    for(unsigned i=0;i<mt.segments;i++) {
      struct mt_unique *u=&mt.shards[i].unique;
      if(u->cap) memset(u->slots,0,u->cap*sizeof(*u->slots));
      u->count=0;
    }
    mt.free_nodes=NULL;
    for(unsigned w=0;w<mt.workers;w++) mt.worker_stats[w].local_free=NULL;
    struct mt_slab **link=&mt.slabs;
    while(*link) {
      struct mt_slab *s=*link; unsigned live=0;
      for(unsigned i=0;i<MT_SLAB_N;i++) if(mt_used(&s->nodes[i]) && mt_marked(&s->nodes[i])) ++live;
      if(!live) { *link=s->next; mt_free(s); continue; }
      for(unsigned i=0;i<MT_SLAB_N;i++) {
        struct robdd_s *n=&s->nodes[i];
        if(mt_used(n) && mt_marked(n)) {
          n->high_flags&=~MT_MARK;
          if(!mt_published(n)) continue; /* pinned reservation, not published yet */
          uint64_t h=mt_node_hash(robdd_var(n),robdd_high(n),robdd_low(n));
          struct mt_unique *u=&mt.shards[h&(mt.segments-1)].unique;
          size_t k=(h>>mt.segment_shift)&(u->cap-1);
          while(u->slots[k]) k=(k+1)&(u->cap-1);
          u->slots[k]=mt_unique_pack(n,h); ++u->count;
        } else { atomic_store(&n->nref_var,0); mt_set_next(n,mt.free_nodes); mt.free_nodes=n; }
      }
      link=&s->next;
    }
    for(unsigned i=0;i<mt.segments;i++) {
      struct mt_unique *u=&mt.shards[i].unique;
      if(!u->count) { mt_free(u->slots); memset(u,0,sizeof(*u)); }
    }
    ++mt.collections;
  }
  pthread_mutex_lock(&mt.memory_lock); mt.reclaimed+=before-mt.used;
  pthread_mutex_unlock(&mt.memory_lock); mt.gc_ns+=mt_now()-started;
}
/* 0: old generations; 1: mandatory/full GC; 2: optional cache-pressure GC. */
static void mt_recover(int mode) {
  assert(mt_entered);
  int full=mode!=0;
  for(;;) {
    pthread_mutex_lock(&mt.world_lock);
    if(mt.collecting) {
      uint64_t before=full ? mt.collections : mt.purges_old;
      /* A mandatory request upgrades a pending old-only recovery. A snapshot
         does not collect: after it completes, retry rather than report OOM. */
      if(full) mt.recovery_full=1;
      --mt.active; pthread_cond_broadcast(&mt.world_cond);
      while(mt.collecting) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
      ++mt.active;
      int fulfilled=(full ? mt.collections : mt.purges_old)!=before;
      pthread_mutex_unlock(&mt.world_lock);
      if(fulfilled) return;
      continue;
    }
    if(mode==2 && atomic_load_explicit(&mt.recovery_progress_bytes,memory_order_relaxed)<
                  atomic_load_explicit(&mt.cache_gc_retry_after,memory_order_relaxed)) {
      pthread_mutex_unlock(&mt.world_lock); return;
    }
    /* An optional cache allocation may remain impossible after a purge (the
       mandatory nodes can occupy its 10% reserve). Do not park every worker
       again for each insertion when no old storage remains to reclaim.
       Recheck under world_lock, after any concurrent recovery/snapshot. */
    if(!full && !atomic_load(&mt.old_generations)) {
      pthread_mutex_unlock(&mt.world_lock); return;
    }
    uint64_t pause_started=mt_now();
    mt.collecting=1; mt.recovery_full=full; --mt.active;
    while(mt.active) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
    mt.recovery_wait_ns+=mt_now()-pause_started;
    mt_collect_world(mt.recovery_full);
    if(mt.recovery_full) {
      /* A cache that cannot be admitted even after GC must not repeatedly
         stop the world while pinned nodes still occupy the same budget.
         Growing caches can also rearm recovery when they refill this space.
         Mandatory allocation can still collect immediately when necessary. */
      uint64_t step=mt.limit/100;
      if(step<64*1024) step=64*1024;
      uint64_t allocated=atomic_load_explicit(&mt.recovery_progress_bytes,memory_order_relaxed);
      atomic_store_explicit(&mt.cache_gc_retry_after,
        allocated>UINT64_MAX-step ? UINT64_MAX : allocated+step,memory_order_relaxed);
    }
    mt.recovery_pause_ns+=mt_now()-pause_started;
    ++mt.active; mt.collecting=0;
    pthread_cond_broadcast(&mt.world_cond); pthread_mutex_unlock(&mt.world_lock);
    return;
  }
}

static void *mt_alloc_mode(size_t n,int clear) {
  void *p=mt_try_alloc_mode(n,0,clear);
  if(!p) { mt_recover(0); p=mt_try_alloc_mode(n,0,clear); }
  if(!p) { mt_recover(1); p=mt_try_alloc_mode(n,0,clear); }
  return p;
}
static void *mt_alloc(size_t n) { return mt_alloc_mode(n,1); }
/* Hash flags and reallocation buffers are initialized by their owner. */
static void *mt_alloc_uninitialized(size_t n) { return mt_alloc_mode(n,0); }
static void mt_lock(struct mt_shard *s) {
  if(!pthread_mutex_trylock(&s->lock)) return;
  uint64_t t=mt_now(); pthread_mutex_lock(&s->lock); uint64_t elapsed=mt_now()-t;
  s->wait_ns+=elapsed; ++s->lock_contentions;
  if(elapsed>s->max_wait_ns) s->max_wait_ns=elapsed;
}
static void mt_cache_lock(struct mt_cache *cache) {
  if(!pthread_mutex_trylock(&cache->lock)) return;
  uint64_t started=mt_now(); pthread_mutex_lock(&cache->lock); uint64_t elapsed=mt_now()-started;
  cache->wait_ns+=elapsed; ++cache->lock_contentions;
  if(elapsed>cache->max_wait_ns) cache->max_wait_ns=elapsed;
}
static struct robdd_s *mt_slot(void) {
  struct mt_worker_stats *worker=mt_worker_id ? &mt.worker_stats[mt_worker_id-1] : NULL;
  if(worker && worker->local_free) {
    struct robdd_s *n=worker->local_free; worker->local_free=mt_next(n); return n;
  }
  for(int attempt=0;attempt<2;attempt++) {
    pthread_mutex_lock(&mt.slab_lock);
    struct robdd_s *n=mt.free_nodes;
    if(n) {
      mt.free_nodes=mt_next(n);
      /* At most 15 unpublished slots are held locally; GC revokes them before
         rebuilding free lists and returning empty slabs to the allocator. */
      if(worker) for(unsigned i=0;i<15 && mt.free_nodes;i++) {
        struct robdd_s *extra=mt.free_nodes; mt.free_nodes=mt_next(extra);
        mt_set_next(extra,worker->local_free); worker->local_free=extra;
      }
      pthread_mutex_unlock(&mt.slab_lock); return n;
    }
    pthread_mutex_unlock(&mt.slab_lock);
    struct mt_slab *s=mt_try_alloc(sizeof(*s),0);
    if(s) {
      for(unsigned i=0;i<MT_SLAB_N;i++) atomic_init(&s->nodes[i].nref_var,0);
      pthread_mutex_lock(&mt.slab_lock); s->next=mt.slabs; mt.slabs=s;
      for(unsigned i=1;i<MT_SLAB_N;i++) { mt_set_next(&s->nodes[i],mt.free_nodes); mt.free_nodes=&s->nodes[i]; }
      pthread_mutex_unlock(&mt.slab_lock); return &s->nodes[0];
    }
    mt_recover(1);
  }
  return NULL;
}
static void mt_return_slot(struct robdd_s *n) {
  atomic_store(&n->nref_var,0); pthread_mutex_lock(&mt.slab_lock); mt_set_next(n,mt.free_nodes); mt.free_nodes=n;
  pthread_mutex_unlock(&mt.slab_lock);
}
static inline void mt_candidate_init(struct robdd_s *node,unsigned var,mt_bdd high,mt_bdd low) {
  node->high_payload=high.r; node->low_payload=low.r;
  node->high_flags=high.flags&3; node->low_flags=low.flags&3;
  robdd_set_header(node,var,1);
}
static mt_bdd mt_intern(unsigned var,mt_bdd high,mt_bdd low,unsigned neg,struct mt_context *ctx) {
  uint64_t hash=mt_node_hash(var,high,low);
  struct mt_shard *s=&mt.shards[hash&(mt.segments-1)];
  struct robdd_s *candidate=NULL;
  struct mt_worker_stats *worker=mt_worker_id ? &mt.worker_stats[mt_worker_id-1] : NULL;
  uintptr_t *replacement=NULL; size_t replacement_cap=0;
  uintptr_t fingerprint=(uintptr_t)(hash>>61);
  for(;;) {
    mt_safe(); mt_lock(s); ++s->make_calls;
    struct mt_unique *u=&s->unique;
    size_t k=u->cap ? (hash>>mt.segment_shift)&(u->cap-1) : 0, probes=0;
    while(u->cap && u->slots[k]) {
      uintptr_t slot=u->slots[k]; ++probes;
      if((slot&MT_UNIQUE_TAG_MASK)==fingerprint) {
        struct robdd_s *n=mt_unique_node(slot);
        if(robdd_var(n)==(int)var && mt_eq(robdd_high(n),high) && mt_eq(robdd_low(n),low)) {
          mt_bdd out={.r.binary=n,.i=binary,.not=neg}; mt_pin(out); ++s->unique_hits;
          s->probes+=probes; if(probes>s->max_probe) s->max_probe=probes;
          pthread_mutex_unlock(&s->lock);
          if(candidate) { robdd_set_refcount(candidate,0); mt_return_slot(candidate); atomic_fetch_add(&mt.duplicate,1); }
          mt_free(replacement); return out;
        }
      }
      k=(k+1)&(u->cap-1);
    }
    s->probes+=probes; if(probes>s->max_probe) s->max_probe=probes;
    /* A local slot and UID are already reserved and charged. When this
       table has room, creation is bounded and needs no allocation, global
       lock or safepoint. Keep the lookup lock until publishing the node. */
    if(!candidate && worker && worker->local_free && worker->uid_next<worker->uid_end &&
       u->cap && (u->count+1)*4<u->cap*3) {
      candidate=worker->local_free; worker->local_free=mt_next(candidate);
      mt_candidate_init(candidate,var,high,low); candidate->uid=worker->uid_next++;
      if(mt_metrics_active) ++mt.worker_metrics[mt_worker_id-1].local_interned;
    }
    if(!candidate) {
      pthread_mutex_unlock(&s->lock); candidate=mt_slot();
      if(!candidate) break;
      mt_candidate_init(candidate,var,high,low);
      /* The candidate is pinned and fully initialized before a possible GC.
         It is not interned yet, so give it an identity before any safepoint. */
      if(worker && worker->uid_next<worker->uid_end) candidate->uid=worker->uid_next++;
      else {
        pthread_mutex_lock(&mt.slab_lock);
        if(mt.next_uid>UINT32_MAX-256) { pthread_mutex_unlock(&mt.slab_lock); break; }
        if(worker) {
          worker->uid_next=mt.next_uid+2; worker->uid_end=mt.next_uid+257;
          candidate->uid=mt.next_uid+1; mt.next_uid+=256;
        } else candidate->uid=++mt.next_uid;
        pthread_mutex_unlock(&mt.slab_lock);
      }
      continue;
    }
    if(!u->cap || (u->count+1)*4>=u->cap*3) {
      size_t need=u->cap ? u->cap*2 : 16;
      if(replacement_cap<need) {
        pthread_mutex_unlock(&s->lock); mt_free(replacement);
        if(need>SIZE_MAX/sizeof(*replacement)) break;
        replacement=mt_alloc(need*sizeof(*replacement)); replacement_cap=need;
        if(!replacement) break;
        continue;
      }
      for(size_t j=0;j<u->cap;j++) if(u->slots[j]) {
        struct robdd_s *n=mt_unique_node(u->slots[j]);
        size_t pos=(mt_node_hash(robdd_var(n),robdd_high(n),robdd_low(n))>>mt.segment_shift)&(replacement_cap-1);
        while(replacement[pos]) pos=(pos+1)&(replacement_cap-1);
        replacement[pos]=u->slots[j];
      }
      uintptr_t *old=u->slots; u->slots=replacement; u->cap=replacement_cap;
      replacement=NULL; replacement_cap=0;
      k=(hash>>mt.segment_shift)&(u->cap-1); while(u->slots[k]) k=(k+1)&(u->cap-1);
      candidate->high_flags|=MT_PUBLISHED; u->slots[k]=mt_unique_pack(candidate,hash); ++u->count; ++s->inserts;
      pthread_mutex_unlock(&s->lock); mt_free(old);
    } else {
      candidate->high_flags|=MT_PUBLISHED; u->slots[k]=mt_unique_pack(candidate,hash); ++u->count; ++s->inserts; pthread_mutex_unlock(&s->lock);
    }
    mt_free(replacement); return (mt_bdd){.r.binary=candidate,.i=binary,.not=neg};
  }
  if(candidate) { robdd_set_refcount(candidate,0); mt_return_slot(candidate); }
  mt_free(replacement); atomic_store(&ctx->failed,1); return mt_table(0);
}static size_t mt_gen_pos(struct mt_generation *g,const struct mt_key *key,uint64_t h) {
  size_t k=(h>>mt.segment_shift)&(g->cap-1);
  while(g->slots[k].used && (g->slots[k].used!=1 || !mt_entry_matches(&g->slots[k],key,h))) k=(k+1)&(g->cap-1);
  return k;
}
static void mt_gen_add(struct mt_generation *g,const struct mt_key *key,uint64_t h,mt_bdd result) {
  size_t k=mt_gen_pos(g,key,h);
  if(!g->slots[k].used) {
    mt_bdd retained=mt_copy(result);
    g->slots[k]=(struct mt_entry){.a=key->a,.b=key->b,.hash=h,.tags=key->tags,
      .result_payload=retained.r,.result_flags=retained.flags&3,.used=1}; ++g->count;
  }
}
/* Transfer an existing cache reference. The caller retires only the source
   storage (rehash), or leaves a tombstone (promotion), never unpins it. */
static void mt_gen_move(struct mt_generation *g,const struct mt_entry *source) {
  /* Rehash and promotion both prove that this key is absent. Transfer the
     entry and its reference using its saved hash, without recomputing a key. */
  size_t k=(source->hash>>mt.segment_shift)&(g->cap-1);
  while(g->slots[k].used) k=(k+1)&(g->cap-1);
  g->slots[k]=*source; ++g->count;
}
static int mt_cache_find_hashed(const struct mt_key *key,uint64_t h,mt_bdd *out) {
  struct mt_shard *s=&mt.shards[h&(mt.segments-1)];
  struct mt_cache *c=&s->cache[key->op]; mt_cache_lock(c);
  if(c->recent.cap) {
    size_t k=mt_gen_pos(&c->recent,key,h);
    if(c->recent.slots[k].used==1) { *out=mt_copy(mt_entry_result(&c->recent.slots[k])); ++c->hits_new;
      pthread_mutex_unlock(&c->lock); return 1; }
  }
  if(c->old.cap) {
    size_t k=mt_gen_pos(&c->old,key,h);
    if(c->old.slots[k].used==1) {
      *out=mt_copy(mt_entry_result(&c->old.slots[k])); ++c->hits_old;
      /* Tombstones preserve old probing chains after a promotion. */
      if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
        mt_gen_move(&c->recent,&c->old.slots[k]); ++c->promotions;
        c->old.slots[k].used=2; --c->old.count;
      }
      pthread_mutex_unlock(&c->lock); return 1;
    }
  }
  ++c->misses; pthread_mutex_unlock(&c->lock); return 0;
}
static void mt_cache_insert_hashed(const struct mt_key *key,uint64_t h,mt_bdd result) {
  /* As in C68's result_cache_insert68: a failed computation may have returned
     a placeholder false value. It must never become a persistent cache hit. */
  if(mt_current_context && atomic_load(&mt_current_context->failed)) return;
  struct mt_shard *s=&mt.shards[h&(mt.segments-1)];
  struct mt_cache *c=&s->cache[key->op]; mt_cache_lock(c);
  if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
    mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&c->lock); return;
  }
  size_t cap=c->recent.cap ? c->recent.cap*2 : 16;
  pthread_mutex_unlock(&c->lock);
  pthread_mutex_lock(&mt.memory_lock);
  size_t reserve=mt.limit/10, remaining=mt.used+reserve<mt.limit ? mt.limit-mt.used-reserve : 0;
  pthread_mutex_unlock(&mt.memory_lock);
  struct mt_entry *slots=NULL;
  if(cap<=SIZE_MAX/sizeof(*slots) && cap*sizeof(*slots)+sizeof(union mt_header)<=remaining/8)
    slots=mt_try_alloc(cap*sizeof(*slots),1);
  if(!slots) {
    /* Reaching a growth target is not itself global memory pressure. Reserve
       a small generation for local rotation before requesting a world stop. */
    cap=16; slots=mt_try_alloc(cap*sizeof(*slots),1);
    /* Old-only recovery is useful only while old storage remains attached.
       Escalation to a complete collection is separately bounded below. */
    if(!slots && atomic_load(&mt.old_generations)) {
      mt_recover(0); slots=mt_try_alloc(cap*sizeof(*slots),1);
    }
    if(!slots && atomic_load_explicit(&mt.recovery_progress_bytes,memory_order_relaxed)>=
                 atomic_load_explicit(&mt.cache_gc_retry_after,memory_order_relaxed)) {
      /* Recent generations can retain most reclaimable nodes even when no
         old generation exists. Escalate only after the minimum rotation
         buffer still cannot be reserved, never for a failed growth target. */
      mt_recover(2); slots=mt_try_alloc(cap*sizeof(*slots),1);
    }
    if(!slots) return;
  }
  mt_cache_lock(c);
  if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
    mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&c->lock); mt_free(slots); return;
  }
  struct mt_generation retired={0}; int transferred=0;
  if(cap>c->recent.cap) {
    atomic_fetch_add_explicit(&mt.recovery_progress_bytes,
      (cap-c->recent.cap)*sizeof(struct mt_entry),memory_order_relaxed);
    struct mt_generation grown={.slots=slots,.cap=cap};
    for(size_t i=0;i<c->recent.cap;i++) if(c->recent.slots[i].used==1) {
      struct mt_entry *e=&c->recent.slots[i]; mt_gen_move(&grown,e);
    }
    retired=c->recent; c->recent=grown;
    /* The new generation owns every moved reference before unlocking. GC may
       run while freeing retired storage; it must never unpin these twice. */
    transferred=1;
  } else {
    retired=c->old; mt_cache_set_old(c,c->recent);
    c->recent=(struct mt_generation){.slots=slots,.cap=cap}; ++c->rotations;
    c->evictions+=retired.count;
  }
  mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&c->lock);
  if(transferred) mt_free(retired.slots); else mt_drop_generation(&retired);
}
/* One-shot callers (preflights and native probes) do not retain a hash.
   Recursive bodies use the hashed forms to reuse it through insertion. */
static int mt_cache_find(const struct mt_key *key,mt_bdd *out) {
  return mt_cache_find_hashed(key,mt_key_hash(key),out);
}
static void mt_cache_insert(const struct mt_key *key,mt_bdd result) {
  mt_cache_insert_hashed(key,mt_key_hash(key),result);
}
/* The external caller holds this operation's entry_lock until all its
   native tasks have joined. Other caches and the unique table keep running. */
static void mt_cache_context_prepare(unsigned op,const struct mt_context *ctx) {
  assert(op>MT_CACHE_AND && op<MT_CACHE_COUNT);
  struct mt_cache_context *previous=&mt.cache_context[op-1];
  ++previous->comparisons;
  if(previous->valid && !memcmp(previous->vars,ctx->vars,sizeof(previous->vars))
     && (op!=MT_CACHE_EXISTS_FLIP || !memcmp(previous->flip,ctx->flip,sizeof(previous->flip)))) return;
  uint64_t started=mt_now(),cleared=0;
  for(unsigned i=0;i<mt.segments;i++) {
    mt_safe(); struct mt_cache *cache=&mt.shards[i].cache[op]; mt_cache_lock(cache);
    struct mt_generation recent=cache->recent,old=cache->old;
    cache->recent=(struct mt_generation){0}; mt_cache_set_old(cache,(struct mt_generation){0});
    cache->evictions+=recent.count+old.count; cleared+=recent.count+old.count;
    pthread_mutex_unlock(&cache->lock);
    mt_drop_generation(&recent); mt_drop_generation(&old);
  }
  memcpy(previous->vars,ctx->vars,sizeof(previous->vars));
  if(op==MT_CACHE_EXISTS_FLIP) memcpy(previous->flip,ctx->flip,sizeof(previous->flip));
  previous->valid=1;
  ++previous->changes; previous->cleared_entries+=cleared; previous->clear_ns+=mt_now()-started;
}
static int mt_selected(struct mt_context *c,unsigned var) { return (c->vars[var/64]>>(var%64))&1; }
static int mt_flip_selected(const struct mt_context *c,unsigned var) { return (c->flip[var/64]>>(var%64))&1; }
static void mt_context_init_below(struct mt_context *c,const int *vars,size_t n,unsigned top) {
  memset(c,0,sizeof(*c)); atomic_init(&c->tasks,0); atomic_init(&c->failed,0);
  atomic_init(&c->remaining,0);
  if(!n) return;
  for(size_t i=0;i<n;i++) if(vars[i]>=0 && vars[i]<=255) c->vars[vars[i]/64]|=UINT64_C(1)<<(vars[i]%64);
  unsigned any=0; for(unsigned i=0;i<=top;i++) { any|=mt_selected(c,i); c->below[i]=any; }
}
static void mt_context_init(struct mt_context *c,const int *vars,size_t n) {
  mt_context_init_below(c,vars,n,255);
}
static void mt_context_flip_below(struct mt_context *c,const uint64_t *flip,unsigned top) {
  if(!flip) return;
  memcpy(c->flip,flip,sizeof(c->flip));
  unsigned any=0; for(unsigned i=0;i<=top;i++) { any|=mt_flip_selected(c,i); c->below[i]|=any; }
}
static mt_bdd mt_apply(mt_bdd,mt_bdd,unsigned,struct mt_context *,unsigned);
static mt_bdd mt_multi(const void *const *,size_t,struct mt_context *,unsigned);
/* Keep half the native stack for ordinary BDD recursion after borrowing a
   branch. This measures native frames, independently of BDD/task depth. */
static int mt_stack_available(void) {
  uintptr_t frame=(uintptr_t)__builtin_frame_address(0);
  size_t used=frame>mt_stack_anchor ? frame-mt_stack_anchor : mt_stack_anchor-frame;
  return !mt_stack_anchor || used<MT_STACK/2;
}
static int mt_need_work(struct mt_context *ctx) {
#if MT_ADAPTIVE_SPLIT
  unsigned wanted=atomic_load_explicit(&mt.seeking,memory_order_relaxed);
  unsigned ready=ctx ? atomic_load_explicit(&ctx->tasks,memory_order_relaxed) : 0;
  return mt.workers>1 && wanted>ready && mt_stack_available();
#else
  (void)ctx; return mt.workers>1 && mt_current_depth<=mt.split_depth;
#endif
}
/* pool_lock covers queue publication and each worker's sleep predicate.
   Targeted roots retain cache/allocator affinity without waking other CPUs.
   Recursive work wakes an idle worker, preferring the lower CPU lanes. */
static void mt_wake_worker_locked(unsigned target) {
  if(!target) {
    for(unsigned i=0;i<mt.workers;i++) if(mt.worker_wakes[i].sleeping) {
      target=i+1; break;
    }
    if(!target) return;
  }
  struct mt_worker_wake *wake=&mt.worker_wakes[target-1];
  wake->sleeping=0;
  pthread_cond_signal(&wake->condition);
}
static void mt_wake_all_workers_locked(void) {
  for(unsigned i=0;i<mt.worker_wakes_ready;i++)
    if(mt.worker_wakes[i].sleeping) mt_wake_worker_locked(i+1);
}
static void mt_unqueue_task(struct mt_task *t) {
#if MT_ADAPTIVE_SPLIT
  if(!t->root) {
    unsigned previous=atomic_fetch_sub_explicit(&t->ctx->tasks,1,memory_order_relaxed);
    assert(previous>0);
  }
#else
  (void)t;
#endif
}
#if MT_JOIN_POLICY>=3
/* pool_lock protects both registration and notification. A completion wakes
   its parent(s); new work wakes at most one eligible, not-yet-notified helper.
   Do not replace this with signal on a shared condition: that could leave the
   parent whose predicate became true asleep indefinitely. */
static void mt_notify_done_locked(struct mt_task *task) {
  for(struct mt_join_waiter *w=mt.waiters;w;w=w->next) if(w->task==task && !w->notified) {
    w->notified=1; pthread_cond_signal(&w->condition);
  }
}
static void mt_notify_work_locked(struct mt_task *task) {
  for(struct mt_join_waiter *w=mt.waiters;w;w=w->next) {
    if(!w->notified && (w->task==task ||
       (w->ctx==task->ctx && !task->root && w->can_help && task->depth>=w->minimum_depth))) {
      w->notified=1; pthread_cond_signal(&w->condition); break;
    }
  }
}
#endif
static void mt_execute(struct mt_task *t) {
#if MT_ADAPTIVE_SPLIT
  uintptr_t saved_anchor=mt_stack_anchor;
  if(!saved_anchor) mt_stack_anchor=(uintptr_t)__builtin_frame_address(0);
#endif
  if(t->walk) {
    struct mt_context *saved=mt_current_context; unsigned depth=mt_current_depth;
    mt_current_context=t->ctx; mt_current_depth=t->depth;
    t->result=t->walk(t->walk_context,t->a);
    mt_current_context=saved; mt_current_depth=depth;
  } else t->result=t->multi ? mt_multi(t->values,t->length,t->ctx,t->depth)
    : mt_apply(t->a,t->b,t->op,t->ctx,t->depth);
  if(mt_worker_id) ++mt.worker_stats[mt_worker_id-1].tasks;
  atomic_fetch_add_explicit(&mt.tasks,1,memory_order_relaxed);
  unsigned root=t->root; /* task storage can disappear as soon as done is set */
#if !MT_ADAPTIVE_SPLIT
  if(!root) {
    unsigned previous=atomic_fetch_sub_explicit(&t->ctx->tasks,1,memory_order_relaxed);
    assert(previous>0);
  }
#endif
#if MT_ADAPTIVE_SPLIT
  mt_stack_anchor=saved_anchor;
#endif
  /* Task storage and its context may disappear immediately after done. */
#if MT_JOIN_POLICY>=3
  /* Publish under the same lock as parking: neither completion nor new work
     can be lost between the joiner's predicate check and its actual sleep. */
  pthread_mutex_lock(&mt.pool_lock);
  atomic_store_explicit(&t->done,1,memory_order_release);
  if(mt.join_waiters) mt_notify_done_locked(t);
  if(root) pthread_cond_broadcast(&mt.completion_cond);
  pthread_mutex_unlock(&mt.pool_lock);
#else
  atomic_store_explicit(&t->done,1,memory_order_release);
  if(root) {
    pthread_mutex_lock(&mt.pool_lock); pthread_cond_broadcast(&mt.completion_cond);
    pthread_mutex_unlock(&mt.pool_lock);
  }
#endif
}
#if MT_ADAPTIVE_SPLIT
/* pool_lock is held; no allocation or graph traversal occurs here. */
static int mt_submit_locked(struct mt_task *task) {
  if(mt.queued>=mt.queue_cap || atomic_load_explicit(&task->ctx->tasks,memory_order_relaxed)>=4*mt.workers) return 0;
  atomic_fetch_add_explicit(&task->ctx->tasks,1,memory_order_relaxed);
  task->next=mt.queue; mt.queue=task; ++mt.queued;
  mt_wake_worker_locked(task->target);
#if MT_JOIN_POLICY>=3
  if(mt.join_waiters) mt_notify_work_locked(task);
#endif
  return 1;
}
static int mt_submit(struct mt_task *task) {
  if(!mt_need_work(task->ctx)) return 0;
#if MT_JOIN_POLICY==4
  unsigned va=task->a.i==binary ? robdd_var(task->a.r.binary) : 5;
  unsigned vb=task->b.i==binary ? robdd_var(task->b.r.binary) : 5;
  task->priority=va>vb ? va : vb;
#endif
  pthread_mutex_lock(&mt.pool_lock);
  int accepted=atomic_load_explicit(&mt.seeking,memory_order_relaxed)>
    atomic_load_explicit(&task->ctx->tasks,memory_order_relaxed) && mt_submit_locked(task);
  pthread_mutex_unlock(&mt.pool_lock); return accepted;
}
#else
static int mt_submit(struct mt_task *task) {
  if(mt.workers==1 || task->depth>mt.split_depth) return 0;
  unsigned count=atomic_load_explicit(&task->ctx->tasks,memory_order_relaxed);
  do {
    if(count>=4*mt.workers) return 0;
  } while(!atomic_compare_exchange_weak_explicit(&task->ctx->tasks,&count,count+1,
                                                memory_order_relaxed,memory_order_relaxed));
  pthread_mutex_lock(&mt.pool_lock);
  if(mt.queued>=mt.queue_cap) { atomic_fetch_sub(&task->ctx->tasks,1); pthread_mutex_unlock(&mt.pool_lock); return 0; }
#if MT_JOIN_POLICY==4
  /* Save the priority while active: idle/parked workers must not traverse BDD
     operands outside the GC world when inspecting scheduling metadata. */
  unsigned va=task->a.i==binary ? robdd_var(task->a.r.binary) : 5;
  unsigned vb=task->b.i==binary ? robdd_var(task->b.r.binary) : 5;
  task->priority=va>vb ? va : vb;
#endif
  task->next=mt.queue; mt.queue=task; ++mt.queued;
  mt_wake_worker_locked(task->target);
#if MT_JOIN_POLICY>=3
  if(mt.join_waiters) mt_notify_work_locked(task);
#endif
  pthread_mutex_unlock(&mt.pool_lock); return 1;
}
#endif
static struct mt_task *mt_pop(struct mt_context *ctx,unsigned depth) {
  pthread_mutex_lock(&mt.pool_lock);
  /* Help descendants of this operation only. Executing unrelated top-level
     jobs while joining can otherwise grow the native stack without bound. */
  struct mt_task **link=&mt.queue;
  while(*link && ((*link)->ctx!=ctx || (*link)->depth<=depth)) link=&(*link)->next;
  struct mt_task *t=*link;
  if(t) { *link=t->next; --mt.queued; mt_unqueue_task(t); }
  pthread_mutex_unlock(&mt.pool_lock); return t;
}
#if MT_JOIN_POLICY
static _Thread_local unsigned mt_join_help_depth;
/* Caller holds pool_lock; returns a link even when no task is eligible. */
static struct mt_task **mt_find_waited_locked(struct mt_task *waited) {
#if MT_JOIN_POLICY==4
  struct mt_task **link=&mt.queue, **best=NULL;
  while(*link) {
    struct mt_task *candidate=*link;
    if(candidate->ctx==waited->ctx && !candidate->root &&
#if MT_ADAPTIVE_SPLIT
       mt_stack_available() &&
#else
       (mt_join_help_depth<2 || candidate->depth>=waited->depth) &&
#endif
       (!best || candidate->priority<(*best)->priority)) best=link;
    link=&candidate->next;
  }
  if(best) link=best;
#else
  /* Reclaim our own queued branch before helping a different one. Its parent
     frame stays alive until the result is published, just as for a local call. */
  struct mt_task **link=&mt.queue;
  while(*link && *link!=waited) link=&(*link)->next;
  if(!*link) {
    link=&mt.queue;
    /* Borrow recursive work from this context, preserving root affinity.
       Adaptive builds use actual native stack headroom; legacy comparisons
       retain their former helper-count and increasing-depth restrictions. */
    while(*link && ((*link)->ctx!=waited->ctx || (*link)->root ||
#if MT_ADAPTIVE_SPLIT
          !mt_stack_available())) link=&(*link)->next;
#else
          (mt_join_help_depth>=2 && (*link)->depth<waited->depth))) link=&(*link)->next;
#endif
  }
#endif
  return link;
}
static struct mt_task *mt_pop_waited(struct mt_task *waited) {
  pthread_mutex_lock(&mt.pool_lock);
  struct mt_task **link=mt_find_waited_locked(waited);
  struct mt_task *t=*link;
  if(t) { *link=t->next; --mt.queued; mt_unqueue_task(t); }
  pthread_mutex_unlock(&mt.pool_lock); return t;
}
#endif
#if MT_JOIN_POLICY>=3
static void mt_wait_progress(struct mt_task *t) {
  /* All intermediates remain pinned. A parked joiner traverses no graph and
     must not hold up the stop-the-world rendezvous while awaiting a worker. */
  if(mt_entered!=1) {
    mt_safe(); struct timespec delay={.tv_nsec=50000}; nanosleep(&delay,NULL); return;
  }
  struct mt_join_waiter waiter={.task=t,.ctx=t->ctx,.condition=PTHREAD_COND_INITIALIZER,
#if MT_ADAPTIVE_SPLIT
    .can_help=mt_stack_available(),
#else
    .can_help=1,.minimum_depth=mt_join_help_depth>=2 ? t->depth : 0,
#endif
  };
  mt_leave(); uint64_t park_count=0,park_ns=0;
  pthread_mutex_lock(&mt.pool_lock);
  waiter.next=mt.waiters; mt.waiters=&waiter; ++mt.join_waiters;
  while(!atomic_load_explicit(&t->done,memory_order_acquire) && !*mt_find_waited_locked(t)) {
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_add_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
    waiter.notified=0;
    uint64_t started=mt.metrics_enabled ? mt_now() : 0;
    pthread_cond_wait(&waiter.condition,&mt.pool_lock);
    if(mt.metrics_enabled) { ++park_count; park_ns+=mt_now()-started; }
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_sub_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
  }
  struct mt_join_waiter **link=&mt.waiters;
  while(*link!=&waiter) { assert(*link); link=&(*link)->next; }
  *link=waiter.next; --mt.join_waiters;
  pthread_mutex_unlock(&mt.pool_lock);
  pthread_cond_destroy(&waiter.condition);
  mt_enter(); mt_metric_add(MT_JOIN_PARKS,park_count); mt_metric_add(MT_JOIN_WAIT_NS,park_ns);
}
#endif
static void mt_join(struct mt_task *t) {
  mt_metric_add(MT_JOIN_CALLS,1);
#if MT_JOIN_POLICY==2
  unsigned idle=0;
#endif
  while(!atomic_load_explicit(&t->done,memory_order_acquire)) {
    mt_safe();
#if MT_JOIN_POLICY
    struct mt_task *other=mt_pop_waited(t);
#else
    struct mt_task *other=mt_pop(t->ctx,t->depth-1);
#endif
    if(other) { atomic_fetch_add(&mt.helped,1);
#if MT_JOIN_POLICY
      ++mt_join_help_depth;
#endif
      mt_execute(other);
#if MT_JOIN_POLICY
      --mt_join_help_depth;
#endif
#if MT_JOIN_POLICY==2
      idle=0;
#endif
    }
#if MT_JOIN_POLICY==2
    else if(idle++<8) sched_yield();
#endif
#if MT_JOIN_POLICY>=3
    else mt_wait_progress(t);
#else
    else { struct timespec delay={.tv_nsec=50000}; nanosleep(&delay,NULL); }
#endif
  }
}
static void *mt_worker(void *arg) {
  mt_worker_id=(unsigned)(uintptr_t)arg;
  for(;;) {
    /* Stay registered across consecutive jobs, but poll with no pool lock
       held so a collector/snapshot can always complete its rendezvous. */
    if(mt_entered) mt_safe();
    pthread_mutex_lock(&mt.pool_lock);
    struct mt_task **link;
    for(;;) {
      link=&mt.queue;
#if MT_JOIN_POLICY==4
      struct mt_task **best=NULL;
      while(*link) {
        struct mt_task *candidate=*link;
        if((!candidate->target || candidate->target==mt_worker_id) &&
           (!best || candidate->priority<(*best)->priority)) best=link;
        link=&candidate->next;
      }
      if(best) link=best;
#else
      while(*link && (*link)->target && (*link)->target!=mt_worker_id) link=&(*link)->next;
#endif
      if(*link || mt.stopping) break;
      if(mt_entered) {
        /* Leave outside pool_lock, then recheck before sleeping: a producer
           can publish in this interval and its notification must not be lost. */
        pthread_mutex_unlock(&mt.pool_lock); mt_leave();
        pthread_mutex_lock(&mt.pool_lock); continue;
      }
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_add_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
      struct mt_activity *metrics=mt.metrics_enabled ? &mt.worker_metrics[mt_worker_id-1] : NULL;
      if(metrics) { ++metrics->pool_waits; metrics->pool_wait_started=mt_now(); }
      struct mt_worker_wake *wake=&mt.worker_wakes[mt_worker_id-1];
      wake->sleeping=1;
      pthread_cond_wait(&wake->condition,&mt.pool_lock);
      wake->sleeping=0;
      if(metrics) { metrics->pool_wait_ns+=mt_now()-metrics->pool_wait_started; metrics->pool_wait_started=0; }
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_sub_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
    }
    if(mt.stopping) {
      pthread_mutex_unlock(&mt.pool_lock); if(mt_entered) mt_leave(); break;
    }
    struct mt_task *task=*link; *link=task->next; --mt.queued; mt_unqueue_task(task);
    pthread_mutex_unlock(&mt.pool_lock);
    if(!mt_entered) mt_enter();
    struct timespec begin,end;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&begin);
    mt_execute(task);
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&end);
    mt.worker_stats[mt_worker_id-1].cpu_ns+=(uint64_t)(end.tv_sec-begin.tv_sec)*1000000000+end.tv_nsec-begin.tv_nsec;
  }
  return NULL;
}
/* Configuration deliberately independent of the sequential C68 manager. */
static int mt_parse_size(const char *s,size_t *out) {
  if(!s || *s<'0' || *s>'9') return 0;
  size_t n=0,m=1;
  while(*s>='0' && *s<='9') { unsigned d=*s++-'0'; if(n>(SIZE_MAX-d)/10) return 0; n=n*10+d; }
  if(*s) {
    const char *units="KMGTPE",*p=strchr(units,*s++); if(!p) return 0;
    size_t power=(size_t)(p-units)+1,base=1000;
    if(*s=='i') { base=1024; ++s; }
    if(*s!='o' && *s!='B') return 0;
    ++s;
    for(size_t i=0;i<power;i++) { if(m>SIZE_MAX/base) return 0; m*=base; }
  }
  if(*s || !n || n>SIZE_MAX/m) return 0;
  *out=n*m; return 1;
}
static size_t mt_read_limit(const char *path) {
  FILE *f=fopen(path,"r"); if(!f) return SIZE_MAX;
  char s[128]; size_t n=SIZE_MAX;
  if(fgets(s,sizeof(s),f)) {
    s[strcspn(s,"\r\n")]=0; char *end; errno=0;
    unsigned long long value=strtoull(s,&end,10);
    if(!errno && !*end && *s>='0' && *s<='9' && value<=SIZE_MAX) n=(size_t)value;
  }
  fclose(f); return n;
}
static size_t mt_default_limit(void) {
  long pages=sysconf(_SC_PHYS_PAGES),page=sysconf(_SC_PAGESIZE);
  size_t n=pages>0 && page>0 && (size_t)pages<=SIZE_MAX/(size_t)page ? (size_t)pages*page : SIZE_MAX;
  size_t c=mt_read_limit("/sys/fs/cgroup/memory.max"); if(c<n) n=c;
  c=mt_read_limit("/sys/fs/cgroup/memory/memory.limit_in_bytes"); if(c<n) n=c;
  FILE *f=fopen("/proc/self/cgroup","r"); char line[4096],path[8192];
  if(f) { while(fgets(line,sizeof(line),f)) {
    char *a=strchr(line,':'); if(!a) continue; char *b=strchr(a+1,':'); if(!b) continue;
    *b++=0; b[strcspn(b,"\r\n")]=0;
    int v2=b==a+2; if(!v2 && !strstr(a+1,"memory")) continue;
    if(*b!='/' || strstr(b,"..")) continue;
    const char *base=v2 ? "/sys/fs/cgroup" : "/sys/fs/cgroup/memory";
    snprintf(path,sizeof(path),"%s%s",base,b);
    do {
      size_t len=strlen(path); snprintf(path+len,sizeof(path)-len,"/%s",v2 ? "memory.max" : "memory.limit_in_bytes");
      c=mt_read_limit(path); if(c<n) n=c; path[len]=0;
      char *slash=strrchr(path,'/'); if(!slash || (size_t)(slash-path)<strlen(base)) break; *slash=0;
    } while(1);
  } fclose(f); }
  struct rlimit lim;
  if(!getrlimit(RLIMIT_AS,&lim) && lim.rlim_cur!=RLIM_INFINITY && lim.rlim_cur<n) n=(size_t)lim.rlim_cur;
  return n/2;
}
#ifdef __linux__
struct mt_cpu_topology { int cpu, socket, core; };
struct mt_affinity_plan {
  void *storage;
  size_t bytes;
  cpu_set_t *original, *caller, *single;
  int caller_changed;
};
/* Prefer the package with the most available physical cores, then logical
   CPUs, then the smallest package ID. Input CPUs are ordered by Linux ID.
   List one thread of each core before its SMT siblings. */
static int mt_order_socket(const struct mt_cpu_topology *cpus,size_t count,int *order,
                           int *socket,unsigned *cores,unsigned *logical) {
  *socket=-1; *cores=*logical=0;
  for(size_t i=0;i<count;i++) {
    size_t previous=0; while(previous<i && cpus[previous].socket!=cpus[i].socket) ++previous;
    if(previous<i) continue;
    unsigned physical=0,threads=0;
    for(size_t j=0;j<count;j++) if(cpus[j].socket==cpus[i].socket) {
      ++threads; size_t k=0;
      while(k<j && (cpus[k].socket!=cpus[j].socket || cpus[k].core!=cpus[j].core)) ++k;
      if(k==j) ++physical;
    }
    if(physical>*cores || (physical==*cores && (threads>*logical ||
       (threads==*logical && cpus[i].socket<*socket)))) {
      *socket=cpus[i].socket; *cores=physical; *logical=threads;
    }
  }
  if(*socket<0) return 3;
  size_t n=0;
  for(unsigned sibling=0;sibling<2;sibling++) for(size_t i=0;i<count;i++) if(cpus[i].socket==*socket) {
    size_t k=0; while(k<i && (cpus[k].socket!=*socket || cpus[k].core!=cpus[i].core)) ++k;
    if((k<i)==sibling) order[n++]=cpus[i].cpu;
  }
  assert(n==*logical); return 0;
}
static int mt_cpu_topology_value(int cpu,const char *field,int *out) {
  char path[160]; snprintf(path,sizeof(path),"/sys/devices/system/cpu/cpu%d/topology/%s",cpu,field);
  FILE *f=fopen(path,"r"); if(!f) return 0;
  int ok=fscanf(f,"%d",out)==1 && *out>=0; fclose(f); return ok;
}
/* All setup allocations are charged to the manager. Grow the CPU mask if
   Linux's mask exceeds CPU_SETSIZE; CPU IDs can be sparse or above 1023. */
static int mt_affinity_prepare(struct mt_affinity_plan *plan) {
  long configured=sysconf(_SC_NPROCESSORS_CONF);
  size_t capacity=configured>CPU_SETSIZE ? (size_t)configured : CPU_SETSIZE;
  for(;;) {
    if(capacity>INT_MAX || capacity>SIZE_MAX/(sizeof(struct mt_cpu_topology)+sizeof(int))) return 2;
    plan->bytes=CPU_ALLOC_SIZE(capacity);
    capacity=plan->bytes*CHAR_BIT; if(capacity>INT_MAX) return 2;
    size_t topology_bytes=capacity*(sizeof(struct mt_cpu_topology)+sizeof(int));
    if(plan->bytes>(SIZE_MAX-topology_bytes)/3) return 2;
    plan->storage=mt_try_alloc(3*plan->bytes+topology_bytes,0); if(!plan->storage) return 2;
    plan->original=plan->storage;
    plan->caller=(cpu_set_t *)((char *)plan->storage+plan->bytes);
    plan->single=(cpu_set_t *)((char *)plan->storage+2*plan->bytes);
    if(!sched_getaffinity(0,plan->bytes,plan->original)) break;
    int error=errno; mt_free(plan->storage); plan->storage=NULL;
    if(error!=EINVAL) return 3;
    if(capacity>(size_t)INT_MAX/2) return 3; capacity*=2;
  }
  struct mt_cpu_topology *cpus=(struct mt_cpu_topology *)((char *)plan->storage+3*plan->bytes);
  int *order=(int *)(cpus+capacity); size_t count=0;
  for(size_t i=0;i<capacity;i++) if(CPU_ISSET_S(i,plan->bytes,plan->original)) {
    struct mt_cpu_topology *cpu=&cpus[count++]; cpu->cpu=(int)i;
    if(!mt_cpu_topology_value(cpu->cpu,"physical_package_id",&cpu->socket) ||
       !mt_cpu_topology_value(cpu->cpu,"core_id",&cpu->core)) return 3;
  }
  int status=mt_order_socket(cpus,count,order,&mt.socket_id,&mt.socket_cores,&mt.socket_cpus);
  if(status) return status;
  mt.worker_cpus=mt_try_alloc(mt.workers*sizeof(*mt.worker_cpus),0); if(!mt.worker_cpus) return 2;
  CPU_ZERO_S(plan->bytes,plan->caller);
  for(unsigned w=0;w<mt.workers;w++) {
    mt.worker_cpus[w]=order[w%mt.socket_cpus];
    CPU_SET_S(mt.worker_cpus[w],plan->bytes,plan->caller);
  }
  /* OCaml is monothreaded: keep its native calls and first-touch allocations
     on the same package as the pool. Existing unrelated threads are untouched. */
  if(pthread_setaffinity_np(pthread_self(),plan->bytes,plan->caller)) return 3;
  plan->caller_changed=1; return 0;
}
#endif
static pthread_mutex_t *mt_segment_lock(unsigned index) {
  unsigned stride=MT_CACHE_COUNT+1, slot=index%stride;
  struct mt_shard *shard=&mt.shards[index/stride];
  return slot ? &shard->cache[slot-1].lock : &shard->lock;
}
/* 0 success, 1 invalid configuration, 2 memory/thread failure, 3 affinity/topology failure. */
int backend_68mt_init(unsigned workers,unsigned segments) {
#ifndef __linux__
  (void)workers; (void)segments; return 3;
#else
  if(!workers || !segments || (segments&(segments-1)) || workers>1024 || segments>(1u<<20)) return 1;
  pthread_mutex_lock(&mt.init_lock);
  if(mt.initialized) {
    int result=workers==mt.workers && segments==mt.segments ? 0 : 1;
    pthread_mutex_unlock(&mt.init_lock); return result;
  }
  const char *setting=getenv("ROBDD_C68MT_MEMORY_LIMIT");
  if(setting && !mt_parse_size(setting,&mt.limit)) { pthread_mutex_unlock(&mt.init_lock); return 1; }
  if(!setting) mt.limit=mt_default_limit();
  mt.workers=workers; mt.segments=segments; mt.queue_cap=4*workers;
  mt.segment_shift=0; while((1u<<mt.segment_shift)<segments) ++mt.segment_shift;
  mt.split_depth=0; while(((size_t)1<<mt.split_depth)<4*workers) ++mt.split_depth;
  size_t stack=MT_STACK+(size_t)sysconf(_SC_PAGESIZE);
  mt.stack_bytes=stack*workers;
  if(mt.stack_bytes>SIZE_MAX-sizeof(mt) || mt.stack_bytes+sizeof(mt)>mt.limit) {
    mt.workers=mt.segments=0; mt.stack_bytes=0;
    pthread_mutex_unlock(&mt.init_lock); return 2;
  }
  mt.used=mt.peak=mt.stack_bytes+sizeof(mt);
  struct mt_affinity_plan affinity={0}; unsigned locks=0,created=0; pthread_attr_t attr;
  int status=mt_affinity_prepare(&affinity); if(status) goto failure;
  status=2;
  /* mt_try_alloc promises max_align_t, not a cache line. Keep its original
     pointer for accounting/free, and align the zeroed array within a charged
     payload large enough for the complete array plus worst-case padding. */
  if(segments>(SIZE_MAX-(MT_CACHE_LINE-1))/sizeof(*mt.shards)) goto failure;
  mt.shards_storage=mt_try_alloc((size_t)segments*sizeof(*mt.shards)+MT_CACHE_LINE-1,0);
  mt.shards=mt.shards_storage ? (struct mt_shard *)(((uintptr_t)mt.shards_storage+MT_CACHE_LINE-1)&~(uintptr_t)(MT_CACHE_LINE-1)) : NULL;
  mt.threads=mt_try_alloc(workers*sizeof(*mt.threads),0);
  mt.worker_stats=mt_try_alloc(workers*sizeof(*mt.worker_stats),0);
  mt.worker_wakes_storage=mt_try_alloc(workers*sizeof(*mt.worker_wakes)+MT_CACHE_LINE-1,0);
  mt.worker_wakes=mt.worker_wakes_storage ? (struct mt_worker_wake *)
    (((uintptr_t)mt.worker_wakes_storage+MT_CACHE_LINE-1)&~(uintptr_t)(MT_CACHE_LINE-1)) : NULL;
  const char *metrics_setting=getenv("ROBDD_C68MT_METRICS");
  mt.metrics_enabled=metrics_setting && !strcmp(metrics_setting,"1");
  mt.worker_metrics=mt.metrics_enabled ? mt_try_alloc(workers*sizeof(*mt.worker_metrics),0) : NULL;
  status=2;
  if(!mt.shards || !mt.threads || !mt.worker_stats || !mt.worker_wakes || (mt.metrics_enabled && !mt.worker_metrics)) goto failure;
  for(;mt.worker_wakes_ready<workers;mt.worker_wakes_ready++)
    if(pthread_cond_init(&mt.worker_wakes[mt.worker_wakes_ready].condition,NULL)) goto failure;
  for(;locks<(MT_CACHE_COUNT+1)*segments;locks++) if(pthread_mutex_init(mt_segment_lock(locks),NULL)) goto failure;
  if(pthread_attr_init(&attr)) goto failure;
  int error=pthread_attr_setstacksize(&attr,MT_STACK);
  if(!error) error=pthread_attr_setguardsize(&attr,(size_t)sysconf(_SC_PAGESIZE));
  if(!error) for(;created<workers;created++) {
    CPU_ZERO_S(affinity.bytes,affinity.single); CPU_SET_S(mt.worker_cpus[created],affinity.bytes,affinity.single);
    if(pthread_attr_setaffinity_np(&attr,affinity.bytes,affinity.single)) { status=3; break; }
    error=pthread_create(&mt.threads[created],&attr,mt_worker,(void *)(uintptr_t)(created+1));
    if(error) { if(error==EINVAL) status=3; break; }
  }
  pthread_attr_destroy(&attr);
  if(error || created!=workers) goto failure;
  mt_free(affinity.storage);
  mt.initialized=1; pthread_mutex_unlock(&mt.init_lock); return 0;
failure:
  pthread_mutex_lock(&mt.pool_lock); mt.stopping=1; mt_wake_all_workers_locked(); pthread_mutex_unlock(&mt.pool_lock);
  for(unsigned i=0;i<created;i++) pthread_join(mt.threads[i],NULL);
  for(unsigned i=0;i<mt.worker_wakes_ready;i++) pthread_cond_destroy(&mt.worker_wakes[i].condition);
  mt.worker_wakes_ready=0; mt_free(mt.worker_wakes_storage);
  mt.worker_wakes_storage=NULL; mt.worker_wakes=NULL;
  for(unsigned i=0;i<locks;i++) pthread_mutex_destroy(mt_segment_lock(i));
  mt_free(mt.shards_storage); mt.shards_storage=NULL; mt_free(mt.threads); mt_free(mt.worker_stats); mt.shards=NULL; mt.threads=NULL; mt.worker_stats=NULL;
  mt_free(mt.worker_metrics); mt.worker_metrics=NULL; mt.metrics_enabled=0;
  mt_free(mt.worker_cpus); mt.worker_cpus=NULL;
  if(affinity.caller_changed) {
    /* Restore the exact incoming mask on failed initialization. A restore
       failure is reported as affinity failure, never silently ignored. */
    if(pthread_setaffinity_np(pthread_self(),affinity.bytes,affinity.original)) status=3;
  }
  mt_free(affinity.storage);
  mt.socket_id=-1; mt.socket_cores=mt.socket_cpus=0;
  mt.stopping=0; mt.used=mt.peak=mt.stack_bytes=0; mt.workers=mt.segments=0;
  pthread_mutex_unlock(&mt.init_lock); return status;
#endif
}
