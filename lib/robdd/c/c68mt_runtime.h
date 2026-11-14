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
#define MT_SLAB_N 256
#define MT_STACK (2u * 1024 * 1024)
#ifndef MT_PARALLEL_THRESHOLD
#define MT_PARALLEL_THRESHOLD 30
#endif
struct mt_slab { struct mt_slab *next; struct robdd_s nodes[MT_SLAB_N]; };
struct mt_unique { struct robdd_s **slots; size_t cap, count; };
struct mt_key { uint64_t a, b, vars[4]; unsigned tags, op; };
struct mt_entry { struct mt_key key; mt_bdd result; unsigned used; };
struct mt_generation { struct mt_entry *slots; size_t cap, count; };
struct mt_cache { struct mt_generation recent, old; uint64_t hits_new,hits_old,misses,promotions,rotations,evictions; };
struct mt_shard {
  pthread_mutex_t lock;
  struct mt_unique unique;
  struct mt_cache cache[3];
  uint64_t make_calls, unique_hits, inserts, probes, max_probe, wait_ns;
  uint64_t hits_new, hits_old, misses, promotions, rotations, evictions;
};
/* Adaptive: tasks counts queued recursive tasks; executing tasks return their
   slot on claim. Suspended parent frames live on the separately bounded stack.
   Legacy comparison: tasks counts all in-flight recursive tasks. */
struct mt_context { uint64_t vars[4]; unsigned below[256]; _Atomic unsigned tasks; _Atomic int failed; };
static _Thread_local struct mt_context *mt_current_context;
static _Thread_local unsigned mt_current_depth;
static _Thread_local uintptr_t mt_stack_anchor;
struct mt_worker_stats { uint64_t tasks, cpu_ns, uid_next, uid_end; struct robdd_s *local_free; };
struct mt_task {
  struct mt_task *next;
  mt_bdd a, b, result;
  const void *const *values;
  size_t length;
  unsigned op, depth, root, multi, target, priority;
  struct mt_context *ctx;
  _Atomic int done;
};
static struct {
  pthread_mutex_t init_lock, memory_lock, world_lock, pool_lock, slab_lock;
  pthread_cond_t world_cond, pool_cond, completion_cond, join_cond;
  unsigned join_waiters;
  size_t limit, used, peak, stack_bytes;
  unsigned workers, segments, split_depth, initialized, stopping;
  unsigned active, recovery_full;
  _Atomic unsigned collecting, seeking;
  struct mt_shard *shards;
  pthread_t *threads;
  struct mt_worker_stats *worker_stats;
  struct mt_task *queue;
  size_t queued, queue_cap;
  struct mt_slab *slabs;
  struct robdd_s *free_nodes;
  uint64_t next_uid;
  uint64_t refused, collections, purges_old, purges_new, gc_ns, reclaimed;
  uint64_t recovery_pause_ns, recovery_wait_ns;
  _Atomic uint64_t tasks, helped, duplicate, operations;
} mt = {
  .init_lock=PTHREAD_MUTEX_INITIALIZER, .memory_lock=PTHREAD_MUTEX_INITIALIZER,
  .world_lock=PTHREAD_MUTEX_INITIALIZER, .pool_lock=PTHREAD_MUTEX_INITIALIZER,
  .slab_lock=PTHREAD_MUTEX_INITIALIZER, .world_cond=PTHREAD_COND_INITIALIZER, .join_cond=PTHREAD_COND_INITIALIZER,
  .pool_cond=PTHREAD_COND_INITIALIZER, .completion_cond=PTHREAD_COND_INITIALIZER
};
static _Thread_local unsigned mt_entered;
static _Thread_local unsigned mt_worker_id;
static uint64_t mt_now(void) {
  struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t);
  return (uint64_t)t.tv_sec*1000000000 + t.tv_nsec;
}
static mt_bdd mt_table(uint64_t bits) { return robdd_of_table(bits); }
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
static int mt_marked(const struct robdd_s *n) { return !!(n->true.flags&MT_MARK); }
static int mt_published(const struct robdd_s *n) { return !!(n->true.flags&MT_PUBLISHED); }
/* Unused slots overlay the low edge, as C68 NOMALLOC overlays free nodes. */
static struct robdd_s *mt_next(const struct robdd_s *n) { return n->false.r.binary; }
static void mt_set_next(struct robdd_s *n,struct robdd_s *next) { n->false.r.binary=next; }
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
  uint64_t h=mt_mix(k->a)^mt_mix(k->b+17)^mt_mix(k->tags+8*k->op);
  if(k->op) for(unsigned i=0;i<4;i++) h^=mt_mix(k->vars[i]+i);
  return h;
}
static int mt_key_eq(const struct mt_key *a,const struct mt_key *b) {
  return a->a==b->a && a->b==b->b && a->tags==b->tags && a->op==b->op &&
    (!a->op || !memcmp(a->vars,b->vars,sizeof(a->vars)));
}
static struct mt_key mt_key_make(mt_bdd a,mt_bdd b,unsigned op,struct mt_context *ctx) {
  if(mt_tag(a)>mt_tag(b) || (mt_tag(a)==mt_tag(b) && mt_identity(a)>mt_identity(b))) {
    mt_bdd t=a; a=b; b=t;
  }
  struct mt_key k={.a=mt_identity(a),.b=mt_identity(b),.tags=mt_tag(a)+4*mt_tag(b),.op=op};
  if(op) memcpy(k.vars,ctx->vars,sizeof(k.vars));
  return k;
}
static void mt_enter(void) {
  if(mt_entered++) return;
  pthread_mutex_lock(&mt.world_lock);
  while(mt.collecting) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
  ++mt.active; pthread_mutex_unlock(&mt.world_lock);
}
static void mt_leave(void) {
  assert(mt_entered);
  if(--mt_entered) return;
  pthread_mutex_lock(&mt.world_lock); --mt.active;
  pthread_cond_broadcast(&mt.world_cond); pthread_mutex_unlock(&mt.world_lock);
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
union mt_header { size_t bytes; max_align_t align; };
static void *mt_try_alloc(size_t bytes,int optional) {
  if(bytes>SIZE_MAX-sizeof(union mt_header)) return NULL;
  size_t n=bytes+sizeof(union mt_header);
  pthread_mutex_lock(&mt.memory_lock);
  size_t ceiling=optional ? mt.limit-mt.limit/10 : mt.limit;
  if(n>ceiling || mt.used>ceiling-n || (optional && n>(ceiling-mt.used)/8)) {
    ++mt.refused; pthread_mutex_unlock(&mt.memory_lock); return NULL;
  }
  mt.used+=n; if(mt.used>mt.peak) mt.peak=mt.used;
  pthread_mutex_unlock(&mt.memory_lock);
  union mt_header *h=calloc(1,n);
  if(!h) { pthread_mutex_lock(&mt.memory_lock); mt.used-=n; ++mt.refused;
    pthread_mutex_unlock(&mt.memory_lock); return NULL; }
  h->bytes=n; return h+1;
}
static void mt_free(void *p) {
  if(!p) return;
  union mt_header *h=(union mt_header *)p-1; size_t n=h->bytes; free(h);
  pthread_mutex_lock(&mt.memory_lock); assert(mt.used>=n); mt.used-=n;
  pthread_mutex_unlock(&mt.memory_lock);
}
static void mt_drop_generation(struct mt_generation *g) {
  for(size_t i=0;i<g->cap;i++) if(g->slots[i].used==1) mt_unpin(g->slots[i].result);
  mt_free(g->slots); memset(g,0,sizeof(*g));
}
static void mt_mark(struct robdd_s *n) {
  if(!n || mt_marked(n)) return;
  n->true.flags|=MT_MARK;
  if(n->true.i==binary) mt_mark(n->true.r.binary);
  if(n->false.i==binary) mt_mark(n->false.r.binary);
}
/* All mutators are parked. GC never allocates and never needs segment locks. */
static void mt_collect_world(int full) {
  uint64_t started=mt_now(); size_t before;
  pthread_mutex_lock(&mt.memory_lock); before=mt.used; pthread_mutex_unlock(&mt.memory_lock);
  for(unsigned s=0;s<mt.segments;s++) for(unsigned c=0;c<3;c++) {
    struct mt_cache *cache=&mt.shards[s].cache[c];
    mt.shards[s].evictions+=cache->old.count; cache->evictions+=cache->old.count;
    mt_drop_generation(&cache->old);
    if(full) { mt.shards[s].evictions+=cache->recent.count; cache->evictions+=cache->recent.count; mt_drop_generation(&cache->recent); }
  }
  ++mt.purges_old; if(full) ++mt.purges_new;
  if(full) {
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
          n->true.flags&=~MT_MARK;
          if(!mt_published(n)) continue; /* pinned reservation, not published yet */
          uint64_t h=mt_node_hash(robdd_var(n),n->true,n->false);
          struct mt_unique *u=&mt.shards[h&(mt.segments-1)].unique;
          size_t k=(h/mt.segments)&(u->cap-1);
          while(u->slots[k]) k=(k+1)&(u->cap-1);
          u->slots[k]=n; ++u->count;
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
static void mt_recover(int full) {
  assert(mt_entered);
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
    uint64_t pause_started=mt_now();
    mt.collecting=1; mt.recovery_full=full; --mt.active;
    while(mt.active) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
    mt.recovery_wait_ns+=mt_now()-pause_started;
    mt_collect_world(mt.recovery_full);
    mt.recovery_pause_ns+=mt_now()-pause_started;
    ++mt.active; mt.collecting=0;
    pthread_cond_broadcast(&mt.world_cond); pthread_mutex_unlock(&mt.world_lock);
    return;
  }
}

static void *mt_alloc(size_t n) {
  void *p=mt_try_alloc(n,0);
  if(!p) { mt_recover(0); p=mt_try_alloc(n,0); }
  if(!p) { mt_recover(1); p=mt_try_alloc(n,0); }
  return p;
}
static void mt_lock(struct mt_shard *s) {
  if(!pthread_mutex_trylock(&s->lock)) return;
  uint64_t t=mt_now(); pthread_mutex_lock(&s->lock); s->wait_ns+=mt_now()-t;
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
static mt_bdd mt_intern(unsigned var,mt_bdd high,mt_bdd low,unsigned neg,struct mt_context *ctx) {
  uint64_t hash=mt_node_hash(var,high,low);
  struct mt_shard *s=&mt.shards[hash&(mt.segments-1)];
  struct robdd_s *candidate=NULL;
  struct robdd_s **replacement=NULL; size_t replacement_cap=0;
  for(;;) {
    mt_safe(); mt_lock(s); ++s->make_calls;
    struct mt_unique *u=&s->unique;
    size_t k=u->cap ? (hash/mt.segments)&(u->cap-1) : 0, probes=0;
    while(u->cap && u->slots[k]) {
      struct robdd_s *n=u->slots[k]; ++probes;
      if(robdd_var(n)==(int)var && mt_eq(n->true,high) && mt_eq(n->false,low)) {
        mt_bdd out={.r.binary=n,.i=binary,.not=neg}; mt_pin(out); ++s->unique_hits;
        s->probes+=probes; if(probes>s->max_probe) s->max_probe=probes;
        pthread_mutex_unlock(&s->lock);
        if(candidate) { robdd_set_refcount(candidate,0); mt_return_slot(candidate); atomic_fetch_add(&mt.duplicate,1); }
        mt_free(replacement); return out;
      }
      k=(k+1)&(u->cap-1);
    }
    s->probes+=probes; if(probes>s->max_probe) s->max_probe=probes;
    if(!candidate) {
      pthread_mutex_unlock(&s->lock); candidate=mt_slot();
      if(!candidate) break;
      candidate->true=high; candidate->false=low;
      candidate->true.flags&=3; candidate->false.flags&=3;
      robdd_set_header(candidate,var,1);
      /* The candidate is pinned and fully initialized before a possible GC.
         It is not interned yet, so give it an identity before any safepoint. */
      struct mt_worker_stats *worker=mt_worker_id ? &mt.worker_stats[mt_worker_id-1] : NULL;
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
        struct robdd_s *n=u->slots[j];
        size_t pos=(mt_node_hash(robdd_var(n),n->true,n->false)/mt.segments)&(replacement_cap-1);
        while(replacement[pos]) pos=(pos+1)&(replacement_cap-1);
        replacement[pos]=n;
      }
      struct robdd_s **old=u->slots; u->slots=replacement; u->cap=replacement_cap;
      replacement=NULL; replacement_cap=0;
      k=(hash/mt.segments)&(u->cap-1); while(u->slots[k]) k=(k+1)&(u->cap-1);
      candidate->true.flags|=MT_PUBLISHED; u->slots[k]=candidate; ++u->count; ++s->inserts;
      pthread_mutex_unlock(&s->lock); mt_free(old);
    } else {
      candidate->true.flags|=MT_PUBLISHED; u->slots[k]=candidate; ++u->count; ++s->inserts; pthread_mutex_unlock(&s->lock);
    }
    mt_free(replacement); return (mt_bdd){.r.binary=candidate,.i=binary,.not=neg};
  }
  if(candidate) { robdd_set_refcount(candidate,0); mt_return_slot(candidate); }
  mt_free(replacement); atomic_store(&ctx->failed,1); return mt_table(0);
}static size_t mt_gen_pos(struct mt_generation *g,const struct mt_key *key,uint64_t h) {
  size_t k=(h/mt.segments)&(g->cap-1);
  while(g->slots[k].used && (g->slots[k].used!=1 || !mt_key_eq(&g->slots[k].key,key))) k=(k+1)&(g->cap-1);
  return k;
}
static void mt_gen_add(struct mt_generation *g,const struct mt_key *key,uint64_t h,mt_bdd result) {
  size_t k=mt_gen_pos(g,key,h);
  if(!g->slots[k].used) {
    g->slots[k]=(struct mt_entry){.key=*key,.result=mt_copy(result),.used=1}; ++g->count;
  }
}
static int mt_cache_find(const struct mt_key *key,mt_bdd *out) {
  uint64_t h=mt_key_hash(key); struct mt_shard *s=&mt.shards[h&(mt.segments-1)];
  mt_lock(s); struct mt_cache *c=&s->cache[key->op];
  if(c->recent.cap) {
    size_t k=mt_gen_pos(&c->recent,key,h);
    if(c->recent.slots[k].used==1) { *out=mt_copy(c->recent.slots[k].result); ++s->hits_new; ++c->hits_new;
      pthread_mutex_unlock(&s->lock); return 1; }
  }
  if(c->old.cap) {
    size_t k=mt_gen_pos(&c->old,key,h);
    if(c->old.slots[k].used==1) {
      *out=mt_copy(c->old.slots[k].result); ++s->hits_old; ++c->hits_old;
      /* Tombstones preserve old probing chains after a promotion. */
      if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
        mt_gen_add(&c->recent,key,h,*out); ++s->promotions; ++c->promotions;
        mt_unpin(c->old.slots[k].result); c->old.slots[k].used=2; --c->old.count;
      }
      pthread_mutex_unlock(&s->lock); return 1;
    }
  }
  ++s->misses; ++c->misses; pthread_mutex_unlock(&s->lock); return 0;
}
static void mt_cache_insert(const struct mt_key *key,mt_bdd result) {
  /* As in C68's result_cache_insert68: a failed computation may have returned
     a placeholder false value. It must never become a persistent cache hit. */
  if(mt_current_context && atomic_load(&mt_current_context->failed)) return;
  uint64_t h=mt_key_hash(key); struct mt_shard *s=&mt.shards[h&(mt.segments-1)];
  mt_lock(s); struct mt_cache *c=&s->cache[key->op];
  if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
    mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&s->lock); return;
  }
  size_t cap=c->recent.cap ? c->recent.cap*2 : 16;
  pthread_mutex_unlock(&s->lock);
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
    if(!slots) { mt_recover(0); slots=mt_try_alloc(cap*sizeof(*slots),1); }
    if(!slots) return;
  }
  mt_lock(s); c=&s->cache[key->op];
  if(c->recent.cap && (c->recent.count+1)*4<c->recent.cap*3) {
    mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&s->lock); mt_free(slots); return;
  }
  struct mt_generation retired={0};
  if(cap>c->recent.cap) {
    struct mt_generation grown={.slots=slots,.cap=cap};
    for(size_t i=0;i<c->recent.cap;i++) if(c->recent.slots[i].used==1) {
      struct mt_entry *e=&c->recent.slots[i]; mt_gen_add(&grown,&e->key,mt_key_hash(&e->key),e->result);
    }
    retired=c->recent; c->recent=grown;
  } else {
    retired=c->old; c->old=c->recent; c->recent=(struct mt_generation){.slots=slots,.cap=cap}; ++s->rotations; ++c->rotations;
    s->evictions+=retired.count; c->evictions+=retired.count;
  }
  mt_gen_add(&c->recent,key,h,result); pthread_mutex_unlock(&s->lock);
  mt_drop_generation(&retired);
}
static int mt_selected(struct mt_context *c,unsigned var) { return (c->vars[var/64]>>(var%64))&1; }
static void mt_context_init(struct mt_context *c,const int *vars,size_t n) {
  memset(c,0,sizeof(*c)); atomic_init(&c->tasks,0); atomic_init(&c->failed,0);
  for(size_t i=0;i<n;i++) if(vars[i]>=0 && vars[i]<=255) c->vars[vars[i]/64]|=UINT64_C(1)<<(vars[i]%64);
  unsigned any=0; for(unsigned i=0;i<256;i++) { any|=mt_selected(c,i); c->below[i]=any; }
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
static void mt_execute(struct mt_task *t) {
#if MT_ADAPTIVE_SPLIT
  uintptr_t saved_anchor=mt_stack_anchor;
  if(!saved_anchor) mt_stack_anchor=(uintptr_t)__builtin_frame_address(0);
#endif
  t->result=t->multi ? mt_multi(t->values,t->length,t->ctx,t->depth)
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
  if(mt.join_waiters) pthread_cond_broadcast(&mt.join_cond);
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
  pthread_cond_signal(&mt.pool_cond);
#if MT_JOIN_POLICY>=3
  if(mt.join_waiters) pthread_cond_broadcast(&mt.join_cond);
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
  pthread_cond_signal(&mt.pool_cond);
#if MT_JOIN_POLICY>=3
  if(mt.join_waiters) pthread_cond_broadcast(&mt.join_cond);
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
  mt_leave();
  pthread_mutex_lock(&mt.pool_lock);
  while(!atomic_load_explicit(&t->done,memory_order_acquire) && !*mt_find_waited_locked(t)) {
    ++mt.join_waiters;
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_add_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
    pthread_cond_wait(&mt.join_cond,&mt.pool_lock);
#if MT_ADAPTIVE_SPLIT
    atomic_fetch_sub_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
    --mt.join_waiters;
  }
  pthread_mutex_unlock(&mt.pool_lock);
  mt_enter();
}
#endif
static void mt_join(struct mt_task *t) {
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
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_add_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
      pthread_cond_wait(&mt.pool_cond,&mt.pool_lock);
#if MT_ADAPTIVE_SPLIT
      atomic_fetch_sub_explicit(&mt.seeking,1,memory_order_relaxed);
#endif
    }
    if(mt.stopping) { pthread_mutex_unlock(&mt.pool_lock); break; }
    struct mt_task *task=*link; *link=task->next; --mt.queued; mt_unqueue_task(task);
    pthread_mutex_unlock(&mt.pool_lock);
    mt_enter();
    struct timespec begin,end;
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&begin);
    mt_execute(task);
    clock_gettime(CLOCK_THREAD_CPUTIME_ID,&end);
    mt.worker_stats[mt_worker_id-1].cpu_ns+=(uint64_t)(end.tv_sec-begin.tv_sec)*1000000000+end.tv_nsec-begin.tv_nsec;
    mt_leave();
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
/* 0 success, 1 invalid configuration, 2 memory/thread creation failure. */
int backend_68mt_init(unsigned workers,unsigned segments) {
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
  mt.split_depth=0; while(((size_t)1<<mt.split_depth)<4*workers) ++mt.split_depth;
  size_t stack=MT_STACK+(size_t)sysconf(_SC_PAGESIZE);
  mt.stack_bytes=stack*workers;
  if(mt.stack_bytes>SIZE_MAX-sizeof(mt) || mt.stack_bytes+sizeof(mt)>mt.limit) {
    mt.workers=mt.segments=0; mt.stack_bytes=0;
    pthread_mutex_unlock(&mt.init_lock); return 2;
  }
  mt.used=mt.peak=mt.stack_bytes+sizeof(mt);
  mt.shards=mt_try_alloc(segments*sizeof(*mt.shards),0);
  mt.threads=mt_try_alloc(workers*sizeof(*mt.threads),0);
  mt.worker_stats=mt_try_alloc(workers*sizeof(*mt.worker_stats),0);
  unsigned locks=0,created=0; pthread_attr_t attr;
  if(!mt.shards || !mt.threads || !mt.worker_stats) goto failure;
  for(;locks<segments;locks++) if(pthread_mutex_init(&mt.shards[locks].lock,NULL)) goto failure;
  pthread_attr_init(&attr); pthread_attr_setstacksize(&attr,MT_STACK); pthread_attr_setguardsize(&attr,(size_t)sysconf(_SC_PAGESIZE));
  for(;created<workers;created++) if(pthread_create(&mt.threads[created],&attr,mt_worker,(void *)(uintptr_t)(created+1))) break;
  pthread_attr_destroy(&attr);
  if(created!=workers) goto failure;
  mt.initialized=1; pthread_mutex_unlock(&mt.init_lock); return 0;
failure:
  pthread_mutex_lock(&mt.pool_lock); mt.stopping=1; pthread_cond_broadcast(&mt.pool_cond); pthread_mutex_unlock(&mt.pool_lock);
  for(unsigned i=0;i<created;i++) pthread_join(mt.threads[i],NULL);
  for(unsigned i=0;i<locks;i++) pthread_mutex_destroy(&mt.shards[i].lock);
  mt_free(mt.shards); mt_free(mt.threads); mt_free(mt.worker_stats); mt.shards=NULL; mt.threads=NULL; mt.worker_stats=NULL;
  mt.stopping=0; mt.used=mt.peak=mt.stack_bytes=0; mt.workers=mt.segments=0;
  pthread_mutex_unlock(&mt.init_lock); return 2;
}
