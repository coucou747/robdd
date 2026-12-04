#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif
#include "backend.h"
#include "robdd_68mt.c"

static mt_bdd *mt_box(mt_bdd a) {
  mt_bdd *p=mt_alloc(sizeof(*p));
  if(p) *p=a; else mt_unpin(a);
  return p;
}
static void *mt_constant(int x) {
  mt_enter(); void *p=mt_box(mt_table(x ? UINT64_MAX : 0)); mt_leave(); return p;
}
static void *mt_node_native(int v,const void *t,const void *f) {
  if(v<0 || v>255) return NULL;
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  mt_bdd result=mt_make(v,*(const mt_bdd *)t,*(const mt_bdd *)f,&ctx);
  void *p=NULL; if(!atomic_load(&ctx.failed)) p=mt_box(result); else mt_unpin(result);
  mt_leave(); return p;
}
static int mt_top(const void *p) {
  mt_enter(); mt_bdd a=*(const mt_bdd *)p;
  int v=a.i==binary ? (int)robdd_var(a.r.binary) : table_top(a.r.table); mt_leave(); return v;
}
static int mt_children(const void *p,void **t,void **f) {
  mt_enter(); mt_bdd a=*(const mt_bdd *)p,high,low;
  if(a.i==binary) { high=robdd_high(a.r.binary); low=robdd_low(a.r.binary); if(a.not) { high=mt_not(high); low=mt_not(low); } }
  else { int v=table_top(a.r.table); if(v<0) { *t=*f=NULL; mt_leave(); return 0; }
    high=mt_table(table_branch(a.r.table,v,1)); low=mt_table(table_branch(a.r.table,v,0)); }
  /* Pin both children before an allocation may collect. */
  mt_pin(high); mt_pin(low);
  *t=mt_box(high); *f=mt_box(low);
  if(!*t || !*f) {
    if(*t) { mt_unpin(*(mt_bdd *)*t); mt_free(*t); }
    if(*f) { mt_unpin(*(mt_bdd *)*f); mt_free(*f); }
    *t=*f=NULL; mt_leave(); return 0;
  }
  mt_leave(); return 1;
}
static void mt_destroy(void *p) {
  if(!p) return;
  mt_enter(); mt_unpin(*(mt_bdd *)p); mt_free(p); mt_leave();
}
static struct robdd_key mt_key_native(const void *p) {
  mt_enter(); mt_bdd a=*(const mt_bdd *)p;
  struct robdd_key key={.kind=a.i==binary,.pointer=a.i==binary?(uintptr_t)a.r.binary:0,.bits=a.i==table?a.r.table:0,.negated=a.i==binary?a.not:0};
  mt_leave(); return key;
}
static int mt_equal_native(const void *a,const void *b) {
  mt_enter(); int eq=mt_eq(*(const mt_bdd *)a,*(const mt_bdd *)b); mt_leave(); return eq;
}
static void *mt_negate_native(const void *p) {
  mt_enter(); void *out=mt_box(mt_copy(mt_not(*(const mt_bdd *)p))); mt_leave(); return out;
}
/* Publish the complete batch before notifying its workers. Per-worker
   conditions preserve targeted affinity without a collective wakeup. */
static void mt_run_tasks(struct mt_task *tasks,unsigned count) {
  for(unsigned i=0;i<count;i++) {
    tasks[i].root=1; tasks[i].priority=256; atomic_init(&tasks[i].done,0);
  }
  for(;;) {
    mt_safe(); pthread_mutex_lock(&mt.pool_lock);
    if(mt.queued<=mt.queue_cap-count) break;
    pthread_mutex_unlock(&mt.pool_lock);
    struct timespec delay={.tv_nsec=50000}; nanosleep(&delay,NULL);
  }
  struct mt_task **tail=&mt.queue;
  while(*tail) tail=&(*tail)->next;
  for(unsigned i=0;i<count;i++) { *tail=&tasks[i]; tail=&tasks[i].next; }
  *tail=NULL; mt.queued+=count;
  for(unsigned i=0;i<count;i++) {
    /* Preserve the binary-root dispatch policy; only multi-AND batches and
       explicitly targeted roots restrict their notifications. */
    if(!tasks[i].multi && !tasks[i].target) mt_wake_all_workers_locked();
    else mt_wake_worker_locked(tasks[i].target);
  }
  pthread_mutex_unlock(&mt.pool_lock);
  mt_leave();
  pthread_mutex_lock(&mt.pool_lock);
  for(unsigned i=0;i<count;i++)
    while(!atomic_load_explicit(&tasks[i].done,memory_order_acquire))
      pthread_cond_wait(&mt.completion_cond,&mt.pool_lock);
  pthread_mutex_unlock(&mt.pool_lock);
  mt_enter();
}
static mt_bdd mt_run(struct mt_task *t) {
  mt_run_tasks(t,1); atomic_fetch_add(&mt.operations,1); return t->result;
}
struct mt_job { struct mt_context ctx; struct mt_task task; };
static inline int mt_table_operands(const void *a,const void *b) {
  return ((const mt_bdd *)a)->i==table && ((const mt_bdd *)b)->i==table;
}
/* No task or context cache can be touched by two immediate operands. */
static void *mt_binary_tables(const void *a,const void *b,unsigned mask,unsigned moves,int disjunction) {
  mt_enter();
  uint64_t left=((const mt_bdd *)a)->r.table,right=((const mt_bdd *)b)->r.table;
  uint64_t bits=disjunction ? left|right : project_table68(left&right,mask,moves);
  mt_metric_add(MT_PREFLIGHT_CALLS,1);
  atomic_fetch_add(&mt.operations,1);
  void *result=mt_box(mt_table(bits));
  mt_leave(); return result;
}
static unsigned mt_low_mask(const int *vars,size_t n) {
  unsigned mask=0;
  for(size_t i=0;i<n;i++) if((unsigned)vars[i]<6) mask|=1u<<vars[i];
  return mask;
}
static void *mt_binary_native(const void *a,const void *b,const int *vars,size_t n,
                              int op,unsigned work,const uint64_t *flip) {
  mt_enter();
  mt_bdd left=*(const mt_bdd *)a,right=*(const mt_bdd *)b;
  if(op==2) { left=mt_not(left); right=mt_not(right); }
  unsigned va=left.i==binary ? robdd_var(left.r.binary) : 5, vb=right.i==binary ? robdd_var(right.r.binary) : 5;
  unsigned top=va>vb ? va:vb;
  struct mt_context ctx; mt_context_init_below(&ctx,vars,n,top);
  mt_context_flip_below(&ctx,flip,top);
  ctx.limited=work!=0; atomic_store(&ctx.remaining,work);
  if((op==MT_CACHE_EXISTS || op==MT_CACHE_EXISTS_FLIP) && mt_cache_binary_pair(left,right))
    mt_cache_context_prepare(op,&ctx);
  unsigned actual_op=op==2 ? 0 : (unsigned)op;
  struct mt_key key; mt_bdd out; int failed;
  if(mt_apply_ready(left,right,&actual_op,&ctx,&key,&out)) {
    failed=atomic_load(&ctx.failed); atomic_fetch_add(&mt.operations,1);
  } else if(va<=MT_PARALLEL_THRESHOLD && vb<=MT_PARALLEL_THRESHOLD) {
    out=mt_apply(left,right,actual_op,&ctx,0); failed=atomic_load(&ctx.failed);
    atomic_fetch_add(&mt.operations,1);
  } else {
    struct mt_job *job=mt_alloc(sizeof(*job));
    if(!job) { mt_leave(); return NULL; }
    mt_context_init_below(&job->ctx,vars,n,top);
    mt_context_flip_below(&job->ctx,flip,top);
    job->ctx.limited=work!=0; atomic_store(&job->ctx.remaining,work);
    job->task=(struct mt_task){.a=left,.b=right,.op=actual_op,.ctx=&job->ctx};
    out=mt_run(&job->task); failed=atomic_load(&job->ctx.failed); mt_free(job);
  }
  if(op==2) out=mt_not(out);
  void *boxed=NULL;
  if(!failed) boxed=mt_box(out); else mt_unpin(out);
  mt_leave(); return boxed;
}
static void *mt_and_native(const void *a,const void *b) {
  if(mt_table_operands(a,b)) return mt_binary_tables(a,b,0,0,0);
  return mt_binary_native(a,b,NULL,0,0,0,NULL);
}
static void *mt_or_native(const void *a,const void *b) {
  if(mt_table_operands(a,b)) return mt_binary_tables(a,b,0,0,1);
  return mt_binary_native(a,b,NULL,0,2,0,NULL);
}
void *backend_68mt_bounded_exists(const void *a,const void *b,const int *vars,size_t n,unsigned work) {
  if(mt_table_operands(a,b)) return mt_binary_tables(a,b,mt_low_mask(vars,n),0,0);
  if(work && !n) return mt_binary_native(a,b,NULL,0,0,work,NULL);
  /* Splitting a mixed pair preserves its table operand and cannot raise the
     other operand's root. The recursion cannot touch this context cache. */
  if(!mt_cache_binary_pair(*(const mt_bdd *)a,*(const mt_bdd *)b))
    return mt_binary_native(a,b,vars,n,MT_CACHE_EXISTS,work,NULL);
  /* One external AndExists at a time; its workers never take this lock.
     Waiting outside mt_enter also keeps blocked callers out of the GC world. */
  pthread_mutex_lock(&mt.cache_context[0].entry_lock);
  void *out=mt_binary_native(a,b,vars,n,MT_CACHE_EXISTS,work,NULL);
  pthread_mutex_unlock(&mt.cache_context[0].entry_lock); return out;
}
void *backend_68mt_exists_flip(const void *a,const void *b,const int *vars,size_t n,
                               const uint64_t *flip) {
  if(mt_table_operands(a,b)) return mt_binary_tables(a,b,mt_low_mask(vars,n),flip ? (unsigned)flip[0]:0,0);
  if(!mt_cache_binary_pair(*(const mt_bdd *)a,*(const mt_bdd *)b))
    return mt_binary_native(a,b,vars,n,MT_CACHE_EXISTS_FLIP,0,flip);
  struct mt_cache_context *context=&mt.cache_context[MT_CACHE_EXISTS_FLIP-1];
  pthread_mutex_lock(&context->entry_lock);
  void *out=mt_binary_native(a,b,vars,n,MT_CACHE_EXISTS_FLIP,0,flip);
  pthread_mutex_unlock(&context->entry_lock); return out;
}
static void *mt_exists_native(const void *a,const void *b,const int *vars,size_t n) {
  return backend_68mt_bounded_exists(a,b,vars,n,0);
}
static void *mt_multi_native(const void *const *values,size_t n) {
  /* C68's reducer takes an int and materializes compact robdd values. */
  if(!n || n>(size_t)INT_MAX || n>SIZE_MAX/sizeof(robdd)) return NULL;
  mt_enter();
  /* A single operand needs neither reduction nor pool work. */
  if(n==1) {
    void *boxed=mt_box(mt_copy(*(const mt_bdd *)values[0]));
    atomic_fetch_add(&mt.operations,1); mt_leave(); return boxed;
  }
  /* One useful partition needs no heap job, pointer copy or partial arrays.
     The synchronous join keeps these descriptors and borrowed inputs alive. */
  if(n<4 || mt.workers==1) {
    struct mt_context ctx; mt_context_init(&ctx,NULL,0);
    struct mt_task task={.multi=1,.target=1,
                         .values=values,.length=n,.ctx=&ctx};
    mt_run_tasks(&task,1);
    void *boxed=NULL;
    if(!atomic_load(&ctx.failed)) boxed=mt_box(task.result); else mt_unpin(task.result);
    atomic_fetch_add(&mt.operations,1); mt_leave(); return boxed;
  }
  struct mt_job *job=mt_alloc(sizeof(*job));
  struct mt_task *tasks=NULL;
  const void **copy=NULL, **pointers=NULL;
  mt_bdd *partials=NULL;
  void *boxed=NULL;
  if(!job) goto cleanup;
  mt_context_init(&job->ctx,NULL,0);
  unsigned capacity=(unsigned)(n/2<mt.workers ? n/2 : mt.workers);
  tasks=mt_alloc(capacity*sizeof(*tasks));
  copy=mt_alloc(n*sizeof(*copy));
  pointers=mt_alloc(capacity*sizeof(*pointers));
  partials=mt_alloc(2*capacity*sizeof(*partials));
  if(!tasks || !copy || !pointers || !partials) goto cleanup;
  memcpy(copy,values,n*sizeof(*copy));
  const void *const *input=copy;
  size_t count=n;
  unsigned source=0, owned=0;
  for(;;) {
    /* Every published partition has at least two operands. Keep the final
       reduction on a worker too: its allocator has local slots and UIDs. */
    unsigned groups=(unsigned)(count/2<capacity ? count/2 : capacity);
    if(!groups) groups=1;
    size_t offset=0;
    for(unsigned i=0;i<groups;i++) {
      size_t length=count/groups+(i<count%groups);
      tasks[i]=(struct mt_task){.multi=1,.target=i+1,.values=input+offset,
                               .length=length,.ctx=&job->ctx};
      offset+=length;
    }
    mt_run_tasks(tasks,groups);
    if(owned) for(size_t i=0;i<count;i++) mt_unpin(partials[source*capacity+i]);
    if(atomic_load(&job->ctx.failed)) {
      for(unsigned i=0;i<groups;i++) mt_unpin(tasks[i].result);
      break;
    }
    unsigned destination=1-source;
    for(unsigned i=0;i<groups;i++) {
      partials[destination*capacity+i]=tasks[i].result;
      pointers[i]=&partials[destination*capacity+i];
    }
    if(groups==1) { boxed=mt_box(partials[destination*capacity]); break; }
    input=pointers; count=groups; source=destination; owned=1;
  }
  atomic_fetch_add(&mt.operations,1);
cleanup:
  mt_free(partials); mt_free(pointers); mt_free(copy); mt_free(tasks); mt_free(job);
  mt_leave(); return boxed;
}
static mt_bdd mt_flip_rec(mt_bdd a,struct mt_context *ctx) {
  struct mt_context *saved=mt_current_context; mt_current_context=ctx;
  mt_bdd out=polarity_flip_rec68(a); mt_current_context=saved; return out;
}
static void *mt_flip_native(const void *a,const int *vars,size_t n) {
  pthread_mutex_lock(&mt.cache_context[1].entry_lock);
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,vars,n);
  mt_cache_context_prepare(2,&ctx);
  mt_bdd out=mt_flip_rec(*(const mt_bdd *)a,&ctx); void *boxed=NULL;
  if(!atomic_load(&ctx.failed)) boxed=mt_box(out); else mt_unpin(out);
  mt_leave(); pthread_mutex_unlock(&mt.cache_context[1].entry_lock); return boxed;
}
/* The transformations below are copied from backend_68.c. Only context,
   safepoints and allocation wrappers differ for the shared manager. */
static _Thread_local int and_cache_context_remove68;
static void *mt_local_calloc(size_t n,size_t size) {
  if(size && n>SIZE_MAX/size) return NULL;
  return mt_alloc(n*size);
}
static void *mt_local_realloc(void *p,size_t bytes) {
  void *out=mt_alloc_uninitialized(bytes);
  if(!out) return NULL;
  if(p) {
    size_t old=((union mt_header *)p-1)->bytes-sizeof(union mt_header);
    memcpy(out,p,old<bytes?old:bytes); mt_free(p);
  }
  return out;
}
struct transform_key {
  uint64_t identity;
  int kind, negated;
};

static uint64_t transform_hash(struct transform_key key) {
  uint64_t x = key.identity ^ ((uint64_t)(unsigned)key.kind << 61) ^
               ((uint64_t)(unsigned)key.negated << 60);
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static int transform_key_equal(struct transform_key a, struct transform_key b) {
  return a.kind == b.kind && a.negated == b.negated && a.identity == b.identity;
}

#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) mt_alloc_uninitialized(n)
#define kcalloc(n,s) mt_local_calloc((n),(s))
#define krealloc(p,n) mt_local_realloc((p),(n))
#define kfree(p) mt_free(p)
KHASH_INIT(seen68, struct transform_key, char, 0, transform_hash, transform_key_equal)
KHASH_INIT(memo68, struct transform_key, robdd, 1, transform_hash, transform_key_equal)
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(n) malloc(n)
#define kcalloc(n,s) calloc((n),(s))
#define krealloc(p,n) realloc((p),(n))
#define kfree(p) free(p)
struct key_set { khash_t(seen68) *h; int failed; };
struct transform_memo { khash_t(memo68) *h; int failed; };

struct transform_context {
  int remove_mode;
  const int *remove_indices;
  size_t remove_count;
  const int *from_indices;
  const int *to_indices;
  size_t rename_count;
  struct key_set seen;
  struct transform_memo memo;
  int *support;
  size_t support_count, support_capacity;
  int failed;
};

static struct transform_key transform_key_of(robdd value) {
  struct transform_key key;
  key.kind = value.i == table ? 0 : 1;
  key.negated = value.i == table ? 0 : !!value.not;
  key.identity = value.i == table ? value.r.table : (uint64_t)value.r.binary->uid;
  return key;
}

/* -1 allocation failure, 0 already present, 1 inserted. */
static int key_set_insert(struct key_set *set, struct transform_key key) {
  if(set->failed) return -1;
  if (!set->h) set->h = kh_init(seen68);
  if (!set->h) { set->failed=1; return -1; }
  int added;
  kh_put(seen68, set->h, key, &added);
  if(added<0) { set->failed=1; return -1; }
  return added != 0;
}
static int memo_find(struct transform_memo *memo, struct transform_key key, robdd *out) {
  if (!memo->h) return 0;
  khiter_t k = kh_get(memo68, memo->h, key);
  if (k == kh_end(memo->h)) return 0;
  *out = kh_value(memo->h, k);
  return 1;
}
static int memo_insert(struct transform_memo *memo, struct transform_key key, robdd value) {
  if(memo->failed) return 0;
  if (!memo->h) memo->h = kh_init(memo68);
  if (!memo->h) { memo->failed=1; return 0; }
  int added;
  khiter_t k = kh_put(memo68, memo->h, key, &added);
  if(added<0) { memo->failed=1; return 0; }
  if (added > 0) { kh_value(memo->h, k) = value; retain(value); }
  return 1;
}

static int contains_index(const int *indices, size_t count, int value) {
  size_t lo = 0, hi = count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (indices[mid] < value) lo = mid + 1;
    else hi = mid;
  }
  return lo < count && indices[lo] == value;
}

static int mapped_index(const struct transform_context *ctx, int value) {
  size_t lo = 0, hi = ctx->rename_count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (ctx->from_indices[mid] < value) lo = mid + 1;
    else hi = mid;
  }
  return lo < ctx->rename_count && ctx->from_indices[lo] == value
      ? ctx->to_indices[lo] : value;
}

static int support_add(struct transform_context *ctx, int var) {
  size_t i;
  int *support;
  for (i = 0; i < ctx->support_count; ++i)
    if (ctx->support[i] == var) return 1;
  if (ctx->support_count == ctx->support_capacity) {
    size_t capacity = ctx->support_capacity ? ctx->support_capacity * 2 : 32;
    if (capacity < ctx->support_capacity || capacity > SIZE_MAX / sizeof(*support)) return 0;
    support = mt_local_realloc(ctx->support, capacity * sizeof(*support));
    if (!support) return 0;
    ctx->support = support;
    ctx->support_capacity = capacity;
  }
  ctx->support[ctx->support_count++] = var;
  return 1;
}

static void logical_children(robdd value, robdd *yes, robdd *no) {
  if (value.i == table) {
    int var = table_top(value.r.table);
    *yes = robdd_of_table(table_branch(value.r.table, var, 1));
    *no = robdd_of_table(table_branch(value.r.table, var, 0));
  } else {
    *yes = robdd_high(value.r.binary);
    *no = robdd_low(value.r.binary);
    if (value.not) {
      *yes = not(*yes);
      *no = not(*no);
    }
  }
}

static int collect_support(struct transform_context *ctx, robdd value) {
  mt_safe();
  int var, inserted;
  robdd yes, no;
  struct transform_key key;
  if (value.i == table) var = table_top(value.r.table);
  else var = robdd_var(value.r.binary);
  if (var < 0) return 1;
  key = transform_key_of(value);
  inserted = key_set_insert(&ctx->seen, key);
  /* A failed resize already tried cache recovery. Stop instead of retrying
     the same allocation at every node or revisiting a shared DAG uncached. */
  if(inserted<0) { ctx->failed=1; return 0; }
  if (!support_add(ctx, var)) return 0;
  if (!inserted) return 1;
  logical_children(value, &yes, &no);
  return collect_support(ctx, yes) && collect_support(ctx, no);
}

static int compare_ints(const void *a, const void *b) {
  int x = *(const int *)a, y = *(const int *)b;
  return (x > y) - (x < y);
}

static int rename_order_valid(const struct transform_context *ctx) {
  size_t i;
  int previous = -1;
  if (ctx->support_count > 1)
    qsort(ctx->support, ctx->support_count, sizeof(*ctx->support), compare_ints);
  for (i = 0; i < ctx->support_count; ++i) {
    int renamed = mapped_index(ctx, ctx->support[i]);
    if (renamed < 0 || (i && renamed <= previous)) return 0;
    previous = renamed;
  }
  return 1;
}

static robdd transform_node(struct transform_context *ctx, robdd value) {
  struct transform_key key;
  robdd cached;
  int var;
  robdd yes, no, out;
  mt_safe();
  if (ctx->failed) return robdd_of_table(0);
  if (value.i == table) var = table_top(value.r.table);
  else var = robdd_var(value.r.binary);
  if (var < 0) {
    retain(value);
    return value;
  }
  key = transform_key_of(value);
  if (memo_find(&ctx->memo, key, &cached)) {
    retain(cached);
    return cached;
  }
  logical_children(value, &yes, &no);
  yes = transform_node(ctx, yes);
  mt_safe();
  if (ctx->failed) return robdd_of_table(0);
  no = transform_node(ctx, no);
  if (ctx->failed) { release(yes); return robdd_of_table(0); }
  if (ctx->remove_mode && contains_index(ctx->remove_indices, ctx->remove_count, var)) {
    int previous_context = and_cache_context_remove68;
    and_cache_context_remove68 = 1;
    out = or(yes, no);
    and_cache_context_remove68 = previous_context;
  } else
    out = make(ctx->remove_mode ? var : mapped_index(ctx, var), yes, no);
  release(yes);
  release(no);
  if (allocation_failed68) {
    release(out);
    ctx->failed = 1;
    return robdd_of_table(0);
  }
  if(!memo_insert(&ctx->memo,key,out)) {
    release(out); ctx->failed=1; return robdd_of_table(0);
  }
  return out;
}

static void transform_context_clear(struct transform_context *ctx) {
  kh_destroy(seen68, ctx->seen.h);
  if (ctx->memo.h) {
    for (khiter_t k = kh_begin(ctx->memo.h); k != kh_end(ctx->memo.h); ++k)
      if (kh_exist(ctx->memo.h, k)) release(kh_value(ctx->memo.h, k));
    kh_destroy(memo68, ctx->memo.h);
  }
}

static void *mt_remove_impl(const void *root, const int *indices, size_t count) {
  atomic_store(&mt_current_context->failed,0);
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  int previous_context = and_cache_context_remove68;
  and_cache_context_remove68 = 1;
  and_create_caches();
  ctx.remove_mode = 1;
  ctx.remove_indices = indices;
  ctx.remove_count = count;
  /* C68 terminals are immutable after initialization. */
  result = transform_node(&ctx, *(const robdd *)root);
  transform_context_clear(&ctx);
  if (ctx.failed || allocation_failed68) {
    and_remove_caches();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  boxed = mt_alloc(sizeof(*boxed));
  if (!boxed) {
    release(result);
    and_remove_caches();
    and_cache_context_remove68 = previous_context;
    return NULL;
  }
  *boxed = result;
  and_remove_caches();
  and_cache_context_remove68 = previous_context;
  return boxed;
}

/* Sequential reference for the native regression probe. The public backend
   dispatches to the shared-memo parallel implementation below. */
static int mt_rename_sequential_impl(const void *root, const int *from, const int *to,
                                   size_t count, void **out, int **support,
                                   size_t *support_count) {
  atomic_store(&mt_current_context->failed,0);
  struct transform_context ctx = {0};
  robdd result;
  robdd *boxed;
  size_t i;
  ctx.from_indices = from;
  ctx.to_indices = to;
  ctx.rename_count = count;
  for (i = 0; i < count; ++i)
    if (to[i] < 0 || to[i] > UINT8_MAX) return 2;
  for (i = 1; i < count; ++i)
    if (from[i - 1] >= from[i]) return 2;
  /* C68 terminals are immutable after initialization. */
  if (!collect_support(&ctx, *(const robdd *)root)) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 1;
  }
  /* The support is complete. Its visited set is not needed by the transform
     memo, and keeping both tables alive needlessly increases the peak. */
  kh_destroy(seen68,ctx.seen.h); ctx.seen.h=NULL;
  if (!rename_order_valid(&ctx)) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 2;
  }
  result = transform_node(&ctx, *(const robdd *)root);
  if (ctx.failed || allocation_failed68) {
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 1;
  }
  boxed = mt_alloc(sizeof(*boxed));
  if (!boxed) {
    release(result);
    transform_context_clear(&ctx);
    mt_free(ctx.support);
    return 1;
  }
  *boxed = result;
  *out = boxed;
  *support = ctx.support;
  *support_count = ctx.support_count;
  ctx.support = NULL;
  transform_context_clear(&ctx);
  return 0;
}

#include "c68mt_walk.h"
#include "c68mt_exact.h"

static int mt_rename_impl(const void *root,const int *from,const int *to,size_t n,
                          void **out,int **support,size_t *support_count) {
  struct mt_walk_job job={.ctx=mt_current_context,.mode=MT_WALK_SUPPORT};
  atomic_init(&job.error,0);
  for(unsigned i=0;i<256;i++) job.map[i]=(int)i;
  for(size_t i=0;i<n;i++) {
    if(to[i]<0 || to[i]>255 || (i && from[i-1]>=from[i])) return 2;
    if(from[i]>=0 && from[i]<256) job.map[from[i]]=to[i];
  }
  mt_bdd value=*(const mt_bdd *)root,result;
  uint64_t bits[4]={0};
  if(value.i==table) bits[0]=mt_walk_leaf_support(value.r.table);
  else {
    if(mt_walk_cache_init(&job,MT_WALK_SUPPORT)) {
      (void)mt_walk_run(&job,value);
      for(unsigned lane=0;lane<=mt.workers;lane++)
        for(unsigned k=0;k<4;k++) bits[k]|=job.cache.lanes[lane].support[k];
    }
    mt_walk_cache_clear(&job.cache);
    if(atomic_load(&job.ctx->failed)) return 1;
  }
  int indices[256],previous=-1,changed=0; size_t count=0;
  for(unsigned i=0;i<256;i++) if(bits[i/64]&(UINT64_C(1)<<(i%64))) {
    if(job.map[i]<=previous) return 2;
    previous=job.map[i]; indices[count++]=(int)i; changed|=job.map[i]!=(int)i;
  }
  if(!changed) result=mt_copy(value);
  else {
    job.mode=MT_WALK_RENAME;
    result=mt_table(0);
    if(mt_walk_cache_init(&job,MT_WALK_RENAME)) result=mt_walk_run(&job,value);
    mt_walk_cache_clear(&job.cache);
    if(atomic_load(&job.ctx->failed)) { mt_unpin(result); return 1; }
  }
  int *original=count ? mt_alloc_uninitialized(count*sizeof(*original)) : NULL;
  if(count && !original) { mt_unpin(result); return 1; }
  if(count) memcpy(original,indices,count*sizeof(*original));
  void *boxed=mt_box(result);
  if(!boxed) { mt_free(original); return 1; }
  *out=boxed; *support=original; *support_count=count; return 0;
}

void *backend_68mt_swap_adjacent(const void *root) {
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_context *saved=mt_current_context; mt_current_context=&ctx;
  struct mt_walk_job job={.ctx=&ctx,.mode=MT_WALK_SWAP}; atomic_init(&job.error,0);
  mt_bdd result=mt_table(0);
  if(mt_walk_cache_init(&job,MT_WALK_SWAP)) result=mt_walk_run(&job,*(const mt_bdd *)root);
  mt_walk_cache_clear(&job.cache);
  void *out=NULL;
  if(!atomic_load(&ctx.failed)) out=mt_box(result); else mt_unpin(result);
  mt_current_context=saved; mt_leave(); return out;
}

static void *mt_remove_native(const void *root,const int *vars,size_t n) {
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_context *saved=mt_current_context; mt_current_context=&ctx;
  void *out=mt_remove_impl(root,vars,n);
  mt_current_context=saved; mt_leave(); return out;
}
static int mt_rename_native(const void *root,const int *from,const int *to,size_t n,
                            void **out,int **support,size_t *count) {
  *out=NULL; *support=NULL; *count=0;
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_context *saved=mt_current_context; mt_current_context=&ctx;
  int result=mt_rename_impl(root,from,to,n,out,support,count);
  mt_current_context=saved; mt_leave(); return result;
}
static void mt_free_support(int *p) { mt_enter(); mt_free(p); mt_leave(); }
/* Same domain and modulo-64 arithmetic as C68, with a per-call shared memo. */
static enum robdd_count_status mt_count_native(const void *root,const int *vars,size_t nvars,uintptr_t *out) {
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_context *saved=mt_current_context; mt_current_context=&ctx;
  struct mt_walk_job job={.ctx=&ctx,.mode=MT_WALK_COUNT}; atomic_init(&job.error,0);
  size_t remaining=nvars;
  for(unsigned v=0;v<256;v++) {
    if(remaining && vars[remaining-1]==(int)v) { job.domain.present[v]=1; --remaining; }
    job.domain.levels[v]=nvars-remaining;
  }
  mt_bdd value=*(const mt_bdd *)root,result=mt_table(0);
  if(value.i==table) (void)mt_walk_ready(&job,value,&result);
  else if(!job.domain.present[robdd_var(value.r.binary)]) mt_walk_fail(&job,COUNT_MISSING_VARIABLE);
  else {
    if(mt_walk_cache_init(&job,MT_WALK_COUNT)) result=mt_walk_run(&job,value);
    mt_walk_cache_clear(&job.cache);
  }
  enum robdd_count_status status=COUNT_OK;
  if(atomic_load(&ctx.failed)) {
    int error=atomic_load(&job.error); status=error ? error : COUNT_OUT_OF_MEMORY;
  } else {
    unsigned top=value.i==table ? 5 : robdd_var(value.r.binary);
    *out=(uintptr_t)count_shift68(result.r.table,nvars-job.domain.levels[top]);
  }
  mt_current_context=saved; mt_leave(); return status;
}

enum robdd_count_status backend_68mt_count_nodes(const void *root,uintptr_t *out) {
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_context *saved=mt_current_context; mt_current_context=&ctx;
  struct mt_walk_job job={.ctx=&ctx,.mode=MT_WALK_NODES}; atomic_init(&job.error,0);
  mt_bdd value=*(const mt_bdd *)root;
  uintptr_t total=0;
  if(value.i==binary) {
    if(mt_walk_cache_init(&job,MT_WALK_NODES)) {
      (void)mt_walk_run(&job,value);
      for(unsigned i=0;i<=mt.workers;i++) total+=job.cache.lanes[i].node_count;
    }
    mt_walk_cache_clear(&job.cache);
  }
  enum robdd_count_status status=atomic_load(&ctx.failed) ? COUNT_OUT_OF_MEMORY : COUNT_OK;
  if(status==COUNT_OK) *out=total;
  mt_current_context=saved; mt_leave(); return status;
}

void backend_68mt_collect(void) {
  pthread_mutex_lock(&mt.init_lock);
  if(mt.initialized) { mt_enter(); mt_recover(1); mt_leave(); }
  pthread_mutex_unlock(&mt.init_lock);
}
/* Stable snapshot layout: header followed by 16 counters per segment. */
size_t backend_68mt_stats(uint64_t *out,size_t capacity) {
  pthread_mutex_lock(&mt.init_lock);
  size_t n=16+(size_t)mt.segments*16+(size_t)mt.workers*2+(size_t)mt.segments*MT_CACHE_COUNT*9+6
    +2+(size_t)mt.segments*(1+MT_CACHE_COUNT)*3+((size_t)mt.workers+1)*(MT_METRIC_COUNT+2)
    +4*(MT_CACHE_COUNT-1)+3+2*mt.workers;
  if(!out || capacity<n) { pthread_mutex_unlock(&mt.init_lock); return n; }
  mt_enter(); pthread_mutex_lock(&mt.world_lock);
  /* Snapshot is a short stop-the-world pause, without purging caches. */
  while(mt.collecting) { pthread_mutex_unlock(&mt.world_lock); mt_safe(); pthread_mutex_lock(&mt.world_lock); }
  mt.collecting=1; mt.recovery_full=0; --mt.active;
  while(mt.active) pthread_cond_wait(&mt.world_cond,&mt.world_lock);
  pthread_mutex_lock(&mt.memory_lock);
  out[0]=mt.used; out[1]=mt.peak; out[2]=mt.limit; out[3]=mt.refused;
  pthread_mutex_unlock(&mt.memory_lock);
  out[4]=mt.collections; out[5]=mt.purges_old; out[6]=mt.purges_new; out[7]=mt.gc_ns; out[8]=mt.reclaimed;
  out[9]=atomic_load(&mt.tasks); out[10]=atomic_load(&mt.helped); out[11]=atomic_load(&mt.duplicate);
  out[12]=atomic_load(&mt.operations); out[13]=mt.workers; out[14]=mt.segments; out[15]=0;
  for(unsigned i=0;i<mt.segments;i++) {
    struct mt_shard *s=&mt.shards[i]; uint64_t *p=out+16+i*16;
    p[0]=s->make_calls; p[1]=s->unique_hits; p[2]=s->inserts; p[3]=s->unique.count;
    p[4]=s->probes; p[5]=s->max_probe; p[6]=s->wait_ns;
    for(unsigned k=7;k<16;k++) p[k]=0;
    for(unsigned c=0;c<MT_CACHE_COUNT;c++) {
      struct mt_cache *cache=&s->cache[c];
      p[6]+=cache->wait_ns; p[7]+=cache->hits_new; p[8]+=cache->hits_old;
      p[9]+=cache->misses; p[10]+=cache->promotions; p[11]+=cache->rotations; p[12]+=cache->evictions;
      p[13]+=cache->recent.count; p[14]+=cache->old.count;
      p[15]+=(cache->recent.cap+cache->old.cap)*sizeof(struct mt_entry);
    }
    out[15]+=s->unique.count;
  }
  for(unsigned i=0;i<mt.workers;i++) {
    out[16+mt.segments*16+i*2]=mt.worker_stats[i].tasks;
    out[16+mt.segments*16+i*2+1]=mt.worker_stats[i].cpu_ns;
  }
  size_t base=16+(size_t)mt.segments*16+(size_t)mt.workers*2;
  for(unsigned i=0;i<mt.segments;i++) for(unsigned c=0;c<MT_CACHE_COUNT;c++) {
    struct mt_cache *cache=&mt.shards[i].cache[c]; uint64_t *p=out+base+(i*MT_CACHE_COUNT+c)*9;
    p[0]=cache->hits_new; p[1]=cache->hits_old; p[2]=cache->misses;
    p[3]=cache->promotions; p[4]=cache->rotations; p[5]=cache->evictions;
    p[6]=cache->recent.count; p[7]=cache->old.count;
    p[8]=(cache->recent.cap+cache->old.cap)*sizeof(struct mt_entry);
  }
  base+=(size_t)mt.segments*MT_CACHE_COUNT*9;
  out[base]=out[base+1]=0;
  for(struct mt_slab *slab=mt.slabs;slab;slab=slab->next) {
    ++out[base];
    for(unsigned i=0;i<MT_SLAB_N;i++) if(!mt_used(&slab->nodes[i])) ++out[base+1];
  }
  out[base+2]=out[base+1]*sizeof(struct robdd_s); out[base+3]=sizeof(struct robdd_s);
  out[base+4]=mt.recovery_pause_ns; out[base+5]=mt.recovery_wait_ns;
  base+=6; out[base++]=4; out[base++]=mt.metrics_enabled;
  for(unsigned i=0;i<mt.segments;i++) {
    struct mt_shard *shard=&mt.shards[i];
    out[base++]=shard->wait_ns; out[base++]=shard->lock_contentions; out[base++]=shard->max_wait_ns;
    for(unsigned op=0;op<MT_CACHE_COUNT;op++) {
      struct mt_cache *cache=&shard->cache[op];
      out[base++]=cache->wait_ns; out[base++]=cache->lock_contentions; out[base++]=cache->max_wait_ns;
    }
  }
  /* Idle pool workers are outside the GC world: pool_lock protects their
     wait counters and lets snapshots include the currently open wait. */
  pthread_mutex_lock(&mt.pool_lock); uint64_t snapshot_now=mt_now();
  for(unsigned lane=0;lane<=mt.workers;lane++) {
    struct mt_activity *activity=lane && mt.worker_metrics ? &mt.worker_metrics[lane-1] : NULL;
    for(unsigned k=0;k<MT_METRIC_COUNT;k++)
      out[base++]=lane ? (activity ? activity->counters[k] : 0) : atomic_load_explicit(&mt.caller_metrics[k],memory_order_relaxed);
    out[base++]=activity ? activity->pool_waits : 0;
    out[base++]=activity ? activity->pool_wait_ns+(activity->pool_wait_started ? snapshot_now-activity->pool_wait_started : 0) : 0;
  }
  pthread_mutex_unlock(&mt.pool_lock);
  for(unsigned op=0;op<MT_CACHE_COUNT-1;op++) {
    struct mt_cache_context *context=&mt.cache_context[op];
    out[base++]=context->comparisons; out[base++]=context->changes;
    out[base++]=context->cleared_entries; out[base++]=context->clear_ns;
  }
  out[base++]=(uint64_t)mt.socket_id; out[base++]=mt.socket_cores; out[base++]=mt.socket_cpus;
  for(unsigned w=0;w<mt.workers;w++) out[base++]=(uint64_t)mt.worker_cpus[w];
  for(unsigned w=0;w<mt.workers;w++) out[base++]=mt.worker_metrics ? mt.worker_metrics[w].local_interned : 0;
  assert(base==n);
  ++mt.active; mt.collecting=0; pthread_cond_broadcast(&mt.world_cond);
  pthread_mutex_unlock(&mt.world_lock); mt_leave(); pthread_mutex_unlock(&mt.init_lock); return n;
}
const struct robdd_backend backend_68mt = {
  mt_constant,mt_node_native,mt_top,mt_children,mt_destroy,mt_key_native,mt_equal_native,
  mt_negate_native,mt_and_native,mt_or_native,mt_multi_native,mt_remove_native,mt_rename_native,mt_count_native,mt_exists_native,mt_flip_native,mt_free_support
};
