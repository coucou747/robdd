/* Also executable without OCaml: cc -pthread -std=gnu11 -O1 -g
   -DC68MT_STANDALONE -Ilib/robdd/c test/c68mt_probe.c -o /tmp/c68mt */
#include <stdlib.h>
#include <pthread.h>
#include <errno.h>
static int mt_fail_thread_after=-1;
static long mt_fail_alloc_after=-1;
static void *mt_probe_calloc(size_t n,size_t size) {
  if(mt_fail_alloc_after==-2) return NULL;
  if(mt_fail_alloc_after>=0 && mt_fail_alloc_after--==0) return NULL;
  return calloc(n,size);
}
static int mt_probe_thread(pthread_t *t,const pthread_attr_t *a,void *(*fn)(void *),void *arg) {
  if(mt_fail_thread_after>=0 && mt_fail_thread_after--==0) return EAGAIN;
  return pthread_create(t,a,fn,arg);
}
#define calloc mt_probe_calloc
#define pthread_create mt_probe_thread
#include "backend_68mt.c"
#undef calloc
#undef pthread_create

_Static_assert(MT_PARALLEL_THRESHOLD>=7 && MT_PARALLEL_THRESHOLD<61,"64-bit test assignment domain");
static int evaluate_mt_body(mt_bdd a,uint64_t bits) {
  if(a.i==table) return (a.r.table>>(bits&63))&1;
  mt_bdd child=(bits&(UINT64_C(1)<<robdd_var(a.r.binary))) ? a.r.binary->true : a.r.binary->false;
  return evaluate_mt_body(child,bits)^a.not;
}
static int evaluate_mt(mt_bdd a,uint64_t bits) {
  /* Raw traversals participate in stop-the-world, like the native backend
     callbacks; root retention alone does not park a reader during marking. */
  mt_enter(); int out=evaluate_mt_body(a,bits); mt_leave(); return out;
}
static mt_bdd build_mt(unsigned depth,unsigned seed) {
  struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  mt_bdd layer[16],next[16];
  for(unsigned i=0;i<16;i++) layer[i]=mt_table(mt_mix(seed+i));
  for(unsigned v=6;v<depth;v++) {
    for(unsigned i=0;i<16;i++) next[i]=mt_make(v,layer[(i*5+v)%16],mt_not(layer[(i*3+1)%16]),&ctx);
    for(unsigned i=0;i<16;i++) { mt_unpin(layer[i]); layer[i]=next[i]; }
  }
  mt_bdd out=layer[0]; for(unsigned i=1;i<16;i++) mt_unpin(layer[i]);
  assert(!atomic_load(&ctx.failed)); return out;
}
static void test_transforms_mt(void) {
  assert(backend_68mt.rename_variables && backend_68mt.remove_variables && backend_68mt.free_support);
  mt_bdd constant=mt_table(UINT64_MAX);
  int constant_from[]={6},constant_to[]={7};
  void *constant_out=NULL; int *constant_support=NULL; size_t constant_count=1;
  assert(!mt_rename_native(&constant,constant_from,constant_to,1,
                           &constant_out,&constant_support,&constant_count));
  assert(constant_out && mt_eq(*(mt_bdd *)constant_out,constant) && !constant_count);
  mt_destroy(constant_out); mt_free_support(constant_support);
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  mt_bdd x=mt_make(6,mt_table(UINT64_C(0x53a58b792a13eac0)),mt_table(UINT64_C(0x8ee177a5532c901b)),&ctx);
  mt_bdd a=mt_make(7,mt_not(x),mt_table(UINT64_C(0x123456789abcdef0)),&ctx);
  assert(!atomic_load(&ctx.failed)); mt_leave();
  int vars[]={0,6},from[]={6,7},to[]={7,8};
  unsigned char expected[256];
  for(unsigned bits=0;bits<256;bits++) {
    expected[bits]=0;
    for(unsigned choice=0;choice<4;choice++) {
      unsigned assignment=(bits&~65u)|(choice&1)|((choice>>1)<<6);
      expected[bits]|=evaluate_mt(a,assignment);
    }
  }
  for(int fault=0;fault<30;fault++) {
    mt_fail_alloc_after=fault;
    void *removed=mt_remove_native(&a,vars,2);
    mt_fail_alloc_after=-1;
    if(removed) {
      for(unsigned bits=0;bits<256;bits++) assert(evaluate_mt(*(mt_bdd *)removed,bits)==expected[bits]);
      mt_destroy(removed);
    }
    void *renamed=NULL; int *support=NULL; size_t count=0;
    mt_fail_alloc_after=fault;
    int status=mt_rename_native(&a,from,to,2,&renamed,&support,&count);
    mt_fail_alloc_after=-1;
    assert(status==0 || status==1);
    if(!status) {
      assert(count==8);
      for(unsigned i=0;i<8;i++) assert(support[i]==(int)i);
      for(unsigned bits=0;bits<256;bits++) {
        unsigned assignment=(bits&63)|((bits&64)<<1)|((bits&128)<<1);
        assert(evaluate_mt(*(mt_bdd *)renamed,assignment)==evaluate_mt(a,bits));
      }
      backend_68mt.free_support(support); mt_destroy(renamed);
    } else assert(!renamed && !support && !count);
  }
  mt_bdd negated=mt_not(a);
  void *removed=mt_remove_native(&negated,vars,2); assert(removed);
  for(unsigned bits=0;bits<256;bits++) {
    int expected_negated=0;
    for(unsigned choice=0;choice<4;choice++)
      expected_negated|=evaluate_mt(negated,(bits&~65u)|(choice&1)|((choice>>1)<<6));
    assert(evaluate_mt(*(mt_bdd *)removed,bits)==expected_negated);
  }
  mt_destroy(removed);
  void *renamed=NULL; int *support=NULL; size_t count=0;
  int invalid_to[]={5,8},reverse[]={8,7},out_of_range[]={7,256};
  assert(mt_rename_native(&a,from,invalid_to,2,&renamed,&support,&count)==2);
  assert(mt_rename_native(&a,from,reverse,2,&renamed,&support,&count)==2);
  assert(mt_rename_native(&a,from,out_of_range,2,&renamed,&support,&count)==2);
  int absent_from[]={200},absent_to[]={0};
  assert(!mt_rename_native(&a,absent_from,absent_to,1,&renamed,&support,&count));
  assert(mt_eq(a,*(mt_bdd *)renamed)); mt_destroy(renamed); mt_free_support(support);
  /* Both directions across the truth-table / binary-node boundary. */
  mt_enter(); mt_bdd literal=mt_make(6,mt_table(UINT64_MAX),mt_table(0),&ctx); mt_leave();
  int six[]={6},five[]={5};
  assert(!mt_rename_native(&literal,six,five,1,&renamed,&support,&count));
  assert(((mt_bdd *)renamed)->i==table && count==1 && support[0]==6);
  mt_destroy(renamed); mt_free_support(support);
  mt_bdd table_literal=mt_table(UINT64_C(0xffffffff00000000));
  assert(!mt_rename_native(&table_literal,five,six,1,&renamed,&support,&count));
  assert(((mt_bdd *)renamed)->i==binary && count==1 && support[0]==5);
  assert(mt_eq(*(mt_bdd *)renamed,literal)); mt_destroy(renamed); mt_free_support(support);
  mt_fail_alloc_after=-2;
  assert(!mt_remove_native(&a,vars,2));
  assert(mt_rename_native(&a,from,to,2,&renamed,&support,&count)==1);
  assert(!renamed && !support && !count);
  mt_fail_alloc_after=-1;
  backend_68mt_collect();
  for(unsigned bits=0;bits<256;bits++) (void)evaluate_mt(a,bits);
  mt_enter(); mt_unpin(literal); mt_unpin(a); mt_unpin(x); mt_leave();
  backend_68mt_collect();
}

struct concurrent_mt { mt_bdd a,b,expected; int flip; };
static void *concurrent_mt(void *arg) {
  struct concurrent_mt *data=arg;
  for(int i=0;i<30;i++) {
    uint64_t high_assignment=(uint64_t)(i&3)<<(MT_PARALLEL_THRESHOLD+1);
    int vars[]={data->flip?7:6,13};
    void *out=mt_exists_native(&data->a,&data->b,vars,2); assert(out);
    for(uint64_t bits=0;bits<128;bits++) {
      int expected=0;
      for(unsigned j=0;j<4;j++) {
        uint64_t val=(bits&~((UINT64_C(1)<<vars[0])|(UINT64_C(1)<<13)))|
          ((uint64_t)(j&1)<<vars[0])|((uint64_t)(j>>1)<<13)|high_assignment;
        expected|=evaluate_mt(data->a,val)&evaluate_mt(data->b,val);
      }
      assert(evaluate_mt(*(mt_bdd *)out,bits|high_assignment)==expected);
    }
    mt_destroy(out);
    out=mt_and_native(&data->a,&data->b); assert(out);
    assert(mt_eq(*(mt_bdd *)out,data->expected)); mt_destroy(out);
    if(i%5==0) {
      int from[]={18},to[]={19}; void *renamed=NULL; int *support=NULL; size_t count=0;
      assert(!mt_rename_native(&data->a,from,to,1,&renamed,&support,&count));
      for(unsigned bits=0;bits<128;bits++) {
        uint64_t original=bits|((uint64_t)(i&1)<<18)|high_assignment;
        uint64_t mapped=(original&~(UINT64_C(1)<<18))|((original&(UINT64_C(1)<<18))<<1);
        assert(evaluate_mt(*(mt_bdd *)renamed,mapped)==evaluate_mt(data->a,original));
      }
      mt_free_support(support); mt_destroy(renamed);
      void *removed=mt_remove_native(&data->a,vars,2); assert(removed);
      mt_bdd truth=mt_table(UINT64_MAX);
      void *expected=mt_exists_native(&data->a,&truth,vars,2); assert(expected);
      assert(mt_eq(*(mt_bdd *)removed,*(mt_bdd *)expected)); mt_destroy(removed); mt_destroy(expected);
    }
    if(i%3==0) backend_68mt_collect();
    if(i%4==0) {
      size_t n=backend_68mt_stats(NULL,0); uint64_t *snapshot=calloc(n,sizeof(*snapshot)); assert(snapshot);
      backend_68mt_stats(snapshot,n); assert(snapshot[0]<=snapshot[2]); free(snapshot);
    }
  }
  return NULL;
}
struct same_triplet_mt { pthread_barrier_t *barrier; mt_bdd a,b; void *result; };
static void *same_triplet_mt(void *arg) {
  struct same_triplet_mt *data=arg;
  pthread_barrier_wait(data->barrier);
  data->result=mt_node_native(31,&data->a,&data->b);
  assert(data->result); return NULL;
}
static void test_join_selection_mt(void) {
#if MT_JOIN_POLICY
  struct mt_context ctx,foreign; mt_context_init(&ctx,NULL,0); mt_context_init(&foreign,NULL,0);
  struct mt_task wanted={.ctx=&ctx,.depth=3,.priority=20};
  struct mt_task deep={.ctx=&ctx,.depth=4,.priority=31,.next=&wanted};
  struct mt_task shallow={.ctx=&ctx,.depth=1,.priority=30,.next=&deep};
  struct mt_task other={.ctx=&foreign,.depth=5,.next=&shallow};
  struct mt_task root={.ctx=&ctx,.root=1,.target=mt.workers,.next=&other};
  pthread_mutex_lock(&mt.pool_lock); assert(!mt.queue && !mt.queued);
  mt.queue=&root;
#if MT_JOIN_POLICY==4
  wanted.priority=50; assert(*mt_find_waited_locked(&wanted)==&shallow);
  wanted.priority=20;
#endif
  /* Find the most urgent task despite its position behind other work. */
  assert(*mt_find_waited_locked(&wanted)==&wanted);
  deep.next=NULL; /* wanted has already been claimed by another worker */
  assert(*mt_find_waited_locked(&wanted)==&shallow);
#if MT_ADAPTIVE_SPLIT
  /* Logical depth and helper count no longer reject a runnable sibling. */
  mt_join_help_depth=100; assert(*mt_find_waited_locked(&wanted)==&shallow);
  uintptr_t saved_anchor=mt_stack_anchor;
  mt_stack_anchor=(uintptr_t)__builtin_frame_address(0)+MT_STACK;
  assert(!*mt_find_waited_locked(&wanted)); /* native stack margin is independent */
  mt_stack_anchor=saved_anchor;
#else
  mt_join_help_depth=2; assert(*mt_find_waited_locked(&wanted)==&deep);
  shallow.next=NULL; assert(!*mt_find_waited_locked(&wanted));
#endif
  /* Foreign operations and assigned roots are never borrowed, at any limit. */
  mt_join_help_depth=0; other.next=NULL; assert(!*mt_find_waited_locked(&wanted));
  mt.queue=NULL; pthread_mutex_unlock(&mt.pool_lock);
#endif
}
#if MT_JOIN_POLICY>=3
static void *test_parked_join_thread_mt(void *arg) {
  struct mt_task *task=arg; mt_enter(); mt_wait_progress(task);
  assert(atomic_load_explicit(&task->done,memory_order_acquire)); mt_leave(); return NULL;
}
static void test_parked_join_mt(void) {
  struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_task task={.ctx=&ctx,.depth=1}; atomic_init(&task.done,0);
  pthread_t thread; assert(!pthread_create(&thread,NULL,test_parked_join_thread_mt,&task));
  uint64_t deadline=mt_now()+UINT64_C(5000000000);
  for(;;) {
    pthread_mutex_lock(&mt.pool_lock); unsigned waiting=mt.join_waiters;
    pthread_mutex_unlock(&mt.pool_lock); if(waiting) break;
    assert(mt_now()<deadline); struct timespec delay={.tv_nsec=50000}; nanosleep(&delay,NULL);
  }
  /* The joiner is asleep, with a pending task. GC must complete before that
     task is allowed to finish: parked joiners are outside the active world. */
  uint64_t collections=mt.collections; backend_68mt_collect(); assert(mt.collections==collections+1);
  pthread_mutex_lock(&mt.pool_lock); assert(mt.join_waiters==1);
  atomic_store_explicit(&task.done,1,memory_order_release);
  pthread_cond_broadcast(&mt.join_cond); pthread_mutex_unlock(&mt.pool_lock);
  assert(!pthread_join(thread,NULL)); assert(!mt.join_waiters);
  /* Completion before parking must also return immediately, without a wake. */
  mt_enter(); mt_wait_progress(&task); mt_leave();
}
#endif
/* Exercise the full 8-bit variable range, including long native recursion
   beneath borrowed helper frames; retain and validate every result after GC. */
static int evaluate_wide_mt(mt_bdd a,const uint64_t bits[4]) {
  if(a.i==table) return (a.r.table>>(bits[0]&63))&1;
  unsigned var=robdd_var(a.r.binary);
  mt_bdd child=((bits[var/64]>>(var%64))&1) ? a.r.binary->true : a.r.binary->false;
  return evaluate_wide_mt(child,bits)^a.not;
}
static void test_deep_join_mt(void) {
  mt_enter(); mt_bdd a=build_mt(256,17),b=build_mt(256,947); mt_leave();
  void *both=mt_and_native(&a,&b); assert(both);
  int vars[]={254}; void *exists=mt_exists_native(&a,&b,vars,1); assert(exists);
  const void *values[]={&a,&b,&a,&b,&a,&b,&a,&b};
  void *multi=mt_multi_native(values,8); assert(multi && mt_eq(*(mt_bdd *)multi,*(mt_bdd *)both));
  backend_68mt_collect(); mt_enter();
  for(unsigned sample=0;sample<32;sample++) {
    uint64_t bits[4]; for(unsigned j=0;j<4;j++) bits[j]=mt_mix(4*sample+j);
    int expected=evaluate_wide_mt(a,bits)&evaluate_wide_mt(b,bits);
    assert(evaluate_wide_mt(*(mt_bdd *)both,bits)==expected);
    bits[3]^=UINT64_C(1)<<62;
    expected|=evaluate_wide_mt(a,bits)&evaluate_wide_mt(b,bits);
    assert(evaluate_wide_mt(*(mt_bdd *)exists,bits)==expected);
  }
  mt_unpin(a); mt_unpin(b); mt_leave();
  mt_destroy(both); mt_destroy(exists); mt_destroy(multi); backend_68mt_collect();
}
static void test_task_reservations_mt(void) {
#if MT_ADAPTIVE_SPLIT
  struct mt_context ctx; mt_context_init(&ctx,NULL,0); mt_enter();
  struct mt_task rejected={.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),.ctx=&ctx};
  if(mt.workers==1) assert(!mt_submit(&rejected));
  else {
    unsigned limit=4*mt.workers;
    struct mt_task *tasks=calloc(limit+1,sizeof(*tasks)); assert(tasks);
    pthread_mutex_lock(&mt.pool_lock);
    size_t saved_cap=mt.queue_cap; mt.queue_cap=0;
    assert(!mt_submit_locked(&rejected) && !atomic_load(&ctx.tasks));
    mt.queue_cap=saved_cap;
    unsigned saved_seeking=atomic_load(&mt.seeking); atomic_store(&mt.seeking,0);
    assert(!mt_need_work(&ctx)); atomic_store(&mt.seeking,saved_seeking);
    pthread_mutex_unlock(&mt.pool_lock);
    for(unsigned wave=0;wave<3;wave++) {
      atomic_store(&ctx.failed,wave==1);
      pthread_mutex_lock(&mt.pool_lock); assert(!mt.queue && !mt.queued);
      for(unsigned i=0;i<=limit;i++) {
        tasks[i]=(struct mt_task){.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),
          .ctx=&ctx,.depth=mt.split_depth+10+wave};
        atomic_init(&tasks[i].done,0);
        assert(mt_submit_locked(&tasks[i])==(i<limit));
        assert(atomic_load(&ctx.tasks)==(i<limit ? i+1 : limit));
      }
      mt.queue_cap=limit+1; /* independently exercise the per-context bound */
      assert(!mt_submit_locked(&tasks[limit])); mt.queue_cap=saved_cap;
      struct mt_task *help=mt.queue; mt.queue=help->next; --mt.queued; mt_unqueue_task(help);
      assert(atomic_load(&ctx.tasks)==limit-1);
      /* A claimed but unfinished task no longer blocks a deeper refill. */
      assert(mt_submit_locked(&tasks[limit])); assert(atomic_load(&ctx.tasks)==limit);
      pthread_mutex_unlock(&mt.pool_lock);
      atomic_fetch_add(&mt.helped,1); mt_execute(help);
      for(unsigned i=0;i<=limit;i++) {
        mt_join(&tasks[i]);
        assert(mt_eq(tasks[i].result,mt_table(wave==1 ? 0 : UINT64_MAX)));
      }
      assert(!atomic_load(&ctx.tasks));
    }
    free(tasks); atomic_store(&ctx.failed,0);
    struct mt_task deep={.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),.ctx=&ctx,
                         .depth=mt.split_depth+50}; atomic_init(&deep.done,0);
    atomic_fetch_add(&mt.seeking,1); /* keep one deterministic demand token */
    assert(mt_submit(&deep)); atomic_fetch_sub(&mt.seeking,1);
    mt_join(&deep); assert(mt_eq(deep.result,mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  }
  struct mt_task root={.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),.ctx=&ctx};
  mt_run_tasks(&root,1);
  assert(mt_eq(root.result,mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  root.target=mt.workers; mt_run_tasks(&root,1);
  assert(mt_eq(root.result,mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  mt_leave();
#else

  struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  struct mt_task rejected={.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),
                            .ctx=&ctx,.depth=mt.split_depth+1};
  mt_enter();
  assert(!mt_submit(&rejected) && !atomic_load(&ctx.tasks));
  if(mt.workers>1) {
    /* A full queue must return a reservation acquired before checking it. */
    pthread_mutex_lock(&mt.pool_lock); unsigned saved_cap=mt.queue_cap; mt.queue_cap=0;
    pthread_mutex_unlock(&mt.pool_lock); rejected.depth=1;
    assert(!mt_submit(&rejected) && !atomic_load(&ctx.tasks));
    pthread_mutex_lock(&mt.pool_lock); mt.queue_cap=saved_cap; pthread_mutex_unlock(&mt.pool_lock);
    unsigned limit=4*mt.workers;
    struct mt_task *tasks=calloc(limit+1,sizeof(*tasks)); assert(tasks);
    for(unsigned wave=0;wave<3;wave++) {
      atomic_store(&ctx.failed,wave==1);
      /* Park the idle pool so this client deterministically fills the limit.
         No allocation, collection or graph traversal happens while parked. */
      pthread_mutex_lock(&mt.world_lock); mt.collecting=1; pthread_mutex_unlock(&mt.world_lock);
      for(unsigned i=0;i<=limit;i++) {
        tasks[i]=(struct mt_task){.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),
                                  .ctx=&ctx,.depth=1};
        atomic_init(&tasks[i].done,0);
        assert(mt_submit(&tasks[i])==(i<limit));
        assert(atomic_load(&ctx.tasks)==(i<limit ? i+1 : limit));
      }
      /* Exercise both pool execution and the caller helping queued work. */
      struct mt_task *help=mt_pop(&ctx,0); assert(help);
      pthread_mutex_lock(&mt.world_lock); mt.collecting=0;
      pthread_cond_broadcast(&mt.world_cond); pthread_mutex_unlock(&mt.world_lock);
      atomic_fetch_add(&mt.helped,1); mt_execute(help);
      for(unsigned i=0;i<limit;i++) {
        mt_join(&tasks[i]);
        assert(mt_eq(tasks[i].result,mt_table(wave==1 ? 0 : UINT64_MAX)));
      }
      /* Reuse this exact context for the next wave, including after failure. */
      assert(!atomic_load(&ctx.tasks));
    }
    free(tasks);
  }
  atomic_store(&ctx.failed,0);
  struct mt_task root={.a=mt_table(UINT64_MAX),.b=mt_table(UINT64_MAX),.ctx=&ctx};
  mt_run_tasks(&root,1);
  assert(mt_eq(root.result,mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  root.target=mt.workers; /* A single targeted root still needs a broadcast. */
  mt_run_tasks(&root,1);
  assert(mt_eq(root.result,mt_table(UINT64_MAX)) && !atomic_load(&ctx.tasks));
  mt_leave();
#endif
}
/* Mandatory node failure must not memoize the false placeholder in a cache
   generation that already has free slots (no optional allocation to fail). */
static void test_failed_cache_mt(void) {
  backend_68mt_collect(); mt_enter();
  struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  mt_bdd x=mt_make(10,mt_table(UINT64_MAX),mt_table(0),&ctx);
  mt_bdd y=mt_make(11,mt_table(UINT64_MAX),mt_table(0),&ctx);
  struct mt_key key=mt_key_make(x,y,0,&ctx);
  struct mt_shard *shard=&mt.shards[mt_key_hash(&key)&(mt.segments-1)];
  struct mt_entry *slots=mt_alloc(16*sizeof(*slots)); assert(slots);
  mt_lock(shard); assert(!shard->cache[0].recent.cap);
  shard->cache[0].recent=(struct mt_generation){.slots=slots,.cap=16};
  pthread_mutex_unlock(&shard->lock);
  pthread_mutex_lock(&mt.slab_lock); uint64_t saved=mt.next_uid; mt.next_uid=UINT64_MAX;
  pthread_mutex_unlock(&mt.slab_lock); mt_leave();
  assert(!mt_and_native(&x,&y));
  mt_enter(); pthread_mutex_lock(&mt.slab_lock); mt.next_uid=saved;
  pthread_mutex_unlock(&mt.slab_lock); mt_leave();
  void *result=mt_and_native(&x,&y); assert(result);
  for(unsigned i=0;i<4;i++) assert(evaluate_mt(*(mt_bdd *)result,(uint64_t)i<<10)==(i==3));
  mt_destroy(result); mt_enter(); mt_unpin(x); mt_unpin(y); mt_leave(); backend_68mt_collect();
}
static struct mt_key test_table_key_mt(uint64_t *seed,unsigned shard,struct mt_context *ctx) {
  for(;;) {
    mt_bdd a=mt_table(mt_mix(++*seed)),b=mt_table(mt_mix(++*seed));
    struct mt_key key=mt_key_make(a,b,0,ctx);
    if((mt_key_hash(&key)&(mt.segments-1))==shard) return key;
  }
}
static void test_local_rotation_mt(void) {
  backend_68mt_collect(); mt_enter();
  struct mt_context ctx; mt_context_init(&ctx,NULL,0); uint64_t seed=0;
  struct mt_generation recent={.slots=mt_alloc(128*sizeof(struct mt_entry)),.cap=128};
  struct mt_generation old={.slots=mt_alloc(64*sizeof(struct mt_entry)),.cap=64};
  struct mt_generation other={.slots=mt_alloc(16*sizeof(struct mt_entry)),.cap=16};
  assert(recent.slots && old.slots && other.slots);
  struct mt_key retained={0};
  for(unsigned i=0;i<95;i++) {
    retained=test_table_key_mt(&seed,0,&ctx);
    mt_gen_add(&recent,&retained,mt_key_hash(&retained),mt_table(retained.a&retained.b));
  }
  struct mt_key k=test_table_key_mt(&seed,0,&ctx);
  mt_gen_add(&old,&k,mt_key_hash(&k),mt_table(k.a&k.b));
  k=test_table_key_mt(&seed,1,&ctx);
  mt_gen_add(&other,&k,mt_key_hash(&k),mt_table(k.a&k.b));
  mt.shards[0].cache[0].recent=recent; mt.shards[0].cache[0].old=old;
  mt.shards[1].cache[0].old=other;
  pthread_mutex_lock(&mt.memory_lock); size_t saved=mt.limit;
  mt.limit=(mt.used+16384)*10/9+1; pthread_mutex_unlock(&mt.memory_lock);
  uint64_t purges=mt.purges_old; k=test_table_key_mt(&seed,0,&ctx);
  mt_cache_insert(&k,mt_table(k.a&k.b));
  assert(mt.purges_old==purges && mt.used<=mt.limit);
  assert(mt.shards[0].cache[0].recent.cap==16 && mt.shards[0].cache[0].recent.count==1);
  assert(mt.shards[0].cache[0].old.cap==128 && mt.shards[0].cache[0].old.count==95);
  assert(mt.shards[1].cache[0].old.slots==other.slots);
  mt_bdd value; assert(mt_cache_find(&k,&value) && mt_eq(value,mt_table(k.a&k.b)));
  assert(mt_cache_find(&retained,&value) && mt_eq(value,mt_table(retained.a&retained.b)));
  pthread_mutex_lock(&mt.memory_lock); mt.limit=saved; pthread_mutex_unlock(&mt.memory_lock);
  mt_leave(); backend_68mt_collect();
}
static void test_dispatch_mt(mt_bdd a,mt_bdd b,mt_bdd expected) {
  size_t n=backend_68mt_stats(NULL,0);
  uint64_t *before=calloc(n,sizeof(*before)),*after=calloc(n,sizeof(*after)); assert(before && after);
  const void *inputs[65];
  for(unsigned i=0;i<65;i++) inputs[i]=i%2 ? &b : &a;
  assert(!mt_multi_native(inputs,0));
  assert(!mt_multi_native(inputs,(size_t)INT_MAX+1));
  assert(!mt_multi_native(inputs,SIZE_MAX));
  unsigned sizes[]={1,2,3,4,5,8,17,33,65};
  for(unsigned i=0;i<sizeof(sizes)/sizeof(*sizes);i++) {
    backend_68mt_stats(before,n);
    void *out=mt_multi_native(inputs,sizes[i]); assert(out);
    assert(mt_eq(*(mt_bdd *)out,sizes[i]==1 ? a : expected));
    backend_68mt_stats(after,n);
    for(unsigned w=0;w<mt.workers;w++) {
      size_t k=16+mt.segments*16+w*2;
      assert(after[k]>=before[k]+1); /* each worker ran its own initial partition */
    }
    mt_destroy(out);
  }
  mt_enter(); struct mt_context ctx; mt_context_init(&ctx,NULL,0);
  mt_bdd at_cutoff=mt_make(MT_PARALLEL_THRESHOLD,mt_table(UINT64_MAX),mt_table(0),&ctx);
  mt_bdd below_cutoff=mt_make(MT_PARALLEL_THRESHOLD-1,mt_table(UINT64_MAX),mt_table(0),&ctx);
  mt_bdd above_cutoff=mt_make(MT_PARALLEL_THRESHOLD+1,mt_table(UINT64_MAX),mt_table(0),&ctx);
  assert(!atomic_load(&ctx.failed)); mt_leave();
  int vars[]={0};
  for(unsigned exists=0;exists<2;exists++) {
    backend_68mt_collect(); backend_68mt_stats(before,n);
    void *out=exists ? mt_exists_native(&at_cutoff,&below_cutoff,vars,1) : mt_and_native(&at_cutoff,&below_cutoff);
    assert(out); backend_68mt_stats(after,n);
    assert(after[9]==before[9]); /* cutoff never submits even a root task */
    for(unsigned bits=0;bits<4;bits++) {
      uint64_t assignment=((uint64_t)(bits&1)<<MT_PARALLEL_THRESHOLD)|((uint64_t)(bits>>1)<<(MT_PARALLEL_THRESHOLD-1));
      assert(evaluate_mt(*(mt_bdd *)out,assignment)==(bits==3));
    }
    mt_destroy(out);
    backend_68mt_collect(); backend_68mt_stats(before,n);
    out=exists ? mt_exists_native(&above_cutoff,&at_cutoff,vars,1) : mt_and_native(&above_cutoff,&at_cutoff);
    assert(out); backend_68mt_stats(after,n);
    assert(after[9]>=before[9]+1);
    uint64_t dispatched=after[9];
    void *warm=exists ? mt_exists_native(&above_cutoff,&at_cutoff,vars,1) : mt_and_native(&above_cutoff,&at_cutoff);
    assert(warm && mt_eq(*(mt_bdd *)warm,*(mt_bdd *)out));
    backend_68mt_stats(after,n); assert(after[9]==dispatched);
    mt_destroy(warm);
    mt_destroy(out);
    backend_68mt_stats(before,n);
    mt_bdd truth=mt_table(UINT64_MAX);
    out=exists ? mt_exists_native(&above_cutoff,&truth,NULL,0) : mt_and_native(&above_cutoff,&above_cutoff);
    assert(out && mt_eq(*(mt_bdd *)out,above_cutoff));
    backend_68mt_stats(after,n); assert(after[9]==before[9]);
    mt_destroy(out);
  }
  /* Nontrivial branches above the threshold still reach the worker pool. */
  mt_enter();
  mt_bdd branch_a=mt_make(MT_PARALLEL_THRESHOLD+1,at_cutoff,below_cutoff,&ctx),branch_b=mt_make(MT_PARALLEL_THRESHOLD+1,below_cutoff,at_cutoff,&ctx);
  assert(!atomic_load(&ctx.failed)); mt_leave();
  backend_68mt_collect(); backend_68mt_stats(before,n);
  void *branched=mt_and_native(&branch_a,&branch_b); assert(branched);
  backend_68mt_stats(after,n);
  assert(after[9]>=before[9]+(mt.workers>1 ? 2 : 1));
  for(unsigned bits=0;bits<8;bits++) {
    uint64_t assignment=(uint64_t)bits<<(MT_PARALLEL_THRESHOLD-1);
    assert(evaluate_mt(*(mt_bdd *)branched,assignment)==((bits&3)==3));
  }
  mt_destroy(branched);
  mt_enter(); mt_unpin(branch_a); mt_unpin(branch_b); mt_leave();
  mt_enter(); mt_unpin(at_cutoff); mt_unpin(below_cutoff); mt_unpin(above_cutoff); mt_leave();
  free(before); free(after);
}
static void test_c68mt(unsigned workers) {
  assert(backend_68mt_init(0,16)==1);
  assert(backend_68mt_init(workers,3)==1);
  for(int fault=0;fault<3;fault++) {
    mt_fail_alloc_after=fault;
    assert(backend_68mt_init(workers,16)==2);
    mt_fail_alloc_after=-1;
    assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
  }
  mt_fail_thread_after=workers>1 ? 1 : 0;
  assert(backend_68mt_init(workers,16)==2);
  mt_fail_thread_after=-1;
  assert(!mt.initialized && !mt.used && !atomic_load(&mt.seeking));
  assert(backend_68mt_init(workers,16)==0);
  assert(backend_68mt_init(workers,16)==0);
  assert(backend_68mt_init(workers+1,16)==1);
  test_join_selection_mt();
#if MT_JOIN_POLICY>=3
  test_parked_join_mt();
#endif
  test_task_reservations_mt();
  test_deep_join_mt();
  test_failed_cache_mt();
  test_local_rotation_mt();
  test_transforms_mt();
  mt_enter();
  mt_bdd a=build_mt(19,17),b=build_mt(19,947);
  mt_leave();
  void *out=mt_and_native(&a,&b); assert(out);
  mt_bdd expected=*(mt_bdd *)out;
  for(uint64_t bits=0;bits<4096;bits++)
    assert(evaluate_mt(expected,bits)==(evaluate_mt(a,bits)&evaluate_mt(b,bits)));
  test_dispatch_mt(a,b,expected);
  const void *values[]={&a,&b,&a,&b,&a,&b,&a,&b};
  void *multi=mt_multi_native(values,8); assert(multi && mt_eq(*(mt_bdd *)multi,expected)); mt_destroy(multi);
  int vars[]={0,5,6,18};
  void *flipped=mt_flip_native(&a,vars,4); assert(flipped);
  for(uint64_t bits=0;bits<4096;bits++)
    assert(evaluate_mt(*(mt_bdd *)flipped,bits)==evaluate_mt(a,bits^UINT64_C(0x40061)));
  mt_destroy(flipped);
  pthread_t clients[4];
  pthread_barrier_t barrier; assert(!pthread_barrier_init(&barrier,NULL,4));
  struct same_triplet_mt same[4];
  for(unsigned i=0;i<4;i++) {
    same[i]=(struct same_triplet_mt){.barrier=&barrier,.a=a,.b=b};
    assert(!pthread_create(&clients[i],NULL,same_triplet_mt,&same[i]));
  }
  for(unsigned i=0;i<4;i++) assert(!pthread_join(clients[i],NULL));
  for(unsigned i=0;i<4;i++) assert(mt_eq(*(mt_bdd *)same[0].result,*(mt_bdd *)same[i].result));
  for(unsigned i=0;i<4;i++) mt_destroy(same[i].result);
  pthread_barrier_destroy(&barrier);
  backend_68mt_collect();
  mt_enter();
  struct mt_context high_ctx; mt_context_init(&high_ctx,NULL,0);
  mt_bdd high_a=mt_make(MT_PARALLEL_THRESHOLD+1,a,b,&high_ctx),high_b=mt_make(MT_PARALLEL_THRESHOLD+2,b,a,&high_ctx);
  assert(!atomic_load(&high_ctx.failed)); mt_leave();
  void *high_and=mt_and_native(&high_a,&high_b); assert(high_and);
  mt_enter(); size_t concurrent_limit=mt.limit;
  /* Leave room for the 10% global reserve even with sixteen worker stacks.
     The mandatory-allocation exhaustion test below uses a separate 256 KiB
     allowance; this phase exercises concurrent GC and forked operations. */
  pthread_mutex_lock(&mt.memory_lock); mt.limit=mt.used+8*1024*1024; pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  struct concurrent_mt data[4];
  for(int i=0;i<4;i++) { data[i]=(struct concurrent_mt){high_a,high_b,*(mt_bdd *)high_and,i%2}; assert(!pthread_create(&clients[i],NULL,concurrent_mt,&data[i])); }
  for(int i=0;i<4;i++) assert(!pthread_join(clients[i],NULL));
  mt_enter(); pthread_mutex_lock(&mt.memory_lock); assert(mt.used<=mt.limit); mt.limit=concurrent_limit;
  pthread_mutex_unlock(&mt.memory_lock); mt_leave();
  mt_destroy(high_and); mt_enter(); mt_unpin(high_a); mt_unpin(high_b); mt_leave();
  /* Same triplet, built concurrently by the clients, remains canonical. */
  void *again=mt_and_native(&a,&b); assert(again && mt_eq(expected,*(mt_bdd *)again)); mt_destroy(again);
  size_t length=backend_68mt_stats(NULL,0); uint64_t *stats=calloc(length,sizeof(*stats)); assert(stats);
  backend_68mt_stats(stats,length);
  assert(stats[length-2]>=stats[7] && stats[length-1]<=stats[length-2]);
  assert(stats[0]<=stats[2] && stats[1]<=stats[2] && stats[4]>0 && stats[9]>0);
  /* Hold enough distinct roots to exhaust a deliberately small remaining
     budget. Collection must fail cleanly instead of exceeding the limit. */
  mt_enter(); size_t original_limit=mt.limit;
  pthread_mutex_lock(&mt.memory_lock); mt.limit=mt.used+256*1024; pthread_mutex_unlock(&mt.memory_lock);
  mt_bdd roots[32768]; unsigned count=0; struct mt_context pressure; mt_context_init(&pressure,NULL,0);
  while(count<32768) {
    mt_bdd value=mt_make(25,mt_table((uint64_t)count+2),a,&pressure);
    if(atomic_load(&pressure.failed)) break;
    roots[count++]=value;
  }
  assert(count>0 && count<32768 && atomic_load(&pressure.failed));
  for(unsigned i=0;i<count;i++) mt_unpin(roots[i]);
  pthread_mutex_lock(&mt.memory_lock); assert(mt.used<=mt.limit); mt.limit=original_limit; pthread_mutex_unlock(&mt.memory_lock);
  mt_leave(); backend_68mt_collect();
  /* A retained root survives mandatory allocation failures and GC. */
  mt_enter(); size_t saved=mt.limit;
  pthread_mutex_lock(&mt.memory_lock); mt.limit=mt.used; pthread_mutex_unlock(&mt.memory_lock);
  void *impossible=mt_alloc(saved); assert(!impossible);
  assert(evaluate_mt(expected,42)==(evaluate_mt(a,42)&evaluate_mt(b,42)));
  pthread_mutex_lock(&mt.memory_lock); mt.limit=saved; pthread_mutex_unlock(&mt.memory_lock);
  mt_leave();
  mt_enter();
  pthread_mutex_lock(&mt.slab_lock); uint64_t saved_uid=mt.next_uid; mt.next_uid=UINT64_MAX;
  pthread_mutex_unlock(&mt.slab_lock);
  assert(!mt_node_native(32,&a,&b));
  pthread_mutex_lock(&mt.slab_lock); mt.next_uid=saved_uid; pthread_mutex_unlock(&mt.slab_lock);
  mt_leave();
  mt_destroy(out); mt_enter(); mt_unpin(a); mt_unpin(b); mt_leave();
  backend_68mt_collect(); backend_68mt_stats(stats,length); assert(stats[15]==0); free(stats);
}
#ifdef C68MT_STANDALONE
int main(int argc,char **argv) { test_c68mt(argc>1 ? (unsigned)atoi(argv[1]) : 4); return 0; }
#else
#include <caml/mlvalues.h>
#include <caml/memory.h>
CAMLprim value caml_test_c68mt(value unit) { CAMLparam1(unit); test_c68mt(4); CAMLreturn(Val_unit); }
#endif
