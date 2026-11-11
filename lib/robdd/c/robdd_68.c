/*
  Un robdd est une valeur étiquetée contenant une table de vérité uint64_t
  pour les variables 0 à 5 ou un pointeur vers un nœud binaire partagé.
  Les nœuds portent variable, identifiant, branches et compteur de références ;
  les indices décroissent vers les feuilles. Les références binaires ont un
  indicateur de négation, les tables sont inversées bit à bit. make normalise
  la branche false et partage les nœuds par hachage ; AND utilise des caches
  temporaires. NOMALLOC active une liste de nœuds réutilisables.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
#include <time.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>

static uint64_t table_false = 0;
static uint64_t table_true = -1;

static inline void table_show(uint64_t a){
  uint64_t n = 1L << 63;
  int i;
  for (i = 0; i < 64; i++){
    printf("%d", (a & n) ? 1 : 0);
    n = n >> 1;
  }
}

static inline uint64_t table_truevar(char v){
  uint64_t n = 1 << v;
  uint64_t t = ((1L << n) - 1) << n;
  while (n < 64){
    n = n << 1;
    t = (t << n) | t;
  }
  return t;
}

static int table_count(uint64_t table){
  int c = 0;
  while (table != 0){
    c = c + (table & 1);
    table = table >> 1L;
  }
  return c;
}

static inline uint64_t table_and(uint64_t a, uint64_t b){
  return a & b;
}

static inline uint64_t table_or(uint64_t a, uint64_t b){
  return a | b;
}

static inline uint64_t table_not(uint64_t a){
  return ~ a;
}

struct robdd;
struct robdd_s;
union robdd_content;

enum implem { binary, table };

union robdd_content {
  uint64_t table;
  struct robdd_s *binary;
};

struct robdd_i {
  union robdd_content r;
  /* Deux tags dans un octet : table/binaire et négation. */
  union {
    uint8_t flags;
    struct {
      uint8_t i : 1;
      uint8_t not : 1;
    };
  };
};

struct robdd_s {
  /* nref occupe les 24 bits bas, var les 8 bits hauts. */
  uint32_t nref_var;
  int uid;
  struct robdd_i true;
  struct robdd_i false;
};

#define ROBDD68_NREF_MASK UINT32_C(0x00ffffff)
#define ROBDD68_MAX_NREF ROBDD68_NREF_MASK

static inline uint32_t robdd_refcount(const struct robdd_s *node) {
  return node->nref_var & ROBDD68_NREF_MASK;
}

static inline int robdd_var(const struct robdd_s *node) {
  return (int)(node->nref_var >> 24);
}

static inline void robdd_set_header(struct robdd_s *node, int var, uint32_t refs) {
  assert(var >= 0 && var <= UINT8_MAX);
  assert(refs <= ROBDD68_MAX_NREF);
  node->nref_var = ((uint32_t)var << 24) | refs;
}

static inline void robdd_set_refcount(struct robdd_s *node, uint32_t refs) {
  assert(refs <= ROBDD68_MAX_NREF);
  node->nref_var = (node->nref_var & UINT32_C(0xff000000)) | refs;
}

_Static_assert(sizeof(struct robdd_i) == 16, "robdd_i doit rester à 16 octets");
_Static_assert(offsetof(struct robdd_i, flags) == sizeof(union robdd_content),
               "les tags robdd_i doivent tenir après la charge utile");
_Static_assert(sizeof(struct robdd_s) == 40, "robdd_s compact doit faire 40 octets");

#ifdef NOMALLOC
union robdd_s_list{
  struct robdd_s robdd;
  union robdd_s_list *next;
};
static union robdd_s_list *free_robdds = NULL;
static struct robdd_s * malloc_robdd_s(){
  if (free_robdds == NULL){
    int n = 100000, i;
    union robdd_s_list *li = malloc(n * sizeof(union robdd_s_list));
    for (i = 0; i < n - 1; i++){
      li[i].next = li+1+i;
    }
    li[n - 1].next = NULL;
    free_robdds = li;
  }
  struct robdd_s *p = &free_robdds->robdd;
  free_robdds = free_robdds->next;
  return p;
}

static void free_robdd_s(struct robdd_s *p){
  union robdd_s_list *a = (union robdd_s_list *)p;
  a->next = free_robdds;
  free_robdds = a;
}

#else

static void free_robdd_s(struct robdd_s *p){
  free(p);
}
static struct robdd_s * malloc_robdd_s(){
  return malloc(sizeof(struct robdd_s));
}

#endif

typedef struct robdd_i robdd;

static int global_uid = 0;

static robdd true, false;

static inline robdd robdd_of_table(uint64_t t){
  robdd out;
  out.flags = 0;
  out.r.table = t;
  out.i = table;
  out.not = 0;
  return out;
}

static int robdd_eq(robdd a, robdd b){
  return a.i == b.i &&
    (
     (a.i == table && b.r.table == a.r.table) ||
     (a.i == binary && b.r.binary->uid == a.r.binary->uid)
     );
}

static inline void retain(robdd a){
  if (a.i == binary) {
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == ROBDD68_MAX_NREF) abort();
    robdd_set_refcount(a.r.binary, refs + 1);
  }
}

struct list {
  robdd r;
  struct list *next;
};

static struct list ** tab_hash_make = NULL;

#define LENHASH 100000

/* Les composantes sont mélangées séparément : notamment, les couples (a,a)
   ne doivent pas tous aboutir dans le même compartiment. */
static uint64_t hash_mix68(uint64_t x){
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair68(uint64_t a, uint64_t b){
  uint64_t y = hash_mix68(b);
  return hash_mix68(a) ^ ((y << 1) | (y >> 63));
}

static uint64_t hash_node68(uint64_t a, uint64_t b, int var,
                            int a_binary, int b_binary, int a_not){
  uint64_t tags = ((uint64_t)(unsigned int)var << 3) |
                  ((uint64_t)!!a_binary << 2) | ((uint64_t)!!b_binary << 1) | !!a_not;
  return hash_pair68(a, b) ^ hash_mix68(tags);
}

static int findPtrInCache(robdd t){
  int i;
  for (i = 0; i < LENHASH; i++){
    struct list *cache = tab_hash_make[i];
    while(cache != NULL){
      robdd c = cache->r;
      cache = cache->next;
      if (robdd_eq(t, c.r.binary->false)) return 1;
      if (robdd_eq(t, c.r.binary->true)) return 1;
    }
  }
  return 0;
}

static inline void remInCache(robdd t){
  uint64_t hasht = t.r.binary->true.i == table ?
        t.r.binary->true.r.table : t.r.binary->true.r.binary->uid;
  uint64_t hashf = t.r.binary->false.i == table ?
        t.r.binary->false.r.table : t.r.binary->false.r.binary->uid;
  int var = robdd_var(t.r.binary);
  uint64_t hash = hash_node68(hasht, hashf, var,
                                 t.r.binary->true.i == binary,
                                 t.r.binary->false.i == binary,
                                 t.r.binary->true.i == binary && t.r.binary->true.not);
  int index = hash % LENHASH;
  struct list *cache = tab_hash_make[index];
  struct list *prev = NULL;
  while(cache != NULL){
    robdd c = cache->r;
    if (c.r.binary == NULL){
      return;
    }
    if (c.r.binary->uid == t.r.binary->uid){
      if (prev == NULL){
        tab_hash_make[index] = cache->next;
      }else{
        prev->next = cache->next;
      }
      free(cache);
      return;
    }
    prev = cache;
    cache = cache->next;
  }
}

static inline int findInCache(robdd *out, struct list** cache, robdd t, robdd f, int var){

  assert(f.not == 0);
  assert(f.i == table || !f.not);

  if (tab_hash_make == NULL){
    tab_hash_make = calloc(LENHASH, sizeof(struct list **));
  }
  uint64_t hasht = t.i == table ? t.r.table : t.r.binary->uid;
  uint64_t hashf = f.i == table ? f.r.table : f.r.binary->uid;

  uint64_t tnot = t.i == table ? 0 : t.not;

  uint64_t hash = hash_node68(hasht, hashf, var, t.i == binary, f.i == binary, tnot != 0);
  int index = hash % LENHASH;
  //printf("index=%d\n", index);
  (*cache) = tab_hash_make[index];
  struct list *cache2 = *cache;
  while(cache2 != NULL){
    robdd c = cache2->r;
    //printf("c.uid=%d\n", c.r.binary->uid);
    if (robdd_var(c.r.binary) == var){
      uint64_t hasht2 = c.r.binary->true.i == table ?
        c.r.binary->true.r.table : c.r.binary->true.r.binary->uid;
      uint64_t hashf2 = c.r.binary->false.i == table ?
        c.r.binary->false.r.table : c.r.binary->false.r.binary->uid;

      uint64_t tnot2 = c.r.binary->true.i == table ?
        0 : c.r.binary->true.not;

      if (c.r.binary->true.i == t.i && c.r.binary->false.i == f.i &&
          hasht == hasht2 && hashf == hashf2 && tnot == tnot2){
        (*out) = c;
        return 1;
      }
    }
    (*cache) = cache2;
    cache2 = (*cache)->next;
  }
  if (*cache == NULL){
    (*cache) = malloc(sizeof(struct list));
    tab_hash_make[index] = *cache;
    (*cache)->next = NULL;
  }else{
    (*cache)->next = malloc(sizeof(struct list));
    (*cache) = (*cache)->next;
    (*cache)->next = NULL;
  }
  return 0;
}

static robdd not(robdd r);

static inline robdd make(int var, robdd t, robdd f){
  if (var < 6){
    assert (t.i == table && f.i == table);
    int n = 1 << var;
    uint64_t masque = ((1L << n)- 1);
    uint64_t i_t = t.r.table & masque;
    uint64_t i_f = f.r.table & masque;
    uint64_t i = (i_t << n) | i_f;
    while (n < 32){
      n = n << 1;
      i = (i << n) | i;
    }
    return robdd_of_table(i);
  }else{
    assert (f.i == table || robdd_var(f.r.binary) < var);
    assert (t.i == table || robdd_var(t.r.binary) < var);

    if (t.i == table && f.i == table &&
        t.r.table == f.r.table
        ){
      retain(t);
      return t;
      }

    if (t.i == binary && f.i == binary &&
        t.r.binary->uid == f.r.binary->uid &&
        t.not == f.not
        ){
      retain(t);
      return t;
      }

    int not_;
    if ((f.i == binary && f.not) || (f.i == table && f.r.table & 1)){
      f = not(f);
      t = not(t);
      not_ = 1;
    }else{
      not_ = 0;
    }

    robdd out;
    out.flags = 0;
    #ifndef NOCACHE
    struct list *cache = NULL;
    if (findInCache(&out, &cache, t, f, var)){
      retain(out);
      assert(out.i == binary);
      assert(robdd_var(out.r.binary) == var);

      assert(f.i == out.r.binary->false.i);
      assert(t.i == out.r.binary->true.i);

      assert(f.i == table || out.r.binary->false.r.binary->uid == f.r.binary->uid);
      assert(t.i == table || out.r.binary->true.r.binary->uid == t.r.binary->uid);

      assert(f.i == binary || out.r.binary->false.r.table == f.r.table);
      assert(t.i == binary || out.r.binary->true.r.table == t.r.table);

      out.not = not_;
      return out;
    }
    #endif
    out.r.binary = malloc_robdd_s(); //malloc(sizeof(struct robdd_s));
    out.i = binary;
    if (var < 0 || var > UINT8_MAX) abort();
    out.r.binary->uid = global_uid;
    robdd_set_header(out.r.binary, var, 1);
    out.not = not_;
    out.r.binary->true = t;
    out.r.binary->false = f;
    retain(t);
    retain(f);
    global_uid ++;
    #ifndef NOCACHE
    cache->r = out;
    #endif
    return out;
  }
}

static inline void release(robdd a){
  if (a.i == binary){
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == 0) abort();
    robdd_set_refcount(a.r.binary, refs - 1);
    if (refs == 1){
      //      assert(findPtrInCache(a) == 0);
      #ifndef NOCACHE
      remInCache(a);
      #endif
      release(a.r.binary->true);
      release(a.r.binary->false);
      free_robdd_s(a.r.binary);
      a.r.binary = NULL;
    }
  }
}

static inline robdd make_true(int var){
  return make(var, true, false);
}

static inline robdd make_false(int var){
  return make(var, false, true);
}

struct list3 {
  uint64_t a, b;
  robdd c;
  struct list3 *next;
};

#ifndef LENCACHEAND
#define LENCACHEAND 10000
#endif

static struct list3 **and_binary_table, **and_binary_binary;

struct and_cache_profile {
  uint64_t create_calls, create_nanoseconds;
  uint64_t remove_calls, remove_nanoseconds;
  uint64_t create_in_remove_calls, create_in_remove_nanoseconds;
  uint64_t remove_in_remove_calls, remove_in_remove_nanoseconds;
  uint64_t and_calls, and_inclusive_nanoseconds, and_exclusive_nanoseconds;
  uint64_t find_calls, find_nanoseconds;
  uint64_t find_misses, find_probes, find_max_probes;
};
static struct and_cache_profile and_cache_profile68;
static int and_cache_context_remove68;
static int and_function_profile_enabled68;
struct and_profile_frame68 {
  uint64_t child_and_nanoseconds, child_find_nanoseconds;
  struct and_profile_frame68 *parent;
};
static _Thread_local struct and_profile_frame68 *and_profile_top68;

static uint64_t profile_now_nanoseconds68(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) return 0;
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}

static unsigned long long profile_and68, profile_multi68, profile_cache_hit68, profile_cache_miss68;
static time_t profile_last68;
static int profile_on68 = -1;
static void profile_tick68(int multi, int hit) {
  if (profile_on68 < 0) profile_on68 = getenv("ROBDD_PROFILE") != NULL;
  if (!profile_on68) return;
  if (multi) profile_multi68++;
  else profile_and68++;
  if (hit >= 0) {
    if (hit) profile_cache_hit68++;
    else profile_cache_miss68++;
  }
  if (((profile_and68 + profile_multi68) & 0x3ffff) == 0) {
    time_t now = time(NULL);
    if (now - profile_last68 >= 5) {
      fprintf(stderr, "ROBDD_PROFILE C68 and=%llu multi=%llu cache_hit=%llu cache_miss=%llu uid=%llu\n",
              profile_and68, profile_multi68, profile_cache_hit68, profile_cache_miss68,
              (unsigned long long)global_uid);
      fflush(stderr);
      profile_last68 = now;
    }
  }
}

static inline int findInCacheAnd_body68(robdd **out, uint64_t a, uint64_t b,
                                        struct list3 **cache){
  uint64_t probes = 0;
  if (cache == and_binary_binary && a > b) {
    uint64_t tmp = a;
    a = b;
    b = tmp;
  }
  int hash = hash_pair68(a, b) % LENCACHEAND;
  struct list3 *li = cache[hash];
  struct list3 *prev = NULL;
  while (li != NULL){
    if (and_function_profile_enabled68) probes++;
    if (li->a == a && li->b == b){
      if (and_function_profile_enabled68) {
        and_cache_profile68.find_probes += probes;
        if (probes > and_cache_profile68.find_max_probes)
          and_cache_profile68.find_max_probes = probes;
      }
      profile_tick68(0, 1);
      (*out) = &li->c;
      return 1;
    }
    prev = li;
    li = li->next;
  }
  if (and_function_profile_enabled68) {
    and_cache_profile68.find_misses++;
    and_cache_profile68.find_probes += probes;
    if (probes > and_cache_profile68.find_max_probes)
      and_cache_profile68.find_max_probes = probes;
  }
  li = prev;
  profile_tick68(0, 0);
  if (prev == NULL){
    li = malloc(sizeof(struct list3));
    cache[hash] = li;
    li->next = NULL;
    li->a = a;
    li->b = b;
    (*out) = &li->c;
  }else{
    li->next = malloc(sizeof(struct list3));
    li = li->next;
    li->next = NULL;
    li->a = a;
    li->b = b;
    (*out) = &li->c;
  }
  return 0;
}

static inline int findInCacheAnd(robdd **out, uint64_t a, uint64_t b, struct list3 **cache){
  uint64_t started, elapsed;
  int result;
  if (!and_function_profile_enabled68)
    return findInCacheAnd_body68(out, a, b, cache);
  started = profile_now_nanoseconds68();
  result = findInCacheAnd_body68(out, a, b, cache);
  elapsed = profile_now_nanoseconds68() - started;
  and_cache_profile68.find_calls++;
  and_cache_profile68.find_nanoseconds += elapsed;
  if (and_profile_top68)
    and_profile_top68->child_find_nanoseconds += elapsed;
  return result;
}


static inline uint64_t id(robdd a){
  if (a.i == binary){
    uint64_t t = a.r.binary->uid;
    return (t << 1L) | a.not;
  }else
    return a.r.table;
}

static inline robdd and_(robdd a, robdd b);

static inline robdd and_body68(robdd a, robdd b){
  if (a.i == table){
    if (b.i == table){
      return robdd_of_table(table_and(a.r.table, b.r.table));
    }else{
      return and_(b, a);
    }
  }else{

    if (b.i == table){

      if (b.r.table == true.r.table){
        retain(a);
        return a;
      }
      if (b.r.table == false.r.table) return false;
      robdd *out = NULL;
      if (findInCacheAnd( &out, id(a), id(b), and_binary_table)){
        retain(*out);
        return (*out);
      }

      robdd ta = a.r.binary->true;
      robdd fa = a.r.binary->false;

      if (a.not){
        ta = not(ta);
        fa = not(fa);
      }

      robdd t = and_(ta, b);
      robdd f = and_(fa, b);
      (*out) = make(robdd_var(a.r.binary), t, f);
      retain(*out);
      release(t);
      release(f);
      return (*out);
    }else{

      if (a.r.binary->uid == b.r.binary->uid){  // si on a (A &&& A)
        if ( a.not == b.not ){
          retain(a);
          return a;
        }else{
          return false; // si on a (A &&& non A)
        }
      }

      if (robdd_var(a.r.binary) == robdd_var(b.r.binary)){

        robdd *out = NULL;
        if (findInCacheAnd( &out,
                            id(a),
                            id(b),
                            and_binary_binary)){
          retain(*out);

          assert(out->i == table || robdd_var(out->r.binary) <= robdd_var(a.r.binary));

          return (*out);
        }

        robdd ta = a.r.binary->true;
        robdd tb = b.r.binary->true;
        robdd fa = a.r.binary->false;
        robdd fb = b.r.binary->false;

        if (a.not){
          ta = not(ta);
          fa = not(fa);
        }
        if (b.not){
          tb = not(tb);
          fb = not(fb);
        }

        robdd t = and_(ta, tb);
        robdd f = and_(fa, fb);

        (*out) = make(robdd_var(a.r.binary), t, f);
        release(t);
        release(f);
        retain(*out);
        return (*out);
      }else if (robdd_var(a.r.binary) > robdd_var(b.r.binary)){
        robdd *out = NULL;
        if (findInCacheAnd( &out,
                            id(a),
                            id(b),
                            and_binary_binary)){
          retain(*out);
          return (*out);
          }

        robdd ta = a.r.binary->true;
        robdd fa = a.r.binary->false;

        if (a.not){
          ta = not(ta);
          fa = not(fa);
        }

        robdd t = and_(ta, b);
        robdd f = and_(fa, b);
        (*out) = make(robdd_var(a.r.binary), t, f);
        release(t);
        release(f);
        retain(*out);
        return (*out);
      }else{
        return and_(b, a);
      }
    }
  }
}

static inline robdd and_(robdd a, robdd b){
  struct and_profile_frame68 frame = {0, 0, and_profile_top68};
  uint64_t started, elapsed, nested;
  robdd result;
  profile_tick68(0, -1);
  if (!and_function_profile_enabled68)
    return and_body68(a, b);
  started = profile_now_nanoseconds68();
  and_profile_top68 = &frame;
  result = and_body68(a, b);
  elapsed = profile_now_nanoseconds68() - started;
  and_profile_top68 = frame.parent;
  and_cache_profile68.and_calls++;
  and_cache_profile68.and_inclusive_nanoseconds += elapsed;
  nested = frame.child_and_nanoseconds + frame.child_find_nanoseconds;
  and_cache_profile68.and_exclusive_nanoseconds += elapsed > nested ? elapsed - nested : 0;
  if (frame.parent)
    frame.parent->child_and_nanoseconds += elapsed;
  return result;
}

/* Each backend includes this file in its own translation unit. */
static int created_and_cache = 0;

static void and_create_caches(){
  created_and_cache ++;
  if (created_and_cache != 1) return;
  uint64_t started = profile_now_nanoseconds68();
  and_cache_profile68.create_calls++;
  if (and_cache_context_remove68) and_cache_profile68.create_in_remove_calls++;
  if (and_binary_binary == NULL){
    and_binary_binary = calloc(LENCACHEAND, sizeof(*and_binary_binary));
  }
  if (and_binary_table == NULL){
    and_binary_table = calloc(LENCACHEAND, sizeof(*and_binary_table));
  }
  uint64_t elapsed = profile_now_nanoseconds68() - started;
  and_cache_profile68.create_nanoseconds += elapsed;
  if (and_cache_context_remove68)
    and_cache_profile68.create_in_remove_nanoseconds += elapsed;
}

static void and_remove_caches(){
  created_and_cache --;
  if (created_and_cache != 0) return;
  uint64_t started = profile_now_nanoseconds68();
  and_cache_profile68.remove_calls++;
  if (and_cache_context_remove68) and_cache_profile68.remove_in_remove_calls++;
  int i;
  for (i= 0; i < LENCACHEAND; i++){
    if (and_binary_binary[i] != NULL){
      struct list3 *p, *n;
      p = and_binary_binary[i];
      n = p->next;
      while (p != NULL){
        release(p->c);
        free(p);
        p = n;
        if (n != NULL) n = n->next;
      }
      and_binary_binary[i] = NULL;
    }
  }
  for (i = 0; i < LENCACHEAND; i++) {
    struct list3 *p = and_binary_table[i];
    while (p != NULL) {
      struct list3 *next = p->next;
      release(p->c);
      free(p);
      p = next;
    }
    and_binary_table[i] = NULL;
  }
  //free(and_binary_binary);
  //and_binary_binary = NULL;
  //free(and_binary_table);
  //and_binary_table = NULL;
  uint64_t elapsed = profile_now_nanoseconds68() - started;
  and_cache_profile68.remove_nanoseconds += elapsed;
  if (and_cache_context_remove68)
    and_cache_profile68.remove_in_remove_nanoseconds += elapsed;
}

static inline robdd and(robdd a, robdd b){
  /* Une opération sur deux tables n'a pas besoin du cache récursif. */
  if (a.i == table && b.i == table)
    return robdd_of_table(table_and(a.r.table, b.r.table));
  if (a.i == table && a.r.table == 0) return a;
  if (b.i == table && b.r.table == 0) return b;
  if (a.i == table && a.r.table == UINT64_MAX) { retain(b); return b; }
  if (b.i == table && b.r.table == UINT64_MAX) { retain(a); return a; }
  and_create_caches();
  robdd out = and_(a, b);
  and_remove_caches();
  return out;
}

static robdd and_tab_(robdd *tab, int n, int* ntorelease, robdd * torelease){
  if (n == 0) return true;
  if (n == 1){
    retain(tab[0]);
    return tab[0];
  }
  if (n == 2) return and(tab[0], tab[1]);
  robdd a = and_tab_(tab, n / 2, ntorelease, torelease);
  robdd b = and_tab_(tab + n / 2, n - n / 2, ntorelease, torelease);
  robdd out = and(a, b);
  torelease[ntorelease[0] ++] = a;
  torelease[ntorelease[0] ++] = b;
  return out;
}

static robdd and_tab(robdd *tab, int n){
  robdd *torelease;
  torelease = calloc(n, sizeof(robdd) * 2);
  int ntorelease = 0;
  and_create_caches();
  int i, j;
  robdd tmp;
  for (i = 0; i < n; i ++){
    for (j = i + 1; j < n; j ++){
      if (
          (tab[i].i == table && tab[j].i == binary) ||
          (tab[i].i == binary && tab[j].i == binary &&
           robdd_var(tab[i].r.binary) < robdd_var(tab[j].r.binary)
           )
        ){
        tmp = tab[i];
        tab[i] = tab[j];
        tab[j] = tmp;
      }
    }
  }

  robdd out = and_tab_(tab, n, &ntorelease, torelease);
  for (i = 0; i < ntorelease; i++){
    release(torelease[i]);
  }
  free(torelease);
  and_remove_caches();
  return out;
}

static robdd multi_and_(robdd *tab, int n, uint64_t table0){
  profile_tick68(1, -1);
  int i, j;
  if (table0 == 0) return false;
  if (n == 0) return robdd_of_table(table0);

  int maxvar = 0, nmaxvar = 0, lastIndice = 0;
  int noalloc = 1;
  for (i = 0; i < n; i ++){
    if (tab[i].i == table){
      table0 = table_and(tab[i].r.table, table0);
    }else{
      noalloc = 0;
      if (robdd_var(tab[i].r.binary) > maxvar){
        nmaxvar = 1;
        lastIndice = i;
        maxvar = robdd_var(tab[i].r.binary);
      }else if (robdd_var(tab[i].r.binary) == maxvar){
        nmaxvar ++;
      }
      // ça rend la fonction 5* plus lente
      /*for (j = i + 1; j < n; j ++){
        if (tab[j].i == binary && tab[j].r.binary->uid == tab[i].r.binary->uid){
          if (tab[j].not != tab[i].not) return false;
          tab[j] = tab[n - 1];
          n --;
        }
        }*/
    }
  }
  if (noalloc){
    return robdd_of_table(table0);
  }else if (nmaxvar == 1){
    // J'ignore si c'est tant une bonne idée...
    robdd finalAnd = tab[lastIndice];
    tab[lastIndice] = tab[0];
    robdd m = multi_and_(tab + 1, n - 1, table0);
    robdd out = and_(finalAnd, m);
    release(m);
    return out;
  }
  robdd *t, *f;
  int nt = 0, nf = 0;
  t = malloc(sizeof(robdd) * 2 * n);
  f = t + n;
  for (i = 0; i < n; i ++){
    if (tab[i].i == binary){
      if (robdd_var(tab[i].r.binary) == maxvar){
        t[nt] = tab[i].r.binary->true;
        f[nf] = tab[i].r.binary->false;
        if (tab[i].not){
          f[nf] = not(f[nf]);
          t[nt] = not(t[nt]);
        }
        nt++;
        nf++;
      }else{
        t[nt] = tab[i];
        f[nf] = tab[i];
        nt++;
        nf++;
      }
    }
  }
  robdd trobdd, frobdd;
  if (nf == 0) frobdd = robdd_of_table(table0);
  else frobdd = multi_and_(f, nf, table0);
  if (nt == 0) trobdd = robdd_of_table(table0);
  else trobdd = multi_and_(t, nt, table0);
  free(t);
  robdd out = make(maxvar, trobdd, frobdd);
  release(trobdd);
  release(frobdd);
  return out;
}

static robdd multi_and(robdd *tab, int n){
  and_create_caches();
  robdd out = and_tab(tab, n);
  //robdd out = multi_and_(tab, n, true.r.table);
  and_remove_caches();
  return out;
}

static inline robdd not(robdd a){
  robdd out;
  out.flags = 0;
  if (a.i == table){
    out.i = table;
    out.not = 0;
    out.r.table = table_not(a.r.table);
  }else{
    out.i = binary;
    out.r.binary = a.r.binary;
    out.not = !a.not;
  }
  return out;
}

static inline robdd nvartrue_(int *vars, int l, int n, robdd **cache, robdd end){
  if (l == 0) return n == 0 ? true : end;
  if (n < 0) return false;
  if (n == 0){
    int i;
    robdd acc = true;
    for (i = l - 1; i >= 0; i--){
      robdd acc0 = make(vars[i], false, acc);
      release(acc);
      acc = acc0;
    }
    return acc;
  }
  if (cache[n][l].r.binary != NULL){
    retain(cache[n][l]);
    return cache[n][l];
    }
  robdd a = nvartrue_(vars + 1, l - 1, n - 1, cache, end);
  robdd b = nvartrue_(vars + 1, l - 1, n, cache, end);
  robdd out = make(vars[0], a, b);
  retain(out);
  release(a);
  release(b);
  cache[n][l] = out;
  return out;
}

static inline robdd nvartrue(int* vars, int l, int n){
  int i, j, tmp;
  robdd **cache = calloc(n + 1, sizeof(robdd *));
  for (i = 0; i <= n ; i++){
    cache[i] = calloc(l + 1, sizeof(robdd));
  }
  for (i = 0; i < l; i ++){
    for (j = i + 1; j < l; j ++){
      if (vars[i] < vars[j]){
        tmp = vars[i];
        vars[i] = vars[j];
        vars[j] = tmp;
      }
    }
  }
  robdd out = nvartrue_(vars, l, n, cache, false);
  for (i = 0; i < n + 1; i++){
    int j;
    for (j = 0; j < l + 1; j++){
      if (cache[i][j].r.binary != NULL) release(cache[i][j]);
    }
    free(cache[i]);
  }
  free(cache);
  return out;
}

static inline robdd maxnvartrue(int* vars, int l, int n){
  int i, j, tmp;
  robdd **cache = calloc(n + 1, sizeof(robdd *));
  for (i = 0; i <= n ; i++){
    cache[i] = calloc(l + 1, sizeof(robdd));
  }
  for (i = 0; i < l; i ++){
    for (j = i + 1; j < l; j ++){
      if (vars[i] < vars[j]){
        tmp = vars[i];
        vars[i] = vars[j];
        vars[j] = tmp;
      }
    }
  }
  robdd out = nvartrue_(vars, l, n, cache, true);
  for (i = 0; i < n + 1; i++){
    int j;
    for (j = 0; j < l + 1; j++){
      if (cache[i][j].r.binary != NULL) release(cache[i][j]);
    }
    free(cache[i]);
  }
  free(cache);
  return out;
}

static robdd or(robdd a, robdd b){
  return not(and(not(a), not(b)));
}

/* Le cache est local à un appel : ses clés sont des pointeurs vers des nœuds
   gardés vivants par la racine pendant tout le parcours. La polarité effective
   est incluse dans la clé, car un nœud peut être compté vrai ou faux. */
struct count_positions_entry68 {
  const struct robdd_s *node;
  uint64_t count;
  unsigned char count_true;
};

struct count_positions_cache68 {
  struct count_positions_entry68 *entries;
  size_t capacity;
  size_t size;
};

static size_t count_positions_hash68(const struct robdd_s *node, int count_true) {
  uint64_t key = (uint64_t)(uintptr_t)node;
  if (count_true) key ^= UINT64_C(0x9e3779b97f4a7c15);
  return (size_t)hash_mix68(key);
}

static int count_positions_cache_resize68(struct count_positions_cache68 *cache,
                                           size_t capacity) {
  struct count_positions_entry68 *entries;
  size_t i;
  if (capacity < 128 || (capacity & (capacity - 1)) != 0 ||
      capacity > SIZE_MAX / sizeof(*entries)) return 0;
  entries = calloc(capacity, sizeof(*entries));
  if (!entries) return 0;
  for (i = 0; i < cache->capacity; ++i) {
    struct count_positions_entry68 entry = cache->entries[i];
    if (entry.node) {
      size_t slot = count_positions_hash68(entry.node, entry.count_true) & (capacity - 1);
      while (entries[slot].node) slot = (slot + 1) & (capacity - 1);
      entries[slot] = entry;
    }
  }
  free(cache->entries);
  cache->entries = entries;
  cache->capacity = capacity;
  return 1;
}

static int count_positions_cache_find68(const struct count_positions_cache68 *cache,
                                         const struct robdd_s *node, int count_true,
                                         uint64_t *count) {
  size_t slot, start;
  if (!cache->capacity) return 0;
  slot = count_positions_hash68(node, count_true) & (cache->capacity - 1);
  start = slot;
  while (cache->entries[slot].node) {
    const struct count_positions_entry68 *entry = &cache->entries[slot];
    if (entry->node == node && entry->count_true == (unsigned char)count_true) {
      *count = entry->count;
      return 1;
    }
    slot = (slot + 1) & (cache->capacity - 1);
    if (slot == start) return 0;
  }
  return 0;
}

static void count_positions_cache_insert68(struct count_positions_cache68 *cache,
                                            const struct robdd_s *node, int count_true,
                                            uint64_t count) {
  size_t slot;
  if (!cache->capacity) {
    if (!count_positions_cache_resize68(cache, 128)) return;
  } else if (cache->size >= cache->capacity - cache->capacity / 4 &&
             cache->capacity <= SIZE_MAX / 2) {
    /* En cas d'échec d'allocation, la table existante reste valide et le
       comptage continue sans mémoriser cette entrée. */
    (void)count_positions_cache_resize68(cache, cache->capacity * 2);
  }
  if (cache->size == cache->capacity) return;
  slot = count_positions_hash68(node, count_true) & (cache->capacity - 1);
  while (cache->entries[slot].node) slot = (slot + 1) & (cache->capacity - 1);
  cache->entries[slot].node = node;
  cache->entries[slot].count_true = (unsigned char)count_true;
  cache->entries[slot].count = count;
  ++cache->size;
}

static uint64_t count_positions_cached68(robdd a, int countTrue,
                                          struct count_positions_cache68 *cache) {
  if (a.i == table){
    return countTrue ? __builtin_popcountll(a.r.table) : 64 - __builtin_popcountll(a.r.table);
  }else{
    if (a.not) {
      countTrue = !countTrue;
    }
    uint64_t cached;
    if (count_positions_cache_find68(cache, a.r.binary, countTrue, &cached))
      return cached;
    uint64_t t = count_positions_cached68(a.r.binary->true, countTrue, cache);
    uint64_t f = count_positions_cached68(a.r.binary->false, countTrue, cache);
    int var = robdd_var(a.r.binary);
    int vt = a.r.binary->true.i == table ? 5 : robdd_var(a.r.binary->true.r.binary);
    int vf = a.r.binary->false.i == table ? 5 : robdd_var(a.r.binary->false.r.binary);
    t = t << (var - vt - 1);
    f = f << (var - vf - 1);
    assert(var > vt && var > vf);
    cached = t + f;
    count_positions_cache_insert68(cache, a.r.binary, countTrue, cached);
    return cached;
  }
}

static uint64_t count_positions(robdd a, int countTrue){
  struct count_positions_cache68 cache = {0};
  uint64_t count = count_positions_cached68(a, countTrue, &cache);
  free(cache.entries);
  return count;
}

static void internal_iter_table(uint64_t table, int bits, int var, void (*iter2)(char*), char *vars){
  if (table == 0) return;
  if (table == 1 && var == -1){
    iter2(vars);
    return;
  }
  uint64_t masque = (1L << bits) - 1;
  //printf("%lx %lx, %d, %d\n", table, masque, bits, var);
  vars[var] = 1;
  internal_iter_table((table >> bits) & masque, bits / 2, var - 1, iter2, vars);
  vars[var] = 0;
  internal_iter_table(table & masque, bits / 2, var - 1, iter2, vars);
}

static void internal_iter(robdd a, void (*iter2)(char*), char *vars, int var, int not){
  if (a.i == table && a.r.table == 0) return;
  int vara = a.i == table ? 5 : robdd_var(a.r.binary);
  if (vara != var){
    vars[var] = 0;
    internal_iter(a, iter2, vars, var - 1, not);
    vars[var] = 1;
    internal_iter(a, iter2, vars, var - 1, not);
  }else if (a.i == table){
    internal_iter_table(not ? ~a.r.table : a.r.table, 32, 5, iter2, vars);
  }else{
    if (a.not) not = !not;
    vars[var] = 1;
    internal_iter(a.r.binary->true, iter2, vars, vara - 1, not);
    vars[var] = 0;
    internal_iter(a.r.binary->false, iter2, vars, vara - 1, not);
  }
}

static void iter(robdd a, void (*iter2)(char*)){
  int var = a.i == table ? 5 : robdd_var(a.r.binary);
  printf("nvars = %d\n", var + 1);
  char *vars = malloc((var + 1) * sizeof(char));
  int i;
  for (i = 0; i <= var; i++){
    vars[i] = 2;
  }
  internal_iter(a, iter2, vars, var, 0);
}


static void show_graphviz_name(robdd a){
 if (a.i == table){
   printf("\"");
   table_show(a.r.table);
 }else{
   printf("\"%d_%d_%u\"", robdd_var(a.r.binary), a.r.binary->uid,
          robdd_refcount(a.r.binary));
 }
}

static void show_graphviz(robdd a){
  if (a.i == binary){
    show_graphviz_name(a);
    printf(" -> ");
    show_graphviz_name(a.r.binary->true);
    printf(";\n");
    show_graphviz_name(a);
    printf(" -> ");
    show_graphviz_name(a.r.binary->false);
    printf(";\n");

    show_graphviz(a.r.binary->true);
    show_graphviz(a.r.binary->false);
  }
}

static robdd tour(int x, int y, int lim){
  int ix, iy;
  int var = x * lim + y;
  robdd acc = make_true(var);
  for (ix = 0; ix < lim; ix ++){
    if (ix == x) continue;
    int ivar = ix * lim + y;
    robdd tmp = make_false(ivar);
    robdd acc2 = and(tmp, acc);
    release(acc);
    release(tmp);
    acc = acc2;
  }
  for (iy = 0; iy < lim; iy ++){
    if (iy == y) continue;
    int ivar = x * lim + iy;
    robdd tmp = make_false(ivar);
    robdd acc2 = and(tmp, acc);
    release(tmp);
    release(acc);
    acc = acc2;
  }
  return acc;
}

static robdd ntours(int n, int lim, int x, int y, robdd* cache){

  if (x == lim) return ntours(n, lim, 0, y + 1, cache);
  if (y == lim) return n == 0 ? true : false;
  if (n < 0) return false;

  int index = n + x * (1 + lim) + y * lim * (1 + lim);
  if (cache[index].r.binary != NULL){
    retain(cache[index]);
    return cache[index];
  }

  if (lim == n) printf("lim=%d, x=%d, y=%d\n", lim, x, y);

  robdd tour_posee = tour(x, y, lim);
  robdd tour_posee_cont = ntours(n - 1, lim, x + 1, y, cache);
  robdd tmp = and(tour_posee, tour_posee_cont);
  release(tour_posee);
  release(tour_posee_cont);

  int var = x * lim + y;
  robdd tour_non_posee_cont = ntours(n, lim, x + 1, y, cache);
  robdd tour_non_posee = make_false(var);
  robdd no = and(tour_non_posee, tour_non_posee_cont);
  release(tour_non_posee);
  release(tour_non_posee_cont);

  robdd out = or(no, tmp);
  release(no);
  release(tmp);

  retain(out);
  cache[index] = out;
  return out;
}

static robdd ntours_opt(int lim){
  int x, y;
  robdd *accs = calloc(sizeof(robdd), lim * 6);
  int * ligne = calloc(sizeof(int), lim * 2);
  for (x = 0; x < lim; x ++){
    for (y = 0; y < lim; y ++){
      int var = x * lim + y;
      ligne[y] = var;
    }
    accs[x] = nvartrue(ligne, lim, 1);
  }
  for (y = 0; y < lim; y ++){
    for (x = 0; x < lim; x ++){
      int var = x * lim + y;
      ligne[x] = var;
    }
    accs[y + lim] = nvartrue(ligne, lim, 1);
  }
  int i, j, n;
  for (j = -lim; j < lim; j ++){
    printf("diag1 %d\n", j);
    n = 0;
    for (i = 0; i < lim; i ++){
      x = i + j;
      y = i;
      if (x >= lim || x < 0) continue;
      if (y >= lim || y < 0) continue;
      int var = x * lim + y;
      ligne[n] = var;
      n++;
    }
    accs[j + lim * 3] = n == 0 ? true : maxnvartrue(ligne, n, 1);
    //printf("    count = %ld n=%d\n", count_positions(accs[j+lim*3], 1), n);
  }

  for (j = -lim; j < lim; j ++){
    printf("diag2 %d\n", j);
    n = 0;
    for (i = 0; i < lim; i ++){
      x = i + j;
      y = lim - 1 - i;
      if (x >= lim || x < 0) continue;
      if (y >= lim || y < 0) continue;
      int var = x * lim + y;
      ligne[n] = var;
      n++;
    }
    accs[j + lim * 5] = n == 0 ? true : maxnvartrue(ligne, n, 1);
    //printf("    count = %ld n=%d\n", count_positions(accs[j+lim*5], 1), n);
  }
  printf("general and\n");
  free(ligne);
  robdd out = multi_and(accs, lim * 6);
  //robdd out = and_tab(accs, lim * 6);
  for (x = 0; x < lim * 6; x ++){
    release(accs[x]);
  }
  free(accs);
  return out;
}

static int ntours_counter = 0;
#define LIM 8
static void show_tours(char *c){
  ntours_counter ++;
  int x, y;
  for (x = 0; x < LIM; x ++){
    for (y = 0; y < LIM; y ++){
      printf("%d", c[x + y * LIM]);
    }
    printf("\n");
  }
  printf("\n");
}

static void smalltest_show(char*c){
  int i;
  for (i = 0; i < 7; i++){
    printf("%c", '0'+c[i]);
  }
  printf("\n");
}
static void smalltest(){
  robdd r[7];
  r[0] = make(0, true, false);
  r[1] = make(1, true, false);
  r[2] = make(2, true, false);
  r[3] = make(3, true, false);
  r[4] = make(4, true, false);
  r[5] = make(5, true, false);
  r[6] = make(6, true, false);
  r[7] = make(7, true, false);

  robdd result = and_tab(r, 7);
  printf("\nord=%lu\n", count_positions(result, 1));
  iter(result, smalltest_show);
}

#ifndef ROBDD_EMBEDDED
int main(){
  true = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  false = robdd_of_table(0);


  /*  int tab[10] = {0, 1, 4, 2, 12, 14, 11, 13, 6, 2};
  robdd n = nvartrue(tab, 10, 1);
  release(n);
  return 0;*/
  /*
    int i;
    int nitems = (1 + LIM) * LIM * LIM;
    robdd *cache = calloc(nitems, sizeof(robdd));
    robdd  n3 = ntours(LIM, LIM, 0, 0, cache);
    for (i = 0; i < nitems; i++){
    if (cache[i].r.binary != NULL) release(cache[i]);
    }
    free(cache);
  */
  robdd n3 = ntours_opt(LIM);

  printf("count positions\n");
  printf("n=%ld\n", count_positions(n3, 1));

  /*
  printf("digraph{\n");
  show_graphviz(n3);
  printf("}\n");
  */
  /*
  iter(n3, show_tours);
  printf("ntours = %d\n", ntours_counter);
*/
  release(n3);


  printf("global_uid=%d\n", global_uid);

  return 0;
}

#endif /* ROBDD_EMBEDDED */
