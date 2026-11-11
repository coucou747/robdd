/*
  Un robdd est une valeur étiquetée contenant une table de vérité uint64_t
  pour les variables 0 à 5 ou un pointeur vers un nœud binaire partagé.
  Chaque nœud porte variable, identifiant, branches et compteur de références ;
  les indices décroissent vers les feuilles. Un indicateur `not` sur les
  références binaires permet la négation ; les tables sont inversées bit à bit.
  make utilise une table de hachage, AND des caches temporaires ; NOMALLOC
  active une liste de nœuds réutilisables.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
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
  enum implem i;
  int not : 1;
};

struct robdd_s {
  int nref;
  int var;
  int uid;
  struct robdd_i true;
  struct robdd_i false;
};

#ifdef NOMALLOC
union robdd_s_list{
  struct robdd_s robdd;
  union robdd_s_list *next;
};
static union robdd_s_list *free_robdds = NULL;
static struct robdd_s * malloc_robdd_s(){
  if (free_robdds == NULL){
    int n = 10000, i;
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
  out.r.table = t;
  out.i = table;
  out.not = 0;
  return out;
}

static inline void retain(robdd a){
  if (a.i == binary) a.r.binary->nref ++;
}

struct list {
  robdd r;
  struct list *next;
};

static struct list ** tab_hash_make = NULL;

#define LENHASH 100000

/* Les composantes sont mélangées séparément : notamment, les couples (a,a)
   ne doivent pas tous aboutir dans le même compartiment. */
static uint64_t hash_mix67(uint64_t x){
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair67(uint64_t a, uint64_t b){
  uint64_t y = hash_mix67(b);
  return hash_mix67(a) ^ ((y << 1) | (y >> 63));
}

static uint64_t hash_node67(uint64_t a, uint64_t b, int var,
                            int a_binary, int b_binary, int a_not){
  uint64_t tags = ((uint64_t)(unsigned int)var << 3) |
                  ((uint64_t)!!a_binary << 2) | ((uint64_t)!!b_binary << 1) | !!a_not;
  return hash_pair67(a, b) ^ hash_mix67(tags);
}

static inline void remInCache(robdd t){

  uint64_t hasht = t.r.binary->true.i == table ?
        t.r.binary->true.r.table : t.r.binary->true.r.binary->uid;
  uint64_t hashf = t.r.binary->false.i == table ?
        t.r.binary->false.r.table : t.r.binary->false.r.binary->uid;
  int var = t.r.binary->var;
  uint64_t hash = hash_node67(hasht, hashf, var,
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
  //assert(0);
}

static inline int findInCache(robdd *out, struct list** cache, robdd t, robdd f, int var){
  if (tab_hash_make == NULL){
    tab_hash_make = calloc(LENHASH, sizeof(struct list **));
  }
  uint64_t hasht = t.i == table ? t.r.table : t.r.binary->uid;
  uint64_t hashf = f.i == table ? f.r.table : f.r.binary->uid;

  uint64_t tnot = t.i == table ? 0 : t.not;

  uint64_t hash = hash_node67(hasht, hashf, var, t.i == binary, f.i == binary, tnot != 0);
  int index = hash % LENHASH;
  //printf("index=%d\n", index);
  (*cache) = tab_hash_make[index];
  struct list *cache2 = *cache;
  while(cache2 != NULL){
    robdd c = cache2->r;
    if (c.r.binary == NULL){
      return 0;
    }
    //printf("c.uid=%d\n", c.r.binary->uid);
    if (c.r.binary->var == var){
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
    assert (f.i == table || f.r.binary->var < var);
    assert (t.i == table || t.r.binary->var < var);

    if (t.i == table && f.i == table && t.r.table == f.r.table) {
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
    if (f.i == binary && f.not){
      f = not(f);
      t = not(t);
      not_ = 1;
    }else{
      not_ = 0;
    }

    robdd out;
    #ifndef NOCACHE
    struct list *cache = NULL;
    if (findInCache(&out, &cache, t, f, var)){
      retain(out);
      out.not = not_;
      return out;
    }
    #endif
    out.r.binary = malloc_robdd_s(); //malloc(sizeof(struct robdd_s));
    out.i = binary;
    out.r.binary->var = var;
    out.r.binary->uid = global_uid;
    out.r.binary->nref = 1;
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
    a.r.binary->nref --;
    if (a.r.binary->nref == 0){
      #ifndef NOCACHE
      remInCache(a);
      #endif
      release(a.r.binary->true);
      release(a.r.binary->false);
      free_robdd_s(a.r.binary);
      //free(a.r.binary);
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
#define LENCACHEAND 1000
#endif

static struct list3 **and_binary_table, **and_binary_binary;

static unsigned long long profile_and67, profile_cache_hit67, profile_cache_miss67;
static time_t profile_last67;
static int profile_on67 = -1;
static void profile_tick67(int hit) {
  if (profile_on67 < 0) profile_on67 = getenv("ROBDD_PROFILE") != NULL;
  if (!profile_on67) return;
  if (hit >= 0) {
    if (hit) profile_cache_hit67++;
    else profile_cache_miss67++;
  }
  profile_and67++;
  if ((profile_and67 & 0x3ffff) == 0) {
    time_t now = time(NULL);
    if (now - profile_last67 >= 5) {
      fprintf(stderr, "ROBDD_PROFILE C67 and=%llu cache_hit=%llu cache_miss=%llu uid=%llu\n",
              profile_and67, profile_cache_hit67, profile_cache_miss67,
              (unsigned long long)global_uid);
      fflush(stderr);
      profile_last67 = now;
    }
  }
}

static inline int findInCacheAnd(robdd **out, uint64_t a, uint64_t b, struct list3 **cache){
  if (cache == and_binary_binary && a > b) return findInCacheAnd(out, b, a, cache);
  int hash = hash_pair67(a, b) % LENCACHEAND;
  struct list3 *li = cache[hash];
  struct list3 *prev = NULL;
  while (li != NULL){
    if (li->a == a && li->b == b){
      profile_tick67(1);
      (*out) = &li->c;
      return 1;
    }
    prev = li;
    li = li->next;
  }
  li = prev;
  profile_tick67(0);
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


static uint64_t and_key(robdd a) {
  return ((uint64_t)a.r.binary->uid << 1) | !!a.not;
}

static inline robdd and_(robdd a, robdd b){
  profile_tick67(-1);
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
      //if (b.r.table == true.r.table) return not(a);

      robdd *out = NULL;
      if (findInCacheAnd( &out, and_key(a), b.r.table, and_binary_table)){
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
      (*out) = make(a.r.binary->var, t, f);
      retain(*out);
      release(t);
      release(f);
      return (*out);
    }else{
      if (a.r.binary->var == b.r.binary->var){
        robdd *out = NULL;
        if (findInCacheAnd( &out, and_key(a), and_key(b), and_binary_binary)){
          retain(*out);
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
        (*out) = make(a.r.binary->var, t, f);
        retain(*out);
        release(t);
        release(f);
        return (*out);
      }else if (a.r.binary->var > b.r.binary->var){
        robdd *out = NULL;
        if (findInCacheAnd( &out, and_key(a), and_key(b), and_binary_binary)){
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
        (*out) = make(a.r.binary->var, t, f);
        retain(*out);
        release(t);
        release(f);
        return (*out);
      }else{
        return and_(b, a);
      }
    }
  }
}

static void and_create_caches(){
  if (and_binary_binary == NULL){
    and_binary_binary = calloc(LENCACHEAND, sizeof(*and_binary_binary));
  }
  if (and_binary_table == NULL){
    and_binary_table = calloc(LENCACHEAND, sizeof(*and_binary_table));
  }
}

static void and_remove_caches(){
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

    if (and_binary_table[i] != NULL){
      struct list3 *p, *n;
      p = and_binary_table[i];
      n = p->next;
      while (p != NULL){
        release(p->c);
        free(p);
        p = n;
        if (n != NULL) n = n->next;
      }
      and_binary_table[i] = NULL;
    }
  }
  //free(and_binary_binary);
  //and_binary_binary = NULL;
  //free(and_binary_table);
  //and_binary_table = NULL;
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

static robdd and_tab_(robdd *tab, int n){
  if (n == 0) return true;
  if (n == 1) { retain(tab[0]); return tab[0]; }
  if (n == 2) return and_(tab[0], tab[1]);
  robdd a = and_tab_(tab, n / 2);
  robdd b = and_tab_(tab + n / 2, n - n / 2);
  robdd out = and_(a, b);
  release(a);
  release(b);
  return out;
}

static robdd and_tab(robdd *tab, int n){
  and_create_caches();


  int i, j;
  robdd tmp;
  for (i = 0; i < n; i ++){
    for (j = i + 1; j < n; j ++){
      if (
          (tab[i].i == table && tab[j].i == binary) ||
          (tab[i].i == binary && tab[j].i == binary &&
           tab[i].r.binary->var < tab[j].r.binary->var
           )
        ){
        tmp = tab[i];
        tab[i] = tab[j];
        tab[j] = tmp;
      }
    }
  }

  robdd out = and_tab_(tab, n);
  and_remove_caches();
  return out;
}

static inline robdd not(robdd a){
  if (a.i == table){
    a.r.table = table_not(a.r.table);
  }else{
    a.not = !a.not;
  }
  return a;
}

static robdd or(robdd a, robdd b){
  return not(and(not(a), not(b)));
}

static uint64_t count_positions(robdd a, int countTrue){
  if (a.i == table){
    return countTrue ? __builtin_popcountll(a.r.table) : 64 - __builtin_popcountll(a.r.table);
  }else{
    if (a.not) countTrue = !countTrue;
    uint64_t t = count_positions(a.r.binary->true, countTrue);
    uint64_t f = count_positions(a.r.binary->false, countTrue);
    int vt = a.r.binary->true.i == table ? 5 : a.r.binary->true.r.binary->var;
    int vf = a.r.binary->false.i == table ? 5 : a.r.binary->false.r.binary->var;
    t = t << (a.r.binary->var - vt - 1);
    f = f << (a.r.binary->var - vf - 1);
    assert(a.r.binary->var > vt && a.r.binary->var > vf);
    return t + f;
  }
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
  int vara = a.i == table ? 5 : a.r.binary->var;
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
  int var = a.i == table ? 5 : a.r.binary->var;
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
   printf("\"%d_%d_%d\"", a.r.binary->var, a.r.binary->uid, a.r.binary->nref);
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
  robdd *accs = malloc(sizeof(robdd) * lim);
  for (x = 0; x < lim; x ++){
    robdd acc_col = false;
    for (y = 0; y < lim; y ++){
      robdd acc2 = tour(x, y, lim);
      robdd tmp = or(acc_col, acc2);
      release(acc2);
      release(acc_col);
      acc_col = tmp;
    }
    accs[x] = acc_col;
  }
  robdd out = and_tab(accs, lim);
  for (x = 0; x < lim; x ++){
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
  for (i = 0; i < 8; i++){
    printf("%c", '0'+c[i]);
  }
  printf("\n");
}
static void smalltest(){
  robdd r0, r1, r2, r3, r4, r5, r7;
  true = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  false = robdd_of_table(0);

  r0 = make(0, true, false);
  r1 = make(1, true, false);
  r2 = make(2, true, false);
  r3 = make(3, true, false);
  r4 = make(4, true, false);
  r5 = make(5, true, false);
  r7 = make(7, true, false);

  robdd result = or(
                            and(
                                and(r0, r3),
                                and(and(r2, r4), not(r1))),
                            and(
                                and(r1, r3),
                                and(and(r2, r4), not(r0)))
                            );
  //table_show(result->r.table);
  result = and(r7, result);
  printf("\nord=%lu\n", count_positions(result, 1));
  iter(result, smalltest_show);
}

#ifndef ROBDD_EMBEDDED
int main(){
  true = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  false = robdd_of_table(0);

  int i;
  int nitems = (1 + LIM) * LIM * LIM;
  /*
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

  /*iter(n3, show_tours);
  printf("ntours = %d\n", ntours_counter);
  */

  release(n3);
  return 0;
}

#endif /* ROBDD_EMBEDDED */
