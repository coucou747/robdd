/*
  Un robdd est une valeur étiquetée contenant une table de vérité uint64_t
  pour les variables 0 à 5 ou un pointeur vers un nœud binaire partagé.
  Les nœuds portent variable, identifiant, branches et compteur de références ;
  les indices décroissent vers les feuilles. Les références binaires ont un
  indicateur de négation, les tables sont inversées bit à bit. make normalise
  la branche false et partage les nœuds par hachage : les nœuds eux-mêmes
  forment les chaînes de collisions. AND utilise des caches temporaires ;
  NOMALLOC active une liste de nœuds réutilisables.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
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
  int not;
};

struct robdd_s {
  int nref;
  int var;
  int uid;
  struct robdd_i true;
  struct robdd_i false;
  struct robdd_s *next;
};

#ifdef NOMALLOC
union robdd_s_list{
  struct robdd_s robdd;
  union robdd_s_list *next;
};
static union robdd_s_list *free_robdds = NULL;
static inline struct robdd_s * malloc_robdd_s(){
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

static inline void free_robdd_s(struct robdd_s *p){
  union robdd_s_list *a = (union robdd_s_list *)p;
  a->next = free_robdds;
  free_robdds = a;
}

#else

static inline void free_robdd_s(struct robdd_s *p){
  free(p);
}
static inline struct robdd_s * malloc_robdd_s(){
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

static inline int robdd_eq(robdd a, robdd b){
  return a.i == b.i &&
    (
     (a.i == table && b.r.table == a.r.table) ||
     (a.i == binary && b.r.binary->uid == a.r.binary->uid)
     );
}

static inline void retain(robdd a){
  if (a.i == binary) a.r.binary->nref ++;
}

static struct robdd_s ** tab_hash_make = NULL;

#define LENHASH 95563

/* Mélange chaque composante séparément : une branche nulle ne doit pas
   rendre le hachage indépendant de l'autre branche. */
static uint64_t hash_mix64(uint64_t x){
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_(uint64_t a, uint64_t b, int c){
  uint64_t y = hash_mix64(b);
  return hash_mix64(a) ^ ((y << 1) | (y >> 63)) ^ hash_mix64((uint64_t)(unsigned int)c);
}

static inline void remInCache(robdd t){
  uint64_t hasht = t.r.binary->true.i == table ?
        t.r.binary->true.r.table : t.r.binary->true.r.binary->uid;
  uint64_t hashf = t.r.binary->false.i == table ?
        t.r.binary->false.r.table : t.r.binary->false.r.binary->uid;
  int var = t.r.binary->var;
  uint64_t hash = hash_(hasht, hashf, var);
  int index = hash % LENHASH;
  int uidt = t.r.binary->uid;
  struct robdd_s *cache = tab_hash_make[index];
  struct robdd_s *prev = NULL;
  while(cache != NULL){
    if (cache->uid == uidt){
      if (prev == NULL){
        tab_hash_make[index] = cache->next;
      }else{
        prev->next = cache->next;
      }
      return;
    }
    prev = cache;
    cache = cache->next;
  }
}

static inline int findInCache(struct robdd_s** cache, robdd t, robdd f, int var){

  assert(f.not == 0);
  assert(f.i == table || !f.not);

  if (tab_hash_make == NULL){
    tab_hash_make = calloc(LENHASH, sizeof(struct robdd_s **));
  }
  uint64_t hasht = t.i == table ? t.r.table : t.r.binary->uid;
  uint64_t hashf = f.i == table ? f.r.table : f.r.binary->uid;

  uint64_t tnot = t.i == table ? 0 : t.not;
  uint64_t hash = hash_(hasht, hashf, var);
  int index = hash % LENHASH;
  //printf("index=%d\n", index);
  cache[0] = tab_hash_make[index];
  struct robdd_s *cache2 = cache[0];
  while(cache2 != NULL){
    robdd c;
    c.i = binary;
    c.r.binary = cache2;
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
        cache[0] = cache2;
        return 1;
      }
    }
    cache[0] = cache2;
    cache2 = cache[0]->next;
  }
  if (cache[0] == NULL){
    cache[0] =  malloc_robdd_s();
    tab_hash_make[index] = cache[0];
    cache[0]->next = NULL;
  }else{
    cache[0]->next =  malloc_robdd_s();
    cache[0] = cache[0]->next;
    cache[0]->next = NULL;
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
    #ifndef NOCACHE
    if (findInCache(&out.r.binary, t, f, var)){
      out.i = binary;
      retain(out);
      assert(out.r.binary->var == var);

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
    return out;
  }
}

static inline void release(robdd a){
  if (a.i == binary){
    a.r.binary->nref --;
    if (a.r.binary->nref == 0){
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
#define LENCACHEAND 27751
#endif

static struct list3 **and_binary_table, **and_binary_binary;

static inline int findInCacheAnd(robdd **out, uint64_t a, uint64_t b, struct list3 **cache){
  if (cache == and_binary_binary && a > b) return findInCacheAnd(out, b, a, cache);
  int hash = hash_(a, b, 1) % LENCACHEAND;
  struct list3 *li = cache[hash];
  struct list3 *prev = NULL;
  while (li != NULL){
    if (li->a == a && li->b == b){
      (*out) = &li->c;
      return 1;
    }
    prev = li;
    li = li->next;
  }
  li = prev;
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


static inline uint64_t id(robdd a){
  if (a.i == binary){
    uint64_t t = a.r.binary->uid;
    return (t << 1L) | a.not;
  }else
    return a.r.table;
}

static inline robdd and_(robdd a, robdd b){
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
      (*out) = make(a.r.binary->var, t, f);
      retain(*out);
      release(t);
      release(f);
      return (*out);
    }else{

      if (a.r.binary->uid == b.r.binary->uid){
        if ( a.not == b.not ){
          retain(a);
          return a;
        }else{
          return false;
        }
      }

      if (a.r.binary->var == b.r.binary->var){

        robdd *out = NULL;
        if (findInCacheAnd( &out,
                            id(a),
                            id(b),
                            and_binary_binary)){
          retain(*out);

          assert(out->i == table || out->r.binary->var <= a.r.binary->var);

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
        release(t);
        release(f);
        retain(*out);
        return (*out);
      }else if (a.r.binary->var > b.r.binary->var){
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
        (*out) = make(a.r.binary->var, t, f);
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
  //and_create_caches();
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

  robdd out = and_tab_(tab, n, &ntorelease, torelease);
  for (i = 0; i < ntorelease; i++){
    release(torelease[i]);
  }
  free(torelease);
  //and_remove_caches();
  return out;
}

static robdd multi_and_(robdd *tab, int n, uint64_t table0){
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
      if (tab[i].r.binary->var > maxvar){
        nmaxvar = 1;
        lastIndice = i;
        maxvar = tab[i].r.binary->var;
      }else if (tab[i].r.binary->var == maxvar){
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
    // ça stack overflow, je sais pas pourquoi mais ça avait l'air plus rapide de pas grand chose
    /*
    robdd finalAnd = tab[lastIndice];
    tab[lastIndice] = tab[0];
    robdd m = multi_and_(tab + 1, n - 1, table0);
    robdd out = and_(finalAnd, m);
    release(m);
    return out;
    */
  }
  robdd *t, *f;
  int nt = 0, nf = 0;
  t = malloc(sizeof(robdd) * 2 * n);
  f = t + n;
  for (i = 0; i < n; i ++){
    if (tab[i].i == binary){
      if (tab[i].r.binary->var == maxvar){
        t[nt] = tab[i].r.binary->false;
        f[nf] = tab[i].r.binary->true;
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
  robdd out = multi_and_(tab, n, true.r.table);
  and_remove_caches();
  return out;
}

static inline robdd not(robdd a){
  robdd out;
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

#define LENCACHECOUNT 17659

struct cache_count {
  int id;
  uint64_t yes, no;
  struct cache_count *next;
};

static uint64_t count_positions_(robdd a, int countTrue, struct cache_count *cache0){
  if (a.i == table){
    uint64_t i = a.r.table;
    uint64_t sol = 0;
    while (i != 0){
      sol += (i & 1L) == countTrue;
      i = i >> 1;
    }
    return sol;
  }else{
    struct cache_count *cache = cache0 + ( a.r.binary->uid % LENCACHECOUNT);
    struct cache_count *ex = cache;
    uint64_t *result;
    while(cache != NULL){
      if (cache->id == a.r.binary->uid){
        if (!a.not){
          if (cache->yes == 0){
            ex = cache;
            result = &ex->yes;
            break;
          }else{
            return cache->yes;
          }
        }else{
          if (cache->no == 0){
            ex = cache;
            result = &ex->no;
            break;
          }else{
            return cache->no;
          }
        }
      }
      ex = cache;
      cache = cache->next;
    }
    if (cache == NULL){
      ex->next = malloc(sizeof(struct cache_count));
      ex->next->id = a.r.binary->uid;
      ex->next->no = 0;
      ex->next->yes = 0;
      ex->next->next = NULL;
      if (a.not){
        result = &ex->next->no;
      }else{
        result = &ex->next->yes;
      }
    }
    if (a.not) {
      countTrue = !countTrue;
    }
    uint64_t t = count_positions_(a.r.binary->true, countTrue, cache0);
    uint64_t f = count_positions_(a.r.binary->false, countTrue, cache0);
    int vt = a.r.binary->true.i == table ? 5 : a.r.binary->true.r.binary->var;
    int vf = a.r.binary->false.i == table ? 5 : a.r.binary->false.r.binary->var;
    t = t << (a.r.binary->var - vt - 1);
    f = f << (a.r.binary->var - vf - 1);
    assert(a.r.binary->var > vt && a.r.binary->var > vf);
    result[0] = t + f;
    return result[0];
  }
}

static uint64_t count_positions(robdd a){
  struct cache_count *cache0 = calloc(LENCACHECOUNT, sizeof(struct cache_count));
  uint64_t out = count_positions_(a, 1, cache0);
  int i;
  for (i = 0; i < LENCACHECOUNT; i++){
    struct cache_count* c = cache0 + i;
    if (c != NULL) c = c->next;
    while (c != NULL){
      struct cache_count* c2 = c->next;
      free(c);
      c = c2;
    }
  }
  free(cache0);
  return out;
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
   printf("\"v%d_n%d_r%d\"", a.r.binary->var, a.r.binary->uid, a.r.binary->nref);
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
    //printf("    count = %ld n=%d\n", count_positions(accs[j+lim*3]), n);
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
    //printf("    count = %ld n=%d\n", count_positions(accs[j+lim*5]), n);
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
#define LIM 7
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
  printf("\nord=%lu\n", count_positions(result));
  iter(result, smalltest_show);
}

static int** allocboard(int n, int dec, int maxdec){
  int** vars = malloc(n * sizeof(int *));
  int x;
  int y;
  for (x = 0; x < n; x ++){
    vars[x] = malloc(n * sizeof(int));
    for (y = 0; y < n ; y++){
      vars[x][y] = (x + y * n) * maxdec + dec;
    }
  }
  return vars;
}

static int reversi_size;
static int** free_cases_1;
static int** white_cases_1;
//int** free_cases_2;
//int** white_cases_2;

static void show_reversi(char *data){
  char * reversi = calloc(reversi_size * reversi_size, 1);
  int x, y, i;
  for (y = 0; y < reversi_size; y++){
    for (x = 0; x < reversi_size; x++){
      printf("%2d |", white_cases_1[x][y]);
    }
    printf("\n");
  }
  printf("--\n");
  for (y = 0; y < reversi_size; y++){
    for (x = 0; x < reversi_size; x++){
      printf("%2d |", free_cases_1[x][y]);
    }
    printf("\n");
  }


  for (x = 0; x < reversi_size; x++){
    for (y = 0; y < reversi_size; y++){
      reversi[x * reversi_size + y] = '?';
    }
  }

  for (i = 0; i < reversi_size * reversi_size * 2; i++){
    for (x = 0; x < reversi_size; x++){
      for (y = 0; y < reversi_size; y++){
        if (i == free_cases_1[x][y]){
          if (data[i]){
            reversi[x * reversi_size + y] = ' ';
          }
        }else if (i == white_cases_1[x][y]){
          reversi[x * reversi_size + y] = data[i] ? '0' : 'X';
        }
      }
    }
  }
  for (x = 0; x < reversi_size; x++){
    printf("|");
    for (y = 0; y < reversi_size; y++){
      printf("%c", reversi[x * reversi_size + y]);
    }
    printf("\n");
  }
  printf("\n-------\n");
}

static void reversi(int n){
  int nb = 2;
  reversi_size = n;
  free_cases_1 = allocboard(n, 0, nb);
  white_cases_1 = allocboard(n, 1, nb);
  //free_cases_2 = allocboard(n, 2, nb);
  //white_cases_2 = allocboard(n, 3, nb);
  int i, j;
  int sizeofinit_position_tmp = n * n * 2;
  robdd* init_position_tmp = malloc(sizeofinit_position_tmp * sizeof(robdd));
  int index = 0;
  for (i = 0; i < n; i++){
    for (j = 0; j < n; j++){
      int color = (i + j) % 2;
      int free = i >= n / 2 && i <= n / 2 + 1 &&
        j >= n / 2 && j <= n / 2 + 1 ;
      free = 1;
      color = 0;
      if (free){
        init_position_tmp[index ++] = make_true(free_cases_1[i][j]);
        init_position_tmp[index ++] = make_false(white_cases_1[i][j]);
      }else if (color){
        init_position_tmp[index ++] = make_false(free_cases_1[i][j]);
        init_position_tmp[index ++] = make_false(white_cases_1[i][j]);
      }else{
        init_position_tmp[index ++] = make_false(free_cases_1[i][j]);
        init_position_tmp[index ++] = make_true(white_cases_1[i][j]);
      }
    }
  }
  //robdd init_position = and_tab(init_position_tmp, index); // SEGFAULT
  robdd init_position = multi_and(init_position_tmp, index);
  iter(init_position, show_reversi);

  printf("digraph{\n");
  show_graphviz(init_position);
  printf("}\n");

  printf("count positions\n");
  printf("n=%ld\n", count_positions(init_position));

}

#ifndef ROBDD_EMBEDDED
int main(){
  true = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  false = robdd_of_table(0);

  reversi(2);
  return 0;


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
  printf("n=%ld\n", count_positions(n3));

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
