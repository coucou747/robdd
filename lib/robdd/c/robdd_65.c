/*
  Un robdd alloué contient un compteur de références et une union étiquetée :
  soit une table de vérité sur les six variables 0 à 5 dans un uint64_t,
  soit un nœud (variable, identifiant, pointeurs true et false). Les variables
  des descendants ont un indice inférieur. make réduit les branches égales et
  partage les nœuds binaires par une table unique sans référence propriétaire.
  NAND sert à construire NOT, AND et OR.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
#include <assert.h>

static uint64_t table_false = 0;
static uint64_t table_true = -1;

static void table_show(uint64_t a){
  uint64_t n = 1L << 63;
  int i;
  for (i = 0; i < 64; i++){
    printf("%d", (a & n) ? 1 : 0);
    n = n >> 1;
  }
}

static uint64_t table_truevar(char v){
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

static uint64_t table_nand(uint64_t a, uint64_t b){
  return ~ (a & b);
}
static uint64_t table_and(uint64_t a, uint64_t b){
  return a & b;
}
static uint64_t table_or(uint64_t a, uint64_t b){
  return a | b;
}
static uint64_t table_not(uint64_t a){
  return ~ a;
}

struct robdd;
struct robdd_s;
union robdd_content;

enum implem { binary, table };

struct robdd_s {
  int var;
  int uid;
  struct robdd *true;
  struct robdd *false;
  struct robdd *cache_next;
};

union robdd_content {
  uint64_t table;
  struct robdd_s binary;
};

struct robdd {
  int nref;
  union robdd_content r;
  enum implem i;
};


static int global_uid = 0;

static struct robdd *t, *f;

static struct robdd *robdd_of_table(uint64_t t){
  // TODO pipe
  struct robdd *out = malloc(sizeof(struct robdd));
  if (out == NULL) return NULL;
  out->r.table = t;
  out->i = table;
  out->nref = 1;
  return out;
}

static void retain(struct robdd *a){
  a->nref ++;
}

/* Le cache ne possède pas les nœuds. Un nœud reste présent tant qu'au moins
   une racine ou un parent le référence, et il est retiré avant sa libération.
   Les feuilles tables sont comparées par valeur, les nœuds par identité. */
#define CACHE_SIZE_65 65537
static struct robdd *node_cache[CACHE_SIZE_65];

static int same_child(const struct robdd *a, const struct robdd *b) {
  return a == b || (a->i == table && b->i == table && a->r.table == b->r.table);
}

static uint64_t hash_mix65(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t child_hash(const struct robdd *a) {
  uint64_t x = a->i == table ? a->r.table : (uint64_t)(uintptr_t)a;
  if (a->i == binary) x ^= UINT64_C(0xd6e8feb86659fd93);
  return hash_mix65(x);
}

static size_t node_hash(int var, const struct robdd *yes, const struct robdd *no) {
  uint64_t y = child_hash(no);
  uint64_t h = child_hash(yes) ^ ((y << 1) | (y >> 63));
  h ^= hash_mix65((uint64_t)(unsigned int)var);
  return (size_t)(h % CACHE_SIZE_65);
}

static void remove_from_cache(struct robdd *a) {
  size_t h = node_hash(a->r.binary.var, a->r.binary.true, a->r.binary.false);
  struct robdd **slot = &node_cache[h];
  while (*slot && *slot != a) slot = &(*slot)->r.binary.cache_next;
  assert (*slot == a);
  *slot = a->r.binary.cache_next;
}

static struct robdd *make(int var, struct robdd *t, struct robdd *f){
  if (t == NULL || f == NULL) return NULL;
  if (same_child(t, f)) { retain(t); return t; }
  if (var < 6){
    assert (t->i == table && f->i == table);
    int n = 1 << var;
    uint64_t masque = ((1L << n)- 1);
    uint64_t i_t = t->r.table & masque;
    uint64_t i_f = f->r.table & masque;
    uint64_t i = (i_t << n) | i_f;
    while (n < 32){
      n = n << 1;
      i = (i << n) | i;
    }
    return robdd_of_table(i);
  }else{
    assert (f->i == table || f->r.binary.var < var);
    assert (t->i == table || t->r.binary.var < var);

    size_t h = node_hash(var, t, f);
    struct robdd *out;
    for (out = node_cache[h]; out != NULL; out = out->r.binary.cache_next) {
      if (out->r.binary.var == var && same_child(out->r.binary.true, t) &&
          same_child(out->r.binary.false, f)) {
        retain(out);
        return out;
      }
    }
    out = malloc(sizeof(struct robdd));
    if (out == NULL) return NULL;
    out->i = binary;
    out->r.binary.var = var;
    out->r.binary.uid = global_uid;
    out->nref = 1;
    out->r.binary.true = t;
    out->r.binary.false = f;
    out->r.binary.cache_next = node_cache[h];

    retain(f);
    retain(t);
    node_cache[h] = out;
    global_uid ++;
    return out;
  }
}

static void release(struct robdd *a){
  a->nref --;
  if (a->i == binary){
    if (a->nref == 0){
      remove_from_cache(a);
      release(a->r.binary.true);
      release(a->r.binary.false);
      free(a);
    }
  }else{
    if (a == t || a == f) return;
    // TODO pipe insertion
    if (a->nref == 0) free(a);
  }
}

static struct robdd *make_true(int var){
  return make(var, t, f);
}

static struct robdd *make_false(int var){
  return make(var, f, t);
}

static struct robdd *nand(struct robdd *a, struct robdd *b){
  struct robdd *yes, *no, *out;
  if (a == NULL || b == NULL) return NULL;
  if (a->i == table && b->i == table)
    return robdd_of_table(table_nand(a->r.table, b->r.table));
  if (a->i == table || (b->i == binary && b->r.binary.var > a->r.binary.var))
    return nand(b, a);
  if (b->i == binary && a->r.binary.var == b->r.binary.var) {
    yes = nand(a->r.binary.true, b->r.binary.true);
    if (yes == NULL) return NULL;
    no = nand(a->r.binary.false, b->r.binary.false);
  } else {
    yes = nand(a->r.binary.true, b);
    if (yes == NULL) return NULL;
    no = nand(a->r.binary.false, b);
  }
  if (no == NULL) { release(yes); return NULL; }
  out = make(a->r.binary.var, yes, no);
  release(yes);
  release(no);
  return out;
}

static struct robdd *not(struct robdd *a){
  return nand(a, a);
}

static struct robdd *and(struct robdd *a, struct robdd *b){
  struct robdd *tmp = nand(a, b);
  if (tmp == NULL) return NULL;
  struct robdd *out = not(tmp);
  release(tmp);
  return out;
}

static struct robdd *or(struct robdd *a, struct robdd *b){
  struct robdd *tmp1 = not(a);
  if (tmp1 == NULL) return NULL;
  struct robdd *tmp2 = not(b);
  if (tmp2 == NULL) { release(tmp1); return NULL; }
  struct robdd *out = nand(tmp1, tmp2);
  release(tmp1);
  release(tmp2);
  return out;
}

static uint64_t count_positions(struct robdd *a){
  if (a->i == table){
    return __builtin_popcountll(a->r.table);
  }else{
    uint64_t t = count_positions(a->r.binary.true);
    uint64_t f = count_positions(a->r.binary.false);
    int vt = a->r.binary.true->i == table ? 5 : a->r.binary.true->r.binary.var;
    int vf = a->r.binary.false->i == table ? 5 : a->r.binary.false->r.binary.var;
    t = t << (a->r.binary.var - vt - 1);
    f = f << (a->r.binary.var - vf - 1);
    assert(a->r.binary.var > vt && a->r.binary.var > vf);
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

static void internal_iter(struct robdd *a, void (*iter2)(char*), char *vars, int var){
  int vara = a->i == table ? 5 : a->r.binary.var;
  if (vara != var){
    vars[var] = 0;
    internal_iter(a, iter2, vars, var - 1);
    vars[var] = 1;
    internal_iter(a, iter2, vars, var - 1);
  }else if (a->i == table){
    internal_iter_table(a->r.table, 32, 5, iter2, vars);
  }else{
    vars[var] = 1;
    internal_iter(a->r.binary.true, iter2, vars, vara - 1);
    vars[var] = 0;
    internal_iter(a->r.binary.false, iter2, vars, vara - 1);
  }
}

static void iter(struct robdd *a, void (*iter2)(char*)){
  int var = a->i == table ? 5 : a->r.binary.var;
  printf("nvars = %d\n", var + 1);
  char *vars = malloc((var + 1) * sizeof(char));
  int i;
  for (i = 0; i <= var; i++){
    vars[i] = 2;
  }
  internal_iter(a, iter2, vars, var);
}


static void show_graphviz_name(struct robdd *a){
 if (a->i == table){
   printf("\"");
   table_show(a->r.table);
   printf("_%d\"", a->nref);
 }else{
   printf("\"%d_%d_%d\"", a->r.binary.var, a->r.binary.uid, a->nref);
 }
}

static void show_graphviz(struct robdd *a){
  if (a->i == binary){
    show_graphviz_name(a);
    printf(" -> ");
    show_graphviz_name(a->r.binary.true);
    printf(";\n");
    show_graphviz_name(a);
    printf(" -> ");
    show_graphviz_name(a->r.binary.false);
    printf(";\n");

    show_graphviz(a->r.binary.true);
    show_graphviz(a->r.binary.false);
  }
}

static struct robdd* tour(int x, int y, int lim){
  int ix, iy;
  int var = x * lim + y;
  struct robdd* acc = make_true(var);
  for (ix = 0; ix < lim; ix ++){
    if (ix == x) continue;
    int ivar = ix * lim + y;
    struct robdd *tmp = make_false(ivar);
    struct robdd *acc2 = and(tmp, acc);
    release(acc);
    release(tmp);
    acc = acc2;
  }
  for (iy = 0; iy < lim; iy ++){
    if (iy == y) continue;
    int ivar = x * lim + iy;
    struct robdd *tmp = make_false(ivar);
    struct robdd *acc2 = and(tmp, acc);
    release(tmp);
    release(acc);
    acc = acc2;
  }
  return acc;
}


static struct robdd *ntours(int n, int lim, int x, int y, struct robdd** cache){
  if (cache == NULL){
    cache = calloc((1 + lim) * lim * lim, sizeof(struct robdd*));
  }

  if (x == lim) return ntours(n, lim, 0, y + 1, cache);
  if (y == lim) return n == 0 ? t : f;
  if (n < 0) return f;


  int index = n + x * (1 + lim) + y * lim * (1 + lim);
  if (cache[index] != NULL) return cache[index];

  struct robdd *tour_posee = tour(x, y, lim);
  struct robdd *tour_posee_cont = ntours(n - 1, lim, x + 1, y, cache);
  struct robdd *tmp = and(tour_posee, tour_posee_cont);
  release(tour_posee);
  release(tour_posee_cont);

  int var = x * lim + y;
  struct robdd *tour_non_posee_cont = ntours(n, lim, x + 1, y, cache);
  struct robdd* tour_non_posee = make_false(var);
  struct robdd* no = and(tour_non_posee, tour_non_posee_cont);
  release(tour_non_posee);
  release(tour_non_posee_cont);


  struct robdd *out = or(no, tmp);
  release(no);
  release(tmp);

  retain(out);
  cache[index] = out;
  return out;
}

#define LIM 8
static void show_tours(char *c){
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
  struct robdd *r0, *r1, *r2, *r3, *r4, *r5, *r7;
  t = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  f = robdd_of_table(0);

  r0 = make(0, t, f);
  r1 = make(1, t, f);
  r2 = make(2, t, f);
  r3 = make(3, t, f);
  r4 = make(4, t, f);
  r5 = make(5, t, f);
  r7 = make(7, t, f);

  struct robdd *result = or(
                            and(
                                and(r0, r3),
                                and(and(r2, r4), not(r1))),
                            and(
                                and(r1, r3),
                                and(and(r2, r4), not(r0)))
                            );
  //table_show(result->r.table);
  result = and(r7, result);
  printf("\nord=%lu\n", count_positions(result));
  iter(result, smalltest_show);
}

#ifndef ROBDD_EMBEDDED
int main(){
  t = robdd_of_table(0xFFFFFFFFFFFFFFFFL);
  f = robdd_of_table(0);

  struct robdd * n3 = ntours(LIM, LIM, 0, 0, NULL);
  printf("n=%ld\n", count_positions(n3));
  //iter(n3, show_tours);
  printf("digraph{\n");
  show_graphviz(n3);
  printf("}\n");
  release(n3);
  return 0;
}

#endif /* ROBDD_EMBEDDED */
