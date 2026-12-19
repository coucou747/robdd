/*
  Un robdd alloué contient un compteur de références et une union étiquetée :
  soit une table de vérité sur les six variables 0 à 5 dans un uint64_t,
  soit un nœud (variable, identifiant, pointeurs true et false). Les variables
  des descendants ont un indice inférieur. make réduit les branches égales et
  partage les nœuds binaires par une table unique sans référence propriétaire.
  NAND sert à construire NOT, AND et OR.
*/

#include <stdlib.h>
#include <stdint.h>
#include <assert.h>

static uint64_t table_false = 0;
static uint64_t table_true = -1;

static uint64_t table_truevar(char v) {
  uint64_t n = 1 << v;
  uint64_t t = ((1L << n) - 1) << n;
  while (n < 64) {
    n = n << 1;
    t = (t << n) | t;
  }
  return t;
}

static int table_count(uint64_t table) {
  int c = 0;
  while (table != 0) {
    c = c + (table & 1);
    table = table >> 1L;
  }
  return c;
}

static uint64_t table_nand(uint64_t a, uint64_t b) {
  return ~(a & b);
}
static uint64_t table_and(uint64_t a, uint64_t b) {
  return a & b;
}
static uint64_t table_or(uint64_t a, uint64_t b) {
  return a | b;
}
static uint64_t table_not(uint64_t a) {
  return ~a;
}

struct robdd;
struct robdd_s;
union robdd_content;

enum implem { binary, table };

struct robdd_s {
  int var;
  int uid;
  struct robdd * true;
  struct robdd * false;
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

static struct robdd *robdd_of_table(uint64_t t) {
  // TODO pipe
  struct robdd *out = malloc(sizeof(struct robdd));
  if (out == NULL)
    return NULL;
  out->r.table = t;
  out->i = table;
  out->nref = 1;
  return out;
}

static void retain(struct robdd *a) {
  a->nref++;
}

/* Le cache ne possède pas les nœuds. Un nœud reste présent tant qu'au moins
   une racine ou un parent le référence, et il est retiré avant sa libération.
   Les feuilles tables sont comparées par valeur, les nœuds par identité. */
#define CACHE_SIZE_65 65537
static struct robdd *node_cache[CACHE_SIZE_65];

static int robdd_eq(const struct robdd *a, const struct robdd *b) {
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
  if (a->i == binary)
    x ^= UINT64_C(0xd6e8feb86659fd93);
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
  while (*slot && *slot != a)
    slot = &(*slot)->r.binary.cache_next;
  assert(*slot == a);
  *slot = a->r.binary.cache_next;
}

static struct robdd *make(int var, struct robdd *t, struct robdd *f) {
  if (t == NULL || f == NULL)
    return NULL;
  if (robdd_eq(t, f)) {
    retain(t);
    return t;
  }
  if (var < 6) {
    assert(t->i == table && f->i == table);
    int n = 1 << var;
    uint64_t masque = ((1L << n) - 1);
    uint64_t i_t = t->r.table & masque;
    uint64_t i_f = f->r.table & masque;
    uint64_t i = (i_t << n) | i_f;
    while (n < 32) {
      n = n << 1;
      i = (i << n) | i;
    }
    return robdd_of_table(i);
  } else {
    assert(f->i == table || f->r.binary.var < var);
    assert(t->i == table || t->r.binary.var < var);

    size_t h = node_hash(var, t, f);
    struct robdd *out;
    for (out = node_cache[h]; out != NULL; out = out->r.binary.cache_next) {
      if (out->r.binary.var == var && robdd_eq(out->r.binary.true, t) &&
          robdd_eq(out->r.binary.false, f)) {
        retain(out);
        return out;
      }
    }
    out = malloc(sizeof(struct robdd));
    if (out == NULL)
      return NULL;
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
    global_uid++;
    return out;
  }
}

static void release(struct robdd *a) {
  a->nref--;
  if (a->i == binary) {
    if (a->nref == 0) {
      remove_from_cache(a);
      release(a->r.binary.true);
      release(a->r.binary.false);
      free(a);
    }
  } else {
    if (a == t || a == f)
      return;
    // TODO pipe insertion
    if (a->nref == 0)
      free(a);
  }
}

static struct robdd *make_true(int var) {
  return make(var, t, f);
}

static struct robdd *make_false(int var) {
  return make(var, f, t);
}

static struct robdd *nand(struct robdd *a, struct robdd *b) {
  struct robdd *yes, *no, *out;
  if (a == NULL || b == NULL)
    return NULL;
  if (a->i == table && b->i == table)
    return robdd_of_table(table_nand(a->r.table, b->r.table));
  if (a->i == table || (b->i == binary && b->r.binary.var > a->r.binary.var))
    return nand(b, a);
  if (b->i == binary && a->r.binary.var == b->r.binary.var) {
    yes = nand(a->r.binary.true, b->r.binary.true);
    if (yes == NULL)
      return NULL;
    no = nand(a->r.binary.false, b->r.binary.false);
  } else {
    yes = nand(a->r.binary.true, b);
    if (yes == NULL)
      return NULL;
    no = nand(a->r.binary.false, b);
  }
  if (no == NULL) {
    release(yes);
    return NULL;
  }
  out = make(a->r.binary.var, yes, no);
  release(yes);
  release(no);
  return out;
}

static struct robdd * not(struct robdd * a) {
  return nand(a, a);
}

static struct robdd * and (struct robdd * a, struct robdd *b) {
  struct robdd *tmp = nand(a, b);
  if (tmp == NULL)
    return NULL;
  struct robdd *out = not(tmp);
  release(tmp);
  return out;
}

static struct robdd * or (struct robdd * a, struct robdd *b) {
  struct robdd *tmp1 = not(a);
  if (tmp1 == NULL)
    return NULL;
  struct robdd *tmp2 = not(b);
  if (tmp2 == NULL) {
    release(tmp1);
    return NULL;
  }
  struct robdd *out = nand(tmp1, tmp2);
  release(tmp1);
  release(tmp2);
  return out;
}

static uint64_t count_positions(struct robdd *a) {
  if (a->i == table) {
    return __builtin_popcountll(a->r.table);
  } else {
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
