/*
  Un robdd est une valeur étiquetée contenant soit une table de vérité
  uint64_t pour les variables 0 à 5, soit un pointeur vers un nœud binaire
  (variable, identifiant, branches true/false, compteur de références).
  Les indices décroissent vers les feuilles. Une table de hachage partage les
  nœuds ; NAND utilise des caches temporaires et fournit NOT, AND et OR.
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

union robdd_content {
  uint64_t table;
  struct robdd_s *binary;
};

struct robdd_i {
  union robdd_content r;
  enum implem i;
};

struct robdd_s {
  int nref;
  int var;
  int uid;
  struct robdd_i true;
  struct robdd_i false;
};

typedef struct robdd_i robdd;

static int global_uid = 0;

static robdd true, false;

static robdd robdd_of_table(uint64_t t) {
  robdd out;
  out.r.table = t;
  out.i = table;
  return out;
}

static int robdd_eq(robdd a, robdd b) {
  return a.i == b.i && (a.i == table ? a.r.table == b.r.table : a.r.binary == b.r.binary);
}

static void retain(robdd a) {
  if (a.i == binary)
    a.r.binary->nref++;
}

struct list {
  robdd r;
  struct list *next;
};

static struct list **tab_hash_make = NULL;

#ifndef lenhash
#define lenhash 100003
#endif

/* Des mélanges distincts évitent que tous les couples (a,a), fréquents dans
   NON a = NAND(a,a), ne se retrouvent dans le même compartiment. */
static uint64_t hash_mix66(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair66(uint64_t a, uint64_t b) {
  uint64_t y = hash_mix66(b);
  return hash_mix66(a) ^ ((y << 1) | (y >> 63));
}

static uint64_t hash_node66(uint64_t a, uint64_t b, int var) {
  return hash_pair66(a, b) ^ hash_mix66((uint64_t)(unsigned int)var);
}

static void remInCache(robdd t) {

  uint64_t hasht =
      t.r.binary->true.i == table ? t.r.binary->true.r.table : t.r.binary->true.r.binary->uid;
  uint64_t hashf =
      t.r.binary->false.i == table ? t.r.binary->false.r.table : t.r.binary->false.r.binary->uid;
  int var = t.r.binary->var;

  uint64_t hash = hash_node66(hasht, hashf, var);
  int index = hash % lenhash;
  struct list *cache = tab_hash_make[index];
  struct list *prev = NULL;
  while (cache != NULL) {
    robdd c = cache->r;
    if (c.r.binary == NULL) {
      return;
    }
    if (c.r.binary->uid == t.r.binary->uid) {
      if (prev == NULL) {
        tab_hash_make[index] = cache->next;
      } else {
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

static int findInCache(robdd *out, struct list **cache, robdd t, robdd f, int var) {
  if (tab_hash_make == NULL) {
    tab_hash_make = calloc(lenhash, sizeof(struct list **));
  }
  uint64_t hasht = t.i == table ? t.r.table : t.r.binary->uid;
  uint64_t hashf = f.i == table ? f.r.table : f.r.binary->uid;
  uint64_t hash = hash_node66(hasht, hashf, var);
  int index = hash % lenhash;
  //printf("index=%d\n", index);
  (*cache) = tab_hash_make[index];
  struct list *cache2 = *cache;
  while (cache2 != NULL) {
    robdd c = cache2->r;
    if (c.r.binary == NULL) {
      return 0;
    }
    //printf("c.uid=%d\n", c.r.binary->uid);
    if (c.r.binary->var == var) {
      uint64_t hasht2 =
          c.r.binary->true.i == table ? c.r.binary->true.r.table : c.r.binary->true.r.binary->uid;
      uint64_t hashf2 = c.r.binary->false.i == table ? c.r.binary->false.r.table
                                                     : c.r.binary->false.r.binary->uid;
      if (c.r.binary->true.i == t.i && c.r.binary->false.i == f.i && hasht == hasht2 &&
          hashf == hashf2) {
        (*out) = c;
        return 1;
      }
    }
    (*cache) = cache2;
    cache2 = (*cache)->next;
  }
  if (*cache == NULL) {
    (*cache) = malloc(sizeof(struct list));
    tab_hash_make[index] = *cache;
    (*cache)->next = NULL;
  } else {
    (*cache)->next = malloc(sizeof(struct list));
    (*cache) = (*cache)->next;
    (*cache)->next = NULL;
  }
  return 0;
}

static robdd make(int var, robdd t, robdd f) {
  if (var < 6) {
    assert(t.i == table && f.i == table);
    int n = 1 << var;
    uint64_t masque = ((1L << n) - 1);
    uint64_t i_t = t.r.table & masque;
    uint64_t i_f = f.r.table & masque;
    uint64_t i = (i_t << n) | i_f;
    while (n < 32) {
      n = n << 1;
      i = (i << n) | i;
    }
    return robdd_of_table(i);
  } else {
    assert(f.i == table || f.r.binary->var < var);
    assert(t.i == table || t.r.binary->var < var);

    if (robdd_eq(t, f)) {
      retain(t);
      return t;
    }

    robdd out;
#ifndef NOCACHE
    struct list *cache = NULL;
    if (findInCache(&out, &cache, t, f, var)) {
      retain(out);
      return out;
    }
#endif
    out.r.binary = malloc(sizeof(struct robdd_s));
    out.i = binary;
    out.r.binary->var = var;
    out.r.binary->uid = global_uid;
    out.r.binary->nref = 1;
    out.r.binary->true = t;
    out.r.binary->false = f;
    retain(t);
    retain(f);
    global_uid++;
#ifndef NOCACHE
    cache->r = out;
#endif
    return out;
  }
}

static void release(robdd a) {
  if (a.i == binary) {
    a.r.binary->nref--;
    if (a.r.binary->nref == 0) {
#ifndef NOCACHE
      remInCache(a);
#endif
      release(a.r.binary->true);
      release(a.r.binary->false);
      free(a.r.binary);
    }
  }
}

static robdd make_true(int var) {
  return make(var, true, false);
}

static robdd make_false(int var) {
  return make(var, false, true);
}

static robdd not(robdd a);

struct list3 {
  uint64_t a, b;
  robdd c;
  struct list3 *next;
};

#ifndef LENCACHENAND
#define LENCACHENAND 1000
#endif

static struct list3 **nand_binary_table, **nand_binary_binary;

static int findInCacheNand(robdd **out, uint64_t a, uint64_t b, struct list3 **cache) {
  if (cache == nand_binary_binary && a > b)
    return findInCacheNand(out, b, a, cache);
  int hash = hash_pair66(a, b) % LENCACHENAND;
  struct list3 *li = cache[hash];
  struct list3 *prev = NULL;
  while (li != NULL) {
    if (li->a == a && li->b == b) {
      (*out) = &li->c;
      return 1;
    }
    prev = li;
    li = li->next;
  }
  li = prev;
  if (prev == NULL) {
    li = malloc(sizeof(struct list3));
    cache[hash] = li;
    li->next = NULL;
    li->a = a;
    li->b = b;
    (*out) = &li->c;
  } else {
    li->next = malloc(sizeof(struct list3));
    li = li->next;
    li->next = NULL;
    li->a = a;
    li->b = b;
    (*out) = &li->c;
  }
  return 0;
}

static robdd nand_(robdd a, robdd b) {
  if (a.i == table) {
    if (b.i == table) {
      return robdd_of_table(table_nand(a.r.table, b.r.table));
    } else {
      return nand_(b, a);
    }
  } else {
    if (b.i == table) {

      if (b.r.table == false.r.table)
        return true;
      //if (b.r.table == true.r.table) return not(a);

      robdd *out = NULL;
      if (findInCacheNand(&out, a.r.binary->uid, b.r.table, nand_binary_table)) {
        retain(*out);
        return (*out);
      }
      robdd ta = a.r.binary->true;
      robdd fa = a.r.binary->false;
      robdd t = nand_(ta, b);
      robdd f = nand_(fa, b);
      (*out) = make(a.r.binary->var, t, f);
      retain(*out); /* La table temporaire possède sa propre référence. */
      release(t);
      release(f);
      return (*out);
    } else {
      if (a.r.binary->var == b.r.binary->var) {
        robdd *out = NULL;
        if (findInCacheNand(&out, a.r.binary->uid, b.r.binary->uid, nand_binary_binary)) {
          retain(*out);
          return (*out);
        }
        robdd ta = a.r.binary->true;
        robdd tb = b.r.binary->true;
        robdd fa = a.r.binary->false;
        robdd fb = b.r.binary->false;
        robdd t = nand_(ta, tb);
        robdd f = nand_(fa, fb);
        (*out) = make(a.r.binary->var, t, f);
        retain(*out);
        release(t);
        release(f);
        return (*out);
      } else if (a.r.binary->var > b.r.binary->var) {
        robdd *out = NULL;
        if (findInCacheNand(&out, a.r.binary->uid, b.r.binary->uid, nand_binary_binary)) {
          retain(*out);
          return (*out);
        }
        robdd ta = a.r.binary->true;
        robdd fa = a.r.binary->false;
        robdd t = nand_(ta, b);
        robdd f = nand_(fa, b);
        (*out) = make(a.r.binary->var, t, f);
        retain(*out);
        release(t);
        release(f);
        return (*out);
      } else {
        return nand_(b, a);
      }
    }
  }
}

static robdd nand(robdd a, robdd b) {
  if (a.i == table && b.i == table)
    return robdd_of_table(table_nand(a.r.table, b.r.table));
  if (nand_binary_binary == NULL) {
    nand_binary_binary = calloc(LENCACHENAND, sizeof(*nand_binary_binary));
  }
  if (nand_binary_table == NULL) {
    nand_binary_table = calloc(LENCACHENAND, sizeof(*nand_binary_table));
  }
  robdd out = nand_(a, b);
  int i;
  for (i = 0; i < LENCACHENAND; i++) {
    if (nand_binary_binary[i] != NULL) {
      struct list3 *p, *n;
      p = nand_binary_binary[i];
      n = p->next;
      while (p != NULL) {
        release(p->c);
        free(p);
        p = n;
        if (n != NULL)
          n = n->next;
      }
      nand_binary_binary[i] = NULL;
    }

    if (nand_binary_table[i] != NULL) {
      struct list3 *p, *n;
      p = nand_binary_table[i];
      n = p->next;
      while (p != NULL) {
        release(p->c);
        free(p);
        p = n;
        if (n != NULL)
          n = n->next;
      }
      nand_binary_table[i] = NULL;
    }
  }
  //free(nand_binary_binary);
  //nand_binary_binary = NULL;
  //free(nand_binary_table);
  //nand_binary_table = NULL;
  return out;
}

static robdd not(robdd a) {
  return nand(a, a);
}

static robdd and (robdd a, robdd b) {
  robdd tmp = nand(a, b);
  robdd out = not(tmp);
  release(tmp);
  return out;
}

static robdd or (robdd a, robdd b) {
  robdd tmp1 = not(a);
  robdd tmp2 = not(b);
  robdd out = nand(tmp1, tmp2);
  release(tmp1);
  release(tmp2);
  return out;
}

static uint64_t count_positions(robdd a) {
  // TODO utiliser un cache
  if (a.i == table) {
    return __builtin_popcountll(a.r.table);
  } else {
    uint64_t t = count_positions(a.r.binary->true);
    uint64_t f = count_positions(a.r.binary->false);
    int vt = a.r.binary->true.i == table ? 5 : a.r.binary->true.r.binary->var;
    int vf = a.r.binary->false.i == table ? 5 : a.r.binary->false.r.binary->var;
    t = t << (a.r.binary->var - vt - 1);
    f = f << (a.r.binary->var - vf - 1);
    assert(a.r.binary->var > vt && a.r.binary->var > vf);
    return t + f;
  }
}
