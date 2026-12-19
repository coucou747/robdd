/*
  ROBDD binaire : chaque nœud contient une variable entière, deux branches et
  un compteur de références. Les variables décroissent vers les terminaux.
  La table unique partage les triplets (variable, branche vraie, branche
  fausse) ; les nœuds dont les deux branches sont égales sont supprimés.
  Les entrées de la table ne possèdent pas de référence : un nœud est retiré
  de la table et libéré quand son dernier propriétaire le relâche.
*/
#include <stdint.h>
#include <stdlib.h>

struct robdd {
  int var;
  unsigned nref;
  int terminal;
  struct robdd *iftrue, *iffalse, *next;
};

#define ROBDD_BUCKETS 65521
static struct robdd *unique[ROBDD_BUCKETS];
static struct robdd terminal_true = {-1, 0, 1, NULL, NULL, NULL};
static struct robdd terminal_false = {-1, 0, 0, NULL, NULL, NULL};

/* Les adresses alignées et les couples de nœuds identiques ne doivent pas
   concentrer les recherches dans quelques compartiments. */
static uint64_t hash_mix_simple(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair_simple(const struct robdd *a, const struct robdd *b) {
  uint64_t y = hash_mix_simple((uint64_t)(uintptr_t)b);
  return hash_mix_simple((uint64_t)(uintptr_t)a) ^ ((y << 1) | (y >> 63));
}

static unsigned bucket(int var, const struct robdd *t, const struct robdd *f) {
  return (unsigned)((hash_pair_simple(t, f) ^ hash_mix_simple((uint64_t)(unsigned int)var)) %
                    ROBDD_BUCKETS);
}

/* Les terminaux sont uniques, comme les nœuds vivants de la table. */
static int robdd_eq(const struct robdd *a, const struct robdd *b) {
  return a == b;
}

static void retain(struct robdd *a) {
  if (a->var >= 0)
    a->nref++;
}

static void release(struct robdd *a) {
  struct robdd **slot, *t, *f;
  if (a->var < 0 || --a->nref != 0)
    return;
  slot = &unique[bucket(a->var, a->iftrue, a->iffalse)];
  while (*slot != a)
    slot = &(*slot)->next;
  *slot = a->next;
  t = a->iftrue;
  f = a->iffalse;
  free(a);
  release(t);
  release(f);
}

static struct robdd *make(int var, struct robdd *t, struct robdd *f) {
  struct robdd *a;
  unsigned h;
  if (robdd_eq(t, f)) {
    retain(t);
    return t;
  }
  h = bucket(var, t, f);
  for (a = unique[h]; a; a = a->next) {
    if (a->var == var && a->iftrue == t && a->iffalse == f) {
      retain(a);
      return a;
    }
  }
  a = malloc(sizeof(*a));
  if (!a)
    return NULL;
  a->var = var;
  a->nref = 1;
  a->terminal = 0;
  a->iftrue = t;
  a->iffalse = f;
  a->next = unique[h];
  retain(t);
  retain(f);
  unique[h] = a;
  return a;
}

/* Les résultats intermédiaires sont conservés jusqu'à la fin de l'opération.
   Chaque résultat renvoyé possède sa propre référence. */
enum operation { OP_NOT, OP_AND, OP_OR };
struct memo_entry {
  struct robdd *a, *b, *result;
  struct memo_entry *next;
};
#define MEMO_BUCKETS 4093
struct memo {
  struct memo_entry *bucket[MEMO_BUCKETS];
  int failed;
};

static struct robdd *apply(struct memo *memo, enum operation op, struct robdd *a, struct robdd *b) {
  struct robdd *yes, *no, *result;
  struct memo_entry *entry;
  unsigned h;
  int va, vb, var;
  if (memo->failed)
    return NULL;
  if (op == OP_NOT && a->var < 0)
    return a->terminal ? &terminal_false : &terminal_true;
  if (op != OP_NOT) {
    if (a == b) {
      retain(a);
      return a;
    }
    if (a->var < 0) {
      if ((op == OP_AND && !a->terminal) || (op == OP_OR && a->terminal))
        return a->terminal ? &terminal_true : &terminal_false;
      retain(b);
      return b;
    }
    if (b->var < 0) {
      if ((op == OP_AND && !b->terminal) || (op == OP_OR && b->terminal))
        return b->terminal ? &terminal_true : &terminal_false;
      retain(a);
      return a;
    }
  }
  h = (unsigned)(hash_pair_simple(a, b) % MEMO_BUCKETS);
  for (entry = memo->bucket[h]; entry; entry = entry->next) {
    if (entry->a == a && entry->b == b) {
      retain(entry->result);
      return entry->result;
    }
  }
  va = a->var;
  vb = b ? b->var : -1;
  var = va > vb ? va : vb;
  yes = apply(memo, op, va == var ? a->iftrue : a, b && vb == var ? b->iftrue : b);
  no = apply(memo, op, va == var ? a->iffalse : a, b && vb == var ? b->iffalse : b);
  if (!yes || !no) {
    if (yes)
      release(yes);
    if (no)
      release(no);
    memo->failed = 1;
    return NULL;
  }
  result = make(var, yes, no);
  release(yes);
  release(no);
  if (!result) {
    memo->failed = 1;
    return NULL;
  }
  entry = malloc(sizeof(*entry));
  if (!entry) {
    release(result);
    memo->failed = 1;
    return NULL;
  }
  entry->a = a;
  entry->b = b;
  entry->result = result;
  retain(result);
  entry->next = memo->bucket[h];
  memo->bucket[h] = entry;
  return result;
}

static struct robdd *boolean_operation(enum operation op, struct robdd *a, struct robdd *b) {
  struct memo *memo = calloc(1, sizeof(*memo));
  struct robdd *result;
  int i;
  if (!memo)
    return NULL;
  result = apply(memo, op, a, b);
  for (i = 0; i < MEMO_BUCKETS; ++i) {
    struct memo_entry *entry = memo->bucket[i];
    while (entry) {
      struct memo_entry *next = entry->next;
      release(entry->result);
      free(entry);
      entry = next;
    }
  }
  free(memo);
  return result;
}
