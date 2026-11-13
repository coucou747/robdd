/*
  Un robdd est une valeur étiquetée contenant une table de vérité uint64_t
  pour les variables 0 à 5 ou un pointeur vers un nœud binaire partagé.
  Les nœuds portent variable, identifiant, branches et compteur de références ;
  les indices décroissent vers les feuilles. Les références binaires ont un
  indicateur de négation, les tables sont inversées bit à bit. make normalise
  la branche false et partage les nœuds par hachage ; AND utilise des caches
  persistants à deux générations. NOMALLOC active une liste de nœuds réutilisables.
*/

#include <stdlib.h>
#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
#include <time.h>
#include <stdio.h>
#include <stdlib.h>
#include <assert.h>
#include <string.h>
#include "khash.h"
#include <unistd.h>
#include <limits.h>
#include <errno.h>

/* Payload plus our aligned allocation header; allocator-internal overhead is
   intentionally outside the native budget, as are operation-local buffers. */
union memory_header68 { size_t bytes; max_align_t alignment; };
static size_t memory_used68, memory_limit68;
static int memory_configured68;
static void memory_reclaim68(void);

static int memory_parse68(const char *s, size_t *out) {
  size_t n = 0, multiplier = 1;
  if (!s || *s < '0' || *s > '9') return 0;
  do {
    unsigned digit = *s++ - '0';
    if (n > (SIZE_MAX - digit) / 10) return 0;
    n = n * 10 + digit;
  } while (*s >= '0' && *s <= '9');
  if (*s) {
    const char *units = "KMGTPE", *unit = strchr(units, *s);
    if (!unit) return 0;
    for (size_t i = 0; i <= (size_t)(unit - units); ++i) {
      if (multiplier > SIZE_MAX / 1000) return 0;
      multiplier *= 1000;
    }
    ++s;
    if (*s == 'i') { /* KiB/MiB/... use powers of 1024. */
      multiplier = 1;
      for (size_t i = 0; i <= (size_t)(unit - units); ++i) {
        if (multiplier > SIZE_MAX / 1024) return 0;
        multiplier *= 1024;
      }
      ++s;
    }
    if (*s != 'o' && *s != 'B') return 0;
    ++s;
  }
  if (*s || !n || n > SIZE_MAX / multiplier) return 0;
  *out = n * multiplier;
  return 1;
}
static size_t memory_read68(const char *path) {
  FILE *f = fopen(path, "r");
  char value[80]; size_t n = SIZE_MAX;
  if (f) {
    if (fgets(value, sizeof(value), f)) {
      value[strcspn(value, "\r\n")] = 0;
      char *end;
      errno = 0;
      unsigned long long number = strtoull(value, &end, 10);
      if (errno || *end || value[0] < '0' || value[0] > '9' || number > SIZE_MAX)
        n = SIZE_MAX;
      else n = (size_t)number;
    }
    fclose(f);
  }
  return n;
}
static void memory_cgroup68(const char *directory, int v2, size_t *available) {
  char path[8192];
  if (snprintf(path, sizeof(path), "%s/%s", directory,
               v2 ? "memory.max" : "memory.limit_in_bytes") >= (int)sizeof(path)) return;
  size_t limit = memory_read68(path);
  snprintf(path, sizeof(path), "%s/%s", directory,
           v2 ? "memory.current" : "memory.usage_in_bytes");
  size_t used = memory_read68(path);
  if (limit != SIZE_MAX) {
    size_t remaining = used == SIZE_MAX ? limit : used < limit ? limit - used : 0;
    if (remaining < *available) *available = remaining;
  }
}
static size_t memory_available68(void) {
  long pages = sysconf(_SC_AVPHYS_PAGES), page = sysconf(_SC_PAGESIZE);
  size_t available = pages > 0 && page > 0 && (size_t)pages <= SIZE_MAX / (size_t)page
                   ? (size_t)pages * (size_t)page : SIZE_MAX;
  /* Container namespaces commonly expose the effective group at the mount
     root. Also inspect the process group and its ancestors on host mounts. */
  memory_cgroup68("/sys/fs/cgroup", 1, &available);
  memory_cgroup68("/sys/fs/cgroup/memory", 0, &available);
  FILE *f = fopen("/proc/self/cgroup", "r");
  char line[4096], directory[8192];
  if (f) {
    while (fgets(line, sizeof(line), f)) {
      char *controllers = strchr(line, ':');
      if (!controllers) continue;
      char *group = strchr(++controllers, ':');
      if (!group) continue;
      *group++ = 0;
      int v2 = !*controllers;
      int memory = 0;
      for (char *token = strtok(controllers, ","); token; token = strtok(NULL, ","))
        if (!strcmp(token, "memory")) memory = 1;
      if (!v2 && !memory) continue;
      group[strcspn(group, "\r\n")] = 0;
      /* Do not follow namespace-relative parent components outside the mount. */
      if (*group != '/' || strstr(group, "..")) continue;
      const char *base = v2 ? "/sys/fs/cgroup" : "/sys/fs/cgroup/memory";
      if (snprintf(directory, sizeof(directory), "%s%s", base, group) >= (int)sizeof(directory)) continue;
      do {
        memory_cgroup68(directory, v2, &available);
        char *slash = strrchr(directory, '/');
        if (!slash || (size_t)(slash - directory) < strlen(base)) break;
        *slash = 0;
      } while (1);
    }
    fclose(f);
  }
  return available;
}
static int memory_configure68(void) {
  if (memory_configured68) return memory_configured68 > 0;
  const char *value = getenv("ROBDD_C68_MEMORY_LIMIT");
  if (value) {
    if (!memory_parse68(value, &memory_limit68)) {
      memory_configured68 = -1; return 0;
    }
  } else memory_limit68 = memory_available68() / 2;
  memory_configured68 = 1;
  return 1;
}
static void *memory_try_realloc68(void *p, size_t bytes) {
  if (!memory_configure68() || bytes > SIZE_MAX - sizeof(union memory_header68)) return NULL;
  union memory_header68 *h = p ? (union memory_header68 *)p - 1 : NULL;
  size_t old = h ? h->bytes : 0, total = bytes + sizeof(*h);
  if (total > old && (memory_used68 > memory_limit68 ||
      total - old > memory_limit68 - memory_used68)) return NULL;
  h = realloc(h, total);
  if (!h) return NULL;
  memory_used68 = memory_used68 - old + total;
  h->bytes = total;
  return h + 1;
}
static void *memory_realloc68(void *p, size_t bytes) {
  void *out = memory_try_realloc68(p, bytes);
  if (!out) { memory_reclaim68(); out = memory_try_realloc68(p, bytes); }
  return out;
}
static void *memory_malloc68(size_t bytes) { return memory_realloc68(NULL, bytes); }
static void *memory_calloc68(size_t n, size_t bytes) {
  if (bytes && n > SIZE_MAX / bytes) return NULL;
  void *p = memory_malloc68(n * bytes);
  if (p) memset(p, 0, n * bytes);
  return p;
}
static void memory_free68(void *p) {
  if (!p) return;
  union memory_header68 *h = (union memory_header68 *)p - 1;
  assert(memory_used68 >= h->bytes);
  memory_used68 -= h->bytes;
  free(h);
}

static uint64_t table_false = 0;
static uint64_t table_true = -1;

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
  uint32_t uid;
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
    union robdd_s_list *li = memory_try_realloc68(NULL, n * sizeof(union robdd_s_list));
    if (!li) {
      memory_reclaim68();
      /* Releasing old results may have returned nodes to this reserve. */
      if (free_robdds) {
        struct robdd_s *p = &free_robdds->robdd;
        free_robdds = free_robdds->next;
        return p;
      }
      li = memory_try_realloc68(NULL, n * sizeof(union robdd_s_list));
    }
    if (!li) return NULL;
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

/* Nodes have a known size: avoid a per-node tracking header so the native
   allocation remains 40 bytes. Tables and reserve blocks use sized headers. */
static void free_robdd_s(struct robdd_s *p){
  assert(memory_used68 >= sizeof(*p));
  memory_used68 -= sizeof(*p);
  free(p);
}
static struct robdd_s * malloc_robdd_s(){
  for (int attempt = 0; attempt < 2; ++attempt) {
    if (memory_configure68() && memory_used68 <= memory_limit68 &&
        sizeof(struct robdd_s) <= memory_limit68 - memory_used68) {
      struct robdd_s *p = malloc(sizeof(*p));
      if (p) { memory_used68 += sizeof(*p); return p; }
    }
    if (!attempt) memory_reclaim68();
  }
  return NULL;
}

#endif

typedef struct robdd_i robdd;

/* Never recycled, including with NOMALLOC. Keep the compact 40-byte node. */
static uint64_t global_uid = 0, live_nodes68;
static int allocation_failed68;


static robdd true, false;

static inline robdd robdd_of_table(uint64_t t){
  robdd out;
  out.flags = 0;
  out.r.table = t;
  out.i = table;
  out.not = 0;
  return out;
}

static inline int robdd_eq(robdd a, robdd b){
  return a.i == b.i &&
    (a.i == table ? a.r.table == b.r.table :
     a.r.binary == b.r.binary && !!a.not == !!b.not);
}

static inline void retain(robdd a){
  if (a.i == binary) {
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == ROBDD68_MAX_NREF) abort();
    robdd_set_refcount(a.r.binary, refs + 1);
  }
}

/* Historical bucket counts retained for the hash distribution probes. */
#define LENHASH 100000
#define LENCACHEAND 10000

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

static uint64_t node_hash68(struct robdd_s *n) {
  robdd t = n->true, f = n->false;
  return hash_node68(t.i == table ? t.r.table : t.r.binary->uid,
                     f.i == table ? f.r.table : f.r.binary->uid,
                     robdd_var(n), t.i == binary, f.i == binary, t.not);
}
static int node_equal68(struct robdd_s *a, struct robdd_s *b) {
  return robdd_var(a) == robdd_var(b) &&
         robdd_eq(a->true, b->true) && robdd_eq(a->false, b->false);
}
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc memory_malloc68
#define kcalloc memory_calloc68
#define krealloc memory_realloc68
#define kfree memory_free68
KHASH_INIT(unique68, struct robdd_s *, char, 0, node_hash68, node_equal68)
static khash_t(unique68) *tab_hash_make;

static inline void remInCache(robdd t) {
  khiter_t k = kh_get(unique68, tab_hash_make, t.r.binary);
  assert(k != kh_end(tab_hash_make));
  kh_del(unique68, tab_hash_make, k);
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

    if (robdd_eq(t, f)) {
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

    if (allocation_failed68) return robdd_of_table(0);
    struct robdd_s candidate;
    robdd_set_header(&candidate, var, 0);
    candidate.true = t;
    candidate.false = f;
    if (!tab_hash_make) tab_hash_make = kh_init(unique68);
    if (!tab_hash_make) { allocation_failed68 = 1; return robdd_of_table(0); }
    khiter_t k = kh_get(unique68, tab_hash_make, &candidate);
    robdd out = {.flags = 0};
    out.i = binary;
    out.not = not_;
    if (k != kh_end(tab_hash_make)) {
      out.r.binary = kh_key(tab_hash_make, k);
      retain(out);
      return out;
    }
    if (global_uid > UINT32_MAX) {
      allocation_failed68 = 1;
      return robdd_of_table(0);
    }
    out.r.binary = malloc_robdd_s();
    if (!out.r.binary) { allocation_failed68 = 1; return robdd_of_table(0); }
    *out.r.binary = candidate;
    out.r.binary->uid = (uint32_t)global_uid++;
    robdd_set_refcount(out.r.binary, 1);
    int added;
    k = kh_put(unique68, tab_hash_make, out.r.binary, &added);
    if (added < 0) {
      free_robdd_s(out.r.binary);
      allocation_failed68 = 1;
      return robdd_of_table(0);
    }
    assert(added > 0);
    retain(t);
    retain(f);
    ++live_nodes68;
    return out;
  }
}

static inline void release(robdd a){
  if (a.i == binary){
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == 0) abort();
    robdd_set_refcount(a.r.binary, refs - 1);
    if (refs == 1){
      remInCache(a);
      --live_nodes68;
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

struct operand_key68 { uint64_t identity; unsigned char kind, negated; };
static struct operand_key68 operand_key68(robdd a) {
  return (struct operand_key68){a.i == table ? a.r.table : a.r.binary->uid,
                              a.i, a.i == binary && a.not};
}
static int operand_equal68(struct operand_key68 a, struct operand_key68 b) {
  return a.identity == b.identity && a.kind == b.kind && a.negated == b.negated;
}
static uint64_t operand_hash68(struct operand_key68 a) {
  return hash_pair68(a.identity, (unsigned)a.kind * 2 + a.negated);
}
struct and_key68 { struct operand_key68 a, b; };
static struct and_key68 and_key68(robdd a, robdd b) {
  struct and_key68 k = {operand_key68(a), operand_key68(b)};
  if (k.a.kind > k.b.kind || (k.a.kind == k.b.kind &&
      (k.a.identity > k.b.identity || (k.a.identity == k.b.identity && k.a.negated > k.b.negated)))) {
    struct operand_key68 tmp = k.a; k.a = k.b; k.b = tmp;
  }
  return k;
}
static uint64_t and_hash68(struct and_key68 k) {
  return hash_pair68(operand_hash68(k.a), operand_hash68(k.b));
}
static int and_equal68(struct and_key68 a, struct and_key68 b) {
  return operand_equal68(a.a, b.a) && operand_equal68(a.b, b.b);
}
KHASH_INIT(and68, struct and_key68, robdd, 1, and_hash68, and_equal68)
#undef kmalloc
#undef kcalloc
#undef krealloc
#undef kfree
#define kmalloc(Z) malloc(Z)
#define kcalloc(N,Z) calloc(N,Z)
#define krealloc(P,Z) realloc(P,Z)
#define kfree(P) free(P)
/* Both operations share generation ownership and rotation, but not entries. */
struct result_cache68 {
  khash_t(and68) *new_generation, *old_generation;
  size_t limit;
  uint64_t hits_new, hits_old, misses, promotions, rotations;
};
static struct result_cache68 and_cache68;
static struct result_cache68 and_exists_cache68;
static struct result_cache68 polarity_flip_cache68;
/* Keep the historical probe/profile names for the AND cache. */
#define and_new68 and_cache68.new_generation
#define and_old68 and_cache68.old_generation
#define and_limit68 and_cache68.limit
#define hits_new68 and_cache68.hits_new
#define hits_old68 and_cache68.hits_old
#define misses68 and_cache68.misses
#define promotions68 and_cache68.promotions
#define rotations68 and_cache68.rotations
/* Capacity is refreshed only at growth points. Round down to a khash bucket
   count whose complete generation fits in one eighth of the remaining budget. */
static size_t result_cache_capacity68(void) {
  if (!memory_configure68() || memory_used68 >= memory_limit68) return 0;
  size_t target = (memory_limit68 - memory_used68) / 8;
  size_t buckets = 4;
  size_t overhead = sizeof(khash_t(and68)) + 4 * sizeof(union memory_header68);
  if (target < overhead) return 0;
  target -= overhead;
  if (target / (sizeof(struct and_key68) + sizeof(robdd) + 1) < buckets) return 0;
  while (buckets < (UINT32_C(1) << 30) &&
         buckets * 2 <= target / (sizeof(struct and_key68) + sizeof(robdd) + 1)) buckets *= 2;
  return (size_t)(buckets * __ac_HASH_UPPER + 0.5);
}
static int and_configure68(void) { return memory_configure68(); }
static int and_exists_configure68(void) { return memory_configure68(); }
static void and_destroy_generation68(khash_t(and68) *h) {
  if (!h) return;
  for (khiter_t k = kh_begin(h); k != kh_end(h); ++k)
    if (kh_exist(h, k)) release(kh_value(h, k));
  kh_destroy(and68, h);
}
static void memory_reclaim68(void) {
  khash_t(and68) *a = and_cache68.old_generation;
  khash_t(and68) *b = and_exists_cache68.old_generation;
  khash_t(and68) *c = polarity_flip_cache68.old_generation;
  and_cache68.old_generation = and_exists_cache68.old_generation = polarity_flip_cache68.old_generation = NULL;
  and_destroy_generation68(a);
  and_destroy_generation68(b);
  and_destroy_generation68(c);
}
static void result_cache_clear68(struct result_cache68 *cache) {
  and_destroy_generation68(cache->old_generation); cache->old_generation = NULL;
  and_destroy_generation68(cache->new_generation); cache->new_generation = NULL;
}
static void and_clear68(void) { result_cache_clear68(&and_cache68); }
#ifndef C68_CACHE_CAPACITY68
#define C68_CACHE_CAPACITY68(cache) result_cache_capacity68()
#endif
static void result_cache_insert68(struct result_cache68 *cache, struct and_key68 key, robdd result) {
  if (allocation_failed68) return;
  if (!cache->new_generation || cache->new_generation->n_occupied >= cache->new_generation->upper_bound) {
    cache->limit = C68_CACHE_CAPACITY68(cache);
  }
  if (!cache->limit) return;
  if (cache->new_generation && kh_size(cache->new_generation) >= cache->limit) {
    and_destroy_generation68(cache->old_generation);
    cache->old_generation = cache->new_generation;
    cache->new_generation = NULL;
    ++cache->rotations;
  }
  if (!cache->new_generation) cache->new_generation = kh_init(and68);
  if (!cache->new_generation) return;
  int added;
  khiter_t k = kh_put(and68, cache->new_generation, key, &added);
  if (added > 0) { retain(result); kh_value(cache->new_generation, k) = result; }
}
static void and_insert68(struct and_key68 key, robdd result) {
  result_cache_insert68(&and_cache68, key, result);
}
/* Return an owned copy, even when promotion destroys the old generation. */
static int result_cache_find68(struct result_cache68 *cache, struct and_key68 key, robdd *out) {
  khiter_t k;
  if (cache->new_generation && (k = kh_get(and68, cache->new_generation, key)) != kh_end(cache->new_generation)) {
    *out = kh_value(cache->new_generation, k); retain(*out); ++cache->hits_new;
    return 1;
  }
  if (cache->old_generation && (k = kh_get(and68, cache->old_generation, key)) != kh_end(cache->old_generation)) {
    *out = kh_value(cache->old_generation, k);
    retain(*out);
    kh_del(and68, cache->old_generation, k);
    ++cache->hits_old; ++cache->promotions;
    result_cache_insert68(cache, key, *out);
    release(*out); /* the removed entry's reference */
    return 1;
  }
  ++cache->misses;
  return 0;
}

/* A stable variable bitmap defines the persistent unary cache context.
   Complemented inputs share one entry: flipping commutes with negation. */
static unsigned char polarity_flip_vars68[32], polarity_flip_below68[256];
static int polarity_flip_ready68;
static int polarity_flip_selected68(int var) {
  return (polarity_flip_vars68[var >> 3] >> (var & 7)) & 1;
}
static void setcachevars_polarity_flip68(const int *vars, size_t count) {
  unsigned char selected[32] = {0};
  for (size_t i = 0; i < count; ++i)
    if (vars[i] >= 0 && vars[i] <= UINT8_MAX)
      selected[vars[i] >> 3] |= (unsigned char)(1u << (vars[i] & 7));
  if (polarity_flip_ready68 && !memcmp(selected, polarity_flip_vars68, sizeof(selected))) return;
  result_cache_clear68(&polarity_flip_cache68);
  memcpy(polarity_flip_vars68, selected, sizeof(selected));
  int any = 0;
  for (int var = 0; var < 256; ++var) {
    any |= polarity_flip_selected68(var);
    polarity_flip_below68[var] = any;
  }
  polarity_flip_ready68 = 1;
}
static robdd polarity_flip_rec68(robdd a) {
  if (allocation_failed68) return robdd_of_table(0);
  if (a.i == table) {
    uint64_t value = a.r.table;
    for (int var = 0; var < 6; ++var) if (polarity_flip_selected68(var)) {
      unsigned shift = 1u << var;
      uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
      value = ((value & mask) << shift) | ((value >> shift) & mask);
    }
    return robdd_of_table(value);
  }
  int var = robdd_var(a.r.binary);
  if (!polarity_flip_below68[var]) { retain(a); return a; }
  int negated = a.not;
  a.not = 0;
  struct and_key68 key = and_key68(a, robdd_of_table(0));
  robdd out;
  if (!result_cache_find68(&polarity_flip_cache68, key, &out)) {
    robdd yes = polarity_flip_rec68(a.r.binary->true);
    robdd no = polarity_flip_rec68(a.r.binary->false);
    out = polarity_flip_selected68(var) ? make(var, no, yes) : make(var, yes, no);
    release(yes); release(no);
    result_cache_insert68(&polarity_flip_cache68, key, out);
  }
  return negated ? not(out) : out;
}

static unsigned char and_exists_vars68[32], and_exists_below68[256];
static int and_exists_vars_ready68;
static uint64_t and_exists_vars_changes68;
static int and_exists_quantified68(int var) {
  return (and_exists_vars68[var >> 3] >> (var & 7)) & 1;
}
static void setcachevars_andexists(const int *vars, size_t count) {
  unsigned char selected[32] = {0};
  for (size_t i = 0; i < count; ++i)
    if (vars[i] >= 0 && vars[i] <= UINT8_MAX)
      selected[vars[i] >> 3] |= (unsigned char)(1u << (vars[i] & 7));
  if (and_exists_vars_ready68 && memcmp(selected, and_exists_vars68, sizeof(selected)) == 0) return;
  result_cache_clear68(&and_exists_cache68);
  memcpy(and_exists_vars68, selected, sizeof(selected));
  int any = 0;
  for (int var = 0; var < 256; ++var) {
    any |= and_exists_quantified68(var);
    and_exists_below68[var] = any;
  }
  and_exists_vars_ready68 = 1;
  ++and_exists_vars_changes68;
}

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

/* Return an owned copy. No bucket pointer survives recursion or rotation. */
static int findInCacheAnd(robdd *out, struct and_key68 key) {
  uint64_t started = and_function_profile_enabled68 ? profile_now_nanoseconds68() : 0;
  int found = result_cache_find68(&and_cache68, key, out);
  profile_tick68(0, found);
  if (and_function_profile_enabled68) {
    uint64_t elapsed = profile_now_nanoseconds68() - started;
    ++and_cache_profile68.find_calls;
    and_cache_profile68.find_nanoseconds += elapsed;
    and_cache_profile68.find_misses += !found;
    if (and_profile_top68) and_profile_top68->child_find_nanoseconds += elapsed;
  }
  return found;
}

static inline robdd and_(robdd a, robdd b);

static inline robdd and_body68(robdd a, robdd b) {
  if (allocation_failed68) return robdd_of_table(0);
  if (a.i == table && b.i == table) return robdd_of_table(a.r.table & b.r.table);
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table)) return false;
  if (a.i == table && a.r.table == UINT64_MAX) { retain(b); return b; }
  if (b.i == table && b.r.table == UINT64_MAX) { retain(a); return a; }
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary) {
    if (a.not != b.not) return false;
    retain(a); return a;
  }
  struct and_key68 key = and_key68(a, b);
  robdd out;
  if (findInCacheAnd(&out, key)) return out;
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = a.r.binary->true; fa = a.r.binary->false;
    if (a.not) { ta = not(ta); fa = not(fa); }
  }
  if (vb == var) {
    tb = b.r.binary->true; fb = b.r.binary->false;
    if (b.not) { tb = not(tb); fb = not(fb); }
  }
  robdd t = and_(ta, tb), f = and_(fa, fb);
  out = make(var, t, f);
  release(t); release(f);
  and_insert68(key, out);
  return out;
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

static void and_create_caches() {
  if (created_and_cache++ != 0) return;
  uint64_t started = profile_now_nanoseconds68();
  ++and_cache_profile68.create_calls;
  if (and_cache_context_remove68) ++and_cache_profile68.create_in_remove_calls;
  if (!and_configure68()) allocation_failed68 = 1;
  uint64_t elapsed = profile_now_nanoseconds68() - started;
  and_cache_profile68.create_nanoseconds += elapsed;
  if (and_cache_context_remove68) and_cache_profile68.create_in_remove_nanoseconds += elapsed;
}
static void and_remove_caches() {
  assert(created_and_cache > 0);
  if (--created_and_cache != 0) return;
  ++and_cache_profile68.remove_calls;
  if (and_cache_context_remove68) ++and_cache_profile68.remove_in_remove_calls;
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
  if (!torelease && n) { allocation_failed68 = 1; return false; }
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

/* Quantify table bits by ORing co-factors, then repeating the merged half. */
static uint64_t and_exists_table68(uint64_t value) {
  for (int var = 0; var < 6; ++var) {
    if (and_exists_quantified68(var)) {
      unsigned shift = 1u << var;
      uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
      uint64_t merged = (value | (value >> shift)) & mask;
      value = merged | (merged << shift);
    }
  }
  return value;
}
static robdd and_exists_rec68(robdd a, robdd b) {
  if (allocation_failed68) return false;
  if ((a.i == table && !a.r.table) || (b.i == table && !b.r.table)) return false;
  if (a.i == table && b.i == table) return robdd_of_table(and_exists_table68(a.r.table & b.r.table));
  if (a.i == binary && b.i == binary && a.r.binary == b.r.binary && a.not != b.not) return false;
  int va = a.i == table ? 5 : robdd_var(a.r.binary);
  int vb = b.i == table ? 5 : robdd_var(b.r.binary);
  int var = va > vb ? va : vb;
  if (!and_exists_below68[var]) return and_(a, b);
  struct and_key68 key = and_key68(a, b);
  robdd out;
  if (result_cache_find68(&and_exists_cache68, key, &out)) return out;
  robdd ta = a, fa = a, tb = b, fb = b;
  if (va == var) {
    ta = a.r.binary->true; fa = a.r.binary->false;
    if (a.not) { ta = not(ta); fa = not(fa); }
  }
  if (vb == var) {
    tb = b.r.binary->true; fb = b.r.binary->false;
    if (b.not) { tb = not(tb); fb = not(fb); }
  }
  robdd t = and_exists_rec68(ta, tb), f = and_exists_rec68(fa, fb);
  out = and_exists_quantified68(var) ? or(t, f) : make(var, t, f);
  release(t); release(f);
  result_cache_insert68(&and_exists_cache68, key, out);
  return out;
}
static robdd and_exists(robdd a, robdd b) {
  assert(and_exists_vars_ready68);
  and_create_caches();
  if (!and_exists_configure68()) allocation_failed68 = 1;
  robdd out = and_exists_rec68(a, b);
  and_remove_caches();
  return out;
}

/* Local count cache: the root keeps all pointer keys alive. */
struct count_key68 { const struct robdd_s *node; int count_true; };
static uint64_t count_hash68(struct count_key68 k) {
  return hash_pair68((uintptr_t)k.node, k.count_true);
}
static int count_equal68(struct count_key68 a, struct count_key68 b) {
  return a.node == b.node && a.count_true == b.count_true;
}
KHASH_INIT(count68, struct count_key68, uint64_t, 1, count_hash68, count_equal68)
struct count_positions_cache68 { khash_t(count68) *h; };
static int count_positions_cache_find68(struct count_positions_cache68 *c,
    const struct robdd_s *node, int count_true, uint64_t *out) {
  if (!c->h) return 0;
  khiter_t k = kh_get(count68, c->h, ((struct count_key68){node, count_true}));
  if (k == kh_end(c->h)) return 0;
  *out = kh_value(c->h, k); return 1;
}
static void count_positions_cache_insert68(struct count_positions_cache68 *c,
    const struct robdd_s *node, int count_true, uint64_t count) {
  if (!c->h) c->h = kh_init(count68);
  if (!c->h) return;
  int added;
  khiter_t k = kh_put(count68, c->h, ((struct count_key68){node, count_true}), &added);
  if (added >= 0) kh_value(c->h, k) = count;
}

/* An explicit domain can omit unused indices, including table variables.
   levels[v] is the number of requested variables with index <= v. Extra
   variables above 255 are allowed: they only multiply the final count. */
struct count_domain68 {
  size_t levels[256];
  unsigned char present[256];
  int missing;
};
static uint64_t count_shift68(uint64_t value, size_t shift) {
  return shift >= 64 ? 0 : value << shift;
}

static uint64_t count_positions_cached68(robdd a, int countTrue,
    struct count_positions_cache68 *cache, struct count_domain68 *domain) {
  if (domain && domain->missing) return 0;
  if (a.i == table) {
    if (domain) {
      for (int v = 0; v < 6; ++v) {
        unsigned shift = 1u << v;
        uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
        if (!domain->present[v] && ((a.r.table ^ (a.r.table >> shift)) & mask)) {
          domain->missing = 1;
          return 0;
        }
      }
    }
    uint64_t count = countTrue ? __builtin_popcountll(a.r.table) :
                                64 - __builtin_popcountll(a.r.table);
    /* Every omitted independent table variable doubles the raw popcount. */
    return domain ? count >> (6 - domain->levels[5]) : count;
  }
  int var = robdd_var(a.r.binary);
  if (domain && !domain->present[var]) { domain->missing = 1; return 0; }
  if (a.not) countTrue = !countTrue;
  uint64_t cached;
  if (count_positions_cache_find68(cache, a.r.binary, countTrue, &cached))
    return cached;
  uint64_t t = count_positions_cached68(a.r.binary->true, countTrue, cache, domain);
  uint64_t f = count_positions_cached68(a.r.binary->false, countTrue, cache, domain);
  if (domain && domain->missing) return 0;
  int vt = a.r.binary->true.i == table ? 5 : robdd_var(a.r.binary->true.r.binary);
  int vf = a.r.binary->false.i == table ? 5 : robdd_var(a.r.binary->false.r.binary);
  assert(var > vt && var > vf);
  size_t level = domain ? domain->levels[var] : (size_t)var + 1;
  size_t lt = domain ? domain->levels[vt] : (size_t)vt + 1;
  size_t lf = domain ? domain->levels[vf] : (size_t)vf + 1;
  cached = count_shift68(t, level - lt - 1) + count_shift68(f, level - lf - 1);
  count_positions_cache_insert68(cache, a.r.binary, countTrue, cached);
  return cached;
}

static uint64_t count_positions(robdd a, int countTrue) {
  struct count_positions_cache68 cache = {0};
  uint64_t count = count_positions_cached68(a, countTrue, &cache, NULL);
  kh_destroy(count68, cache.h);
  return count;
}

/* Returns false only if a supported variable is absent from the domain.
   khash allocation failures simply skip optional memoization. */
static int count_positions_domain68(robdd a, const int *vars, size_t nvars,
                                   uint64_t *out) {
  struct count_domain68 domain = {0};
  size_t remaining = nvars;
  for (int v = 0; v < 256; ++v) {
    if (remaining && vars[remaining - 1] == v) {
      domain.present[v] = 1;
      --remaining;
    }
    domain.levels[v] = nvars - remaining;
  }
  struct count_positions_cache68 cache = {0};
  uint64_t count = count_positions_cached68(a, 1, &cache, &domain);
  kh_destroy(count68, cache.h);
  if (domain.missing) return 0;
  int top = a.i == table ? 5 : robdd_var(a.r.binary);
  *out = count_shift68(count, nvars - domain.levels[top]);
  return 1;
}
