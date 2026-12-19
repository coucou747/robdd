static uint64_t table_false = 0;
static uint64_t table_true = -1;

static inline uint64_t table_truevar(char v) {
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

static inline uint64_t table_and(uint64_t a, uint64_t b) {
  return a & b;
}

static inline uint64_t table_or(uint64_t a, uint64_t b) {
  return a | b;
}

static inline uint64_t table_not(uint64_t a) {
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
union robdd_s_list {
  struct robdd_s robdd;
  union robdd_s_list *next;
};
static union robdd_s_list *free_robdds = NULL;
static struct robdd_s *malloc_robdd_s() {
  if (free_robdds == NULL) {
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
    if (!li)
      return NULL;
    for (i = 0; i < n - 1; i++) {
      li[i].next = li + 1 + i;
    }
    li[n - 1].next = NULL;
    free_robdds = li;
  }
  struct robdd_s *p = &free_robdds->robdd;
  free_robdds = free_robdds->next;
  return p;
}

static void free_robdd_s(struct robdd_s *p) {
  union robdd_s_list *a = (union robdd_s_list *)p;
  a->next = free_robdds;
  free_robdds = a;
}

#else

/* Nodes have a known size: avoid a per-node tracking header so the native
   allocation remains 40 bytes. Tables and reserve blocks use sized headers. */
static void free_robdd_s(struct robdd_s *p) {
  assert(memory_used68 >= sizeof(*p));
  memory_used68 -= sizeof(*p);
  free(p);
}
static struct robdd_s *malloc_robdd_s() {
  for (int attempt = 0; attempt < 2; ++attempt) {
    if (memory_configure68() && memory_used68 <= memory_limit68 &&
        sizeof(struct robdd_s) <= memory_limit68 - memory_used68) {
      struct robdd_s *p = malloc(sizeof(*p));
      if (p) {
        memory_used68 += sizeof(*p);
        return p;
      }
    }
    if (!attempt)
      memory_reclaim68();
  }
  return NULL;
}

#endif

typedef struct robdd_i robdd;

/* Never recycled, including with NOMALLOC. Keep the compact 40-byte node. */
static uint64_t global_uid = 0, live_nodes68;
static int allocation_failed68;

static robdd true, false;

static inline robdd robdd_of_table(uint64_t t) {
  robdd out;
  out.flags = 0;
  out.r.table = t;
  out.i = table;
  out.not = 0;
  return out;
}

static inline int robdd_eq(robdd a, robdd b) {
  return a.i == b.i &&
         (a.i == table ? a.r.table == b.r.table : a.r.binary == b.r.binary && !!a.not == !!b.not );
}

static inline void retain(robdd a) {
  if (a.i == binary) {
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == ROBDD68_MAX_NREF)
      abort();
    robdd_set_refcount(a.r.binary, refs + 1);
  }
}

/* Historical bucket counts retained for the hash distribution probes. */
#define LENHASH 100000
#define LENCACHEAND 10000

/* Les composantes sont mélangées séparément : notamment, les couples (a,a)
   ne doivent pas tous aboutir dans le même compartiment. */
static uint64_t hash_mix68(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static uint64_t hash_pair68(uint64_t a, uint64_t b) {
  uint64_t y = hash_mix68(b);
  return hash_mix68(a) ^ ((y << 1) | (y >> 63));
}

static uint64_t hash_node68(uint64_t a, uint64_t b, int var, int a_binary, int b_binary,
                            int a_not) {
  uint64_t tags = ((uint64_t)(unsigned int)var << 3) | ((uint64_t) !!a_binary << 2) |
                  ((uint64_t) !!b_binary << 1) | !!a_not;
  return hash_pair68(a, b) ^ hash_mix68(tags);
}

static uint64_t node_hash68(struct robdd_s *n) {
  robdd t = n->true, f = n->false;
  return hash_node68(t.i == table ? t.r.table : t.r.binary->uid,
                     f.i == table ? f.r.table : f.r.binary->uid, robdd_var(n), t.i == binary,
                     f.i == binary, t.not );
}
static int node_equal68(struct robdd_s *a, struct robdd_s *b) {
  return robdd_var(a) == robdd_var(b) && robdd_eq(a->true, b->true) && robdd_eq(a->false, b->false);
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
static khash_t(unique68) * tab_hash_make;

static inline void remInCache(robdd t) {
  khiter_t k = kh_get(unique68, tab_hash_make, t.r.binary);
  assert(k != kh_end(tab_hash_make));
  kh_del(unique68, tab_hash_make, k);
}

static robdd not(robdd r);

static inline robdd make(int var, robdd t, robdd f) {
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
    assert(f.i == table || robdd_var(f.r.binary) < var);
    assert(t.i == table || robdd_var(t.r.binary) < var);

    if (robdd_eq(t, f)) {
      retain(t);
      return t;
    }

    int not_;
    if ((f.i == binary && f.not ) || (f.i == table && f.r.table & 1)) {
      f = not(f);
      t = not(t);
      not_ = 1;
    } else {
      not_ = 0;
    }

    if (allocation_failed68)
      return robdd_of_table(0);
    struct robdd_s candidate;
    robdd_set_header(&candidate, var, 0);
    candidate.true = t;
    candidate.false = f;
    if (!tab_hash_make)
      tab_hash_make = kh_init(unique68);
    if (!tab_hash_make) {
      allocation_failed68 = 1;
      return robdd_of_table(0);
    }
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
    if (!out.r.binary) {
      allocation_failed68 = 1;
      return robdd_of_table(0);
    }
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

static inline void release(robdd a) {
  if (a.i == binary) {
    uint32_t refs = robdd_refcount(a.r.binary);
    if (refs == 0)
      abort();
    robdd_set_refcount(a.r.binary, refs - 1);
    if (refs == 1) {
      remInCache(a);
      --live_nodes68;
      release(a.r.binary->true);
      release(a.r.binary->false);
      free_robdd_s(a.r.binary);
      a.r.binary = NULL;
    }
  }
}

static inline robdd make_true(int var) {
  return make(var, true, false);
}

static inline robdd make_false(int var) {
  return make(var, false, true);
}
