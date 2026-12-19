#include "c68/backend_68.h"
#include "common/table.h"
/* Les deux variantes compilent la même implémentation avec un allocateur différent. */
#ifdef B68_NOALLOC
#define NOMALLOC
#endif
#include "c68/engine.inc"
#include <limits.h>
#include <stdint.h>
#ifdef B68_NOALLOC
void backend_68_noalloc_cache_profile_reset(void) {
  and_cache_profile68 = (struct and_cache_profile){0};
  and_function_profile_enabled68 = 1;
}
void backend_68_noalloc_cache_profile_snapshot(uint64_t *out) {
  out[0] = and_cache_profile68.create_calls;
  out[1] = and_cache_profile68.create_nanoseconds;
  out[2] = and_cache_profile68.remove_calls;
  out[3] = and_cache_profile68.remove_nanoseconds;
  out[4] = and_cache_profile68.create_in_remove_calls;
  out[5] = and_cache_profile68.create_in_remove_nanoseconds;
  out[6] = and_cache_profile68.remove_in_remove_calls;
  out[7] = and_cache_profile68.remove_in_remove_nanoseconds;
  out[8] = and_cache_profile68.and_calls;
  out[9] = and_cache_profile68.and_inclusive_nanoseconds;
  out[10] = and_cache_profile68.and_exclusive_nanoseconds;
  out[11] = and_cache_profile68.find_calls;
  out[12] = and_cache_profile68.find_nanoseconds;
  out[13] = and_cache_profile68.find_probes;
  out[14] = and_cache_profile68.find_max_probes;
  out[15] = and_cache_profile68.find_misses;
}
#else
void backend_68_cache_profile_reset(void) {
  and_cache_profile68 = (struct and_cache_profile){0};
  and_function_profile_enabled68 = 1;
}
void backend_68_cache_profile_snapshot(uint64_t *out) {
  out[0] = and_cache_profile68.create_calls;
  out[1] = and_cache_profile68.create_nanoseconds;
  out[2] = and_cache_profile68.remove_calls;
  out[3] = and_cache_profile68.remove_nanoseconds;
  out[4] = and_cache_profile68.create_in_remove_calls;
  out[5] = and_cache_profile68.create_in_remove_nanoseconds;
  out[6] = and_cache_profile68.remove_in_remove_calls;
  out[7] = and_cache_profile68.remove_in_remove_nanoseconds;
  out[8] = and_cache_profile68.and_calls;
  out[9] = and_cache_profile68.and_inclusive_nanoseconds;
  out[10] = and_cache_profile68.and_exclusive_nanoseconds;
  out[11] = and_cache_profile68.find_calls;
  out[12] = and_cache_profile68.find_nanoseconds;
  out[13] = and_cache_profile68.find_probes;
  out[14] = and_cache_profile68.find_max_probes;
  out[15] = and_cache_profile68.find_misses;
}
#endif

#ifdef B68_NOALLOC
#define CACHE_CONFIG68 backend_68_noalloc_cache_config
#define CACHE_STATS68 backend_68_noalloc_cache_stats
#define CACHE_CLEAR68 backend_68_noalloc_cache_clear
#else
#define CACHE_CONFIG68 backend_68_cache_config
#define CACHE_STATS68 backend_68_cache_stats
#define CACHE_CLEAR68 backend_68_cache_clear
#endif
int CACHE_CONFIG68(void) {
  return memory_configure68();
}
void CACHE_CLEAR68(void) {
  assert(created_and_cache == 0);
  and_clear68();
  result_cache_clear68(&and_exists_cache68);
  result_cache_clear68(&polarity_flip_cache68);
}
static void result_cache_stats68(const struct result_cache68 *c, uint64_t *out) {
  out[0] = c->new_generation ? kh_size(c->new_generation) : 0;
  out[1] = c->old_generation ? kh_size(c->old_generation) : 0;
  out[2] = c->hits_new;
  out[3] = c->hits_old;
  out[4] = c->misses;
  out[5] = c->promotions;
  out[6] = c->rotations;
  out[7] = live_nodes68;
}
void CACHE_STATS68(uint64_t *out) {
  result_cache_stats68(&and_cache68, out);
}
#ifdef B68_NOALLOC
void backend_68_noalloc_and_exists_cache_stats(uint64_t *out)
#else
void backend_68_and_exists_cache_stats(uint64_t *out)
#endif
{
  result_cache_stats68(&and_exists_cache68, out);
  out[8] = and_exists_vars_changes68;
}

static void *constant(int x) {
  robdd *r = malloc(sizeof *r);
  if (r)
    *r = robdd_of_table(x ? UINT64_MAX : 0);
  return r;
}
static void *node(int v, const void *t, const void *f) {
  allocation_failed68 = 0;
  if (v < 0 || v > UINT8_MAX)
    return NULL;
  robdd *r = malloc(sizeof *r);
  if (r) {
    *r = make(v, *(const robdd *)t, *(const robdd *)f);
    if (allocation_failed68) {
      release(*r);
      free(r);
      return NULL;
    }
  }
  return r;
}
static int top(const void *p) {
  const robdd *r = p;
  return r->i == table ? table_top(r->r.table) : robdd_var(r->r.binary);
}
static int children(const void *p, void **t, void **f) {
  const robdd *r = p;
  robdd *a = malloc(sizeof *a), *b = malloc(sizeof *b);
  if (!a || !b) {
    free(a);
    free(b);
    *t = *f = NULL;
    return 0;
  }
  if (r->i == table) {
    int v = table_top(r->r.table);
    *a = robdd_of_table(table_branch(r->r.table, v, 1));
    *b = robdd_of_table(table_branch(r->r.table, v, 0));
  } else {
    *a = r->r.binary->true;
    *b = r->r.binary->false;
    if (r->not ) {
      *a = not(*a);
      *b = not(*b);
    }
    retain(*a);
    retain(*b);
  }
  *t = a;
  *f = b;
  return 1;
}
static void destroy(void *p) {
  if (p) {
    release(*(robdd *)p);
    free(p);
  }
}
static int equal(const void *a, const void *b) {
  return robdd_eq(*(const robdd *)a, *(const robdd *)b);
}
static struct robdd_key key(const void *p) {
  const robdd *r = p;
  struct robdd_key k = {r->i == table ? 0 : 1, 0, 0, 0};
  if (r->i == table)
    k.bits = r->r.table;
  else {
    k.pointer = (uintptr_t)r->r.binary;
    k.negated = !!r->not ;
  }
  return k;
}
static void init_terminals(void) {
  true = robdd_of_table(UINT64_MAX);
  false = robdd_of_table(0);
}
static void *negate(const void *a) {
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = not(*(const robdd *)a);
    retain(*r);
  }
  return r;
}
static void *conjunction(const void *a, const void *b) {
  allocation_failed68 = 0;
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = and(*(const robdd *)a, *(const robdd *)b);
    if (allocation_failed68) {
      release(*r);
      free(r);
      return NULL;
    }
  }
  return r;
}
static void *disjunction(const void *a, const void *b) {
  allocation_failed68 = 0;
  robdd *r = malloc(sizeof *r);
  if (r) {
    init_terminals();
    *r = or (*(const robdd *)a, *(const robdd *)b);
    if (allocation_failed68) {
      release(*r);
      free(r);
      return NULL;
    }
  }
  return r;
}
static void *multi_conjunction(const void *const *values, size_t n) {
  robdd *args;
  robdd result;
  size_t i;
  if (!n || n > (size_t)INT_MAX || n > SIZE_MAX / sizeof(*args))
    return NULL;
  args = malloc(n * sizeof(*args));
  if (!args)
    return NULL;
  for (i = 0; i < n; ++i)
    args[i] = *(const robdd *)values[i];
  init_terminals();
  allocation_failed68 = 0;
  result = multi_and(args, (int)n);
  free(args);
  if (allocation_failed68) {
    release(result);
    return NULL;
  }
  robdd *out = malloc(sizeof(*out));
  if (!out) {
    release(result);
    return NULL;
  }
  *out = result;
  return out;
}

#include "c68/transforms.inc"

static void *and_exists_native(const void *a, const void *b, const int *vars, size_t count) {
  robdd *out = malloc(sizeof(*out));
  if (!out)
    return NULL;
  allocation_failed68 = 0;
  init_terminals();
  setcachevars_andexists(vars, count);
  *out = and_exists(*(const robdd *)a, *(const robdd *)b);
  if (allocation_failed68) {
    release(*out);
    free(out);
    return NULL;
  }
  return out;
}

static void *polarity_flip_native(const void *root, const int *vars, size_t count) {
  robdd *out = malloc(sizeof(*out));
  if (!out)
    return NULL;
  allocation_failed68 = 0;
  setcachevars_polarity_flip68(vars, count);
  *out = polarity_flip_rec68(*(const robdd *)root);
  if (allocation_failed68) {
    release(*out);
    free(out);
    return NULL;
  }
  return out;
}

static enum robdd_count_status count_native(const void *root, const int *vars, size_t nvars,
                                            uintptr_t *out) {
  uint64_t count;
  if (!count_positions_domain68(*(const robdd *)root, vars, nvars, &count))
    return COUNT_MISSING_VARIABLE;
  *out = (uintptr_t)count;
  return COUNT_OK;
}

#ifdef B68_NOALLOC
#define B68_BACKEND backend_68_noalloc
#else
#define B68_BACKEND backend_68
#endif
const struct robdd_backend B68_BACKEND = {
    .constant = constant,
    .node = node,
    .top = top,
    .children = children,
    .release = destroy,
    .key = key,
    .equal = equal,
    .negate = negate,
    .conjunction = conjunction,
    .disjunction = disjunction,
    .multi_conjunction = multi_conjunction,
    .remove_variables = remove_variables_native,
    .rename_variables = rename_variables_native,
    .count = count_native,
    .and_exists = and_exists_native,
    .polarity_flip = polarity_flip_native,
};

#undef B68_BACKEND
