/* Comptage natif partagé par les backends : les clés représentent les valeurs
   logiques (y compris les liens complémentés et les tables), pas les poignées
   temporaires allouées par children. L'appelant conserve le graphe vivant et
   tient le verrou des backends jusqu'à la libération de tous les enfants. */
#include "common/backend.h"
#include <limits.h>
#include <stdlib.h>

struct entry {
  struct robdd_key key;
  size_t position;
  uintptr_t count;
  struct entry *next;
};

struct context {
  const struct robdd_backend *backend;
  const int *vars;
  size_t nvars, capacity, size;
  struct entry **buckets;
  enum robdd_count_status status;
};

static uint64_t mix(uint64_t x) {
  x += UINT64_C(0x9e3779b97f4a7c15);
  x = (x ^ (x >> 30)) * UINT64_C(0xbf58476d1ce4e5b9);
  x = (x ^ (x >> 27)) * UINT64_C(0x94d049bb133111eb);
  return x ^ (x >> 31);
}

static size_t hash_key(struct robdd_key key, size_t position, size_t capacity) {
  uint64_t h = mix((uint64_t)key.pointer) ^ mix(key.bits + UINT64_C(0x12345678));
  h ^= mix((uint64_t)(unsigned)key.kind * 2 + !!key.negated);
  h ^= mix((uint64_t)position);
  return (size_t)h & (capacity - 1);
}

static int equal_key(struct robdd_key a, struct robdd_key b) {
  return a.kind == b.kind && a.pointer == b.pointer && a.bits == b.bits && a.negated == b.negated;
}

static int grow(struct context *ctx) {
  size_t i, capacity = ctx->capacity ? ctx->capacity * 2 : 1024;
  struct entry **buckets;
  if (capacity < ctx->capacity || capacity > SIZE_MAX / sizeof(*buckets))
    return 0;
  buckets = calloc(capacity, sizeof(*buckets));
  if (!buckets)
    return 0;
  for (i = 0; i < ctx->capacity; ++i) {
    struct entry *entry = ctx->buckets[i];
    while (entry) {
      struct entry *next = entry->next;
      size_t index = hash_key(entry->key, entry->position, capacity);
      entry->next = buckets[index];
      buckets[index] = entry;
      entry = next;
    }
  }
  free(ctx->buckets);
  ctx->buckets = buckets;
  ctx->capacity = capacity;
  return 1;
}

/* Les entiers OCaml utilisent un bit d'étiquette : un décalage de cette
   largeur ou plus donne zéro modulo 2^(largeur - 1). */
static uintptr_t times_power_two(uintptr_t x, size_t shift) {
  return shift >= sizeof(uintptr_t) * CHAR_BIT - 1 ? 0 : x << shift;
}

static uintptr_t count_from(struct context *ctx, const void *node, size_t pos) {
  int variable;
  size_t i, bucket;
  uintptr_t yes_count, no_count, result;
  struct robdd_key key;
  struct entry *entry;
  void *yes = NULL, *no = NULL;

  if (ctx->status != COUNT_OK)
    return 0;
  variable = ctx->backend->top(node);
  if (variable < 0) {
    key = ctx->backend->key(node);
    return key.bits ? times_power_two(1, ctx->nvars - pos) : 0;
  }
  key = ctx->backend->key(node);
  bucket = hash_key(key, pos, ctx->capacity);
  for (entry = ctx->buckets[bucket]; entry; entry = entry->next)
    if (entry->position == pos && equal_key(entry->key, key))
      return entry->count;

  i = pos;
  while (i < ctx->nvars && ctx->vars[i] > variable)
    ++i;
  if (i == ctx->nvars || ctx->vars[i] != variable) {
    ctx->status = COUNT_MISSING_VARIABLE;
    return 0;
  }
  if (!ctx->backend->children(node, &yes, &no)) {
    if (yes)
      ctx->backend->release(yes);
    if (no)
      ctx->backend->release(no);
    ctx->status = COUNT_OUT_OF_MEMORY;
    return 0;
  }
  yes_count = count_from(ctx, yes, i + 1);
  no_count = count_from(ctx, no, i + 1);
  ctx->backend->release(yes);
  ctx->backend->release(no);
  if (ctx->status != COUNT_OK)
    return 0;
  result = times_power_two(yes_count + no_count, i - pos);
  if (ctx->size >= ctx->capacity - ctx->capacity / 4 && !grow(ctx)) {
    ctx->status = COUNT_OUT_OF_MEMORY;
    return 0;
  }
  entry = malloc(sizeof(*entry));
  if (!entry) {
    ctx->status = COUNT_OUT_OF_MEMORY;
    return 0;
  }
  bucket = hash_key(key, pos, ctx->capacity);
  entry->key = key;
  entry->position = pos;
  entry->count = result;
  entry->next = ctx->buckets[bucket];
  ctx->buckets[bucket] = entry;
  ++ctx->size;
  return result;
}

enum robdd_count_status robdd_count(const struct robdd_backend *backend, const void *root,
                                    const int *vars, size_t nvars, uintptr_t *result) {
  size_t i;
  struct context ctx = {backend, vars, nvars, 0, 0, NULL, COUNT_OK};
  if (!grow(&ctx))
    return COUNT_OUT_OF_MEMORY;
  *result = count_from(&ctx, root, 0);
  for (i = 0; i < ctx.capacity; ++i) {
    struct entry *entry = ctx.buckets[i];
    while (entry) {
      struct entry *next = entry->next;
      free(entry);
      entry = next;
    }
  }
  free(ctx.buckets);
  return ctx.status;
}
