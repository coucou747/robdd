#ifndef ROBDD_BACKEND_H
#define ROBDD_BACKEND_H
#include <stdint.h>
#include <stddef.h>
struct robdd_key { int kind; uintptr_t pointer; uint64_t bits; int negated; };
enum robdd_count_status { COUNT_OK, COUNT_MISSING_VARIABLE, COUNT_OUT_OF_MEMORY };
struct robdd_backend {
  void *(*constant)(int);
  void *(*node)(int, const void *, const void *);
  int (*top)(const void *);
  int (*children)(const void *, void **, void **);
  void (*release)(void *);
  struct robdd_key (*key)(const void *);
  /* Égalité des fonctions canoniques, cohérente avec la clé de hachage. */
  int (*equal)(const void *, const void *);
  /* Chaque opérateur renvoie une référence appartenant à l'appelant. */
  void *(*negate)(const void *);
  void *(*conjunction)(const void *, const void *);
  void *(*disjunction)(const void *, const void *);
  /* Conjonction de plusieurs valeurs. L'opérateur rend une référence neuve. */
  void *(*multi_conjunction)(const void *const *, size_t);
  /* Transformations optionnelles natives ; elles rendent une nouvelle boîte. */
  void *(*remove_variables)(const void *, const int *, size_t);
  /* Renvoie le support original trié, utile pour reconstruire les métadonnées OCaml. */
  int (*rename_variables)(const void *, const int *, const int *, size_t,
                          void **, int **, size_t *);
  /* Comptage spécialisé optionnel, sans boîtes temporaires pour les enfants.
     Même contrat de variables et d'arithmétique que robdd_count. */
  enum robdd_count_status (*count)(const void *, const int *, size_t, uintptr_t *);
  void *(*and_exists)(const void *, const void *, const int *, size_t);
  void *(*polarity_flip)(const void *, const int *, size_t);
  /* Optional destructor for rename support buffers; NULL means free(). */
  void (*free_support)(int *);
};
static void *robdd_multi_and_fallback(const struct robdd_backend *backend,
                                       const void *const *values, size_t length) {
  void *result;
  size_t i;
  if (length == 0) return NULL;
  if (length == 1) return backend->conjunction(values[0], values[0]);
  result = backend->conjunction(values[0], values[1]);
  if (!result) return NULL;
  for (i = 2; i < length; ++i) {
    void *next = backend->conjunction(result, values[i]);
    backend->release(result);
    if (!next) return NULL;
    result = next;
  }
  return result;
}
/* Compte les affectations sur des indices strictement décroissants. Les
   résultats suivent l'arithmétique modulaire des entiers OCaml. */
enum robdd_count_status robdd_count(const struct robdd_backend *, const void *,
                                    const int *, size_t, uintptr_t *);
enum robdd_count_status backend_68mt_count_exact(const void *, const int *, size_t, char *, uintptr_t *);
void *backend_68mt_swap_adjacent(const void *);
void *backend_68mt_exists_flip(const void *,const void *,const int *,size_t,const uint64_t *);
enum robdd_count_status backend_68mt_count_nodes(const void *, uintptr_t *);
/* Les six variables de poids faible sont encodées dans la table. */
static int table_top(uint64_t t) {
  int v;
  for (v = 5; v >= 0; --v) {
    unsigned shift = 1u << v;
    uint64_t mask = UINT64_MAX / ((UINT64_C(1) << shift) + 1);
    if (((t ^ (t >> shift)) & mask) != 0) return v;
  }
  return -1;
}
static uint64_t table_branch(uint64_t t, int v, int value) {
  uint64_t result = 0;
  unsigned i, bit = 1u << v;
  for (i = 0; i < 64; ++i) {
    unsigned source = value ? i | bit : i & ~bit;
    if ((t >> source) & UINT64_C(1)) result |= UINT64_C(1) << i;
  }
  return result;
}
#endif
