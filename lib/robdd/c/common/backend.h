#ifndef ROBDD_BACKEND_H
#define ROBDD_BACKEND_H
#include <stdint.h>
#include <stddef.h>
struct robdd_key {
  int kind;
  uintptr_t pointer;
  uint64_t bits;
  int negated;
};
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
  int (*rename_variables)(const void *, const int *, const int *, size_t, void **, int **,
                          size_t *);
  /* Comptage spécialisé optionnel, sans boîtes temporaires pour les enfants.
     Même contrat de variables et d'arithmétique que robdd_count. */
  enum robdd_count_status (*count)(const void *, const int *, size_t, uintptr_t *);
  void *(*and_exists)(const void *, const void *, const int *, size_t);
  void *(*polarity_flip)(const void *, const int *, size_t);
  /* Optional destructor for rename support buffers; NULL means free(). */
  void (*free_support)(int *);
};
/* Numeric identities are shared with C_native/C_adapter; keep this order. */
enum robdd_backend_id {
  ROBDD_SIMPLE = 0,
  ROBDD_C64 = 1,
  ROBDD_C65 = 2,
  ROBDD_C66 = 3,
  ROBDD_C67 = 4,
  ROBDD_C68 = 5,
  ROBDD_C68_NOALLOC = 6,
  ROBDD_C68MT = 7,
  ROBDD_BACKEND_COUNT
};

extern const struct robdd_backend backend_simple, backend_64, backend_65, backend_66, backend_67,
    backend_68, backend_68_noalloc, backend_68mt;

/* Compte les affectations sur des indices strictement décroissants. Les
   résultats suivent l'arithmétique modulaire des entiers OCaml. */
enum robdd_count_status robdd_count(const struct robdd_backend *, const void *, const int *, size_t,
                                    uintptr_t *);
#endif
