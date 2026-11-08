#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include "prefix_65.h"
#include "cache_test_65_src.h"
#include "unprefix_65.h"

static void check(int condition, const char *message) {
  if (!condition) caml_failwith(message);
}

static size_t cached_nodes(void) {
  size_t count = 0, i;
  for (i = 0; i < CACHE_SIZE_65; i++) {
    struct robdd *p;
    for (p = node_cache[i]; p != NULL; p = p->r.binary.cache_next) count++;
  }
  return count;
}

CAMLprim value caml_test_c65_cache(value unit) {
  CAMLparam1(unit);
  struct robdd *yes1, *no1, *yes2, *no2, *a, *b, *again;
  int *seen, first = 0, second = 0, var;
  size_t before = cached_nodes();

  yes1 = b65_robdd_of_table(UINT64_MAX); no1 = b65_robdd_of_table(0);
  yes2 = b65_robdd_of_table(UINT64_MAX); no2 = b65_robdd_of_table(0);
  check(yes1 && no1 && yes2 && no2, "allocation des feuilles");
  check(yes1 != yes2 && no1 != no2, "feuilles distinctes");
  again = b65_make(6, yes1, yes2);
  check(again == yes1 && cached_nodes() == before, "réduction de branches égales");
  b65_release(again);
  a = b65_make(6, yes1, no1);
  b = b65_make(6, yes2, no2);
  check(a && b && a == b, "partage par valeur des feuilles");
  check(a->nref == 2 && cached_nodes() == before + 1, "références du cache");
  b65_release(yes2); b65_release(no2);
  b65_release(a);
  check(b->nref == 1 && cached_nodes() == before + 1, "nœud encore vivant");
  again = b65_make(6, yes1, no1);
  check(again == b && b->nref == 2, "réutilisation après libération partielle");
  b65_release(b); b65_release(again);
  check(cached_nodes() == before, "retrait après dernière référence");

  /* Trouver deux clés distinctes dans le même compartiment et vérifier le
     retrait d'un nœud situé derrière un autre dans la chaîne de collisions. */
  seen = calloc(CACHE_SIZE_65, sizeof(*seen));
  check(seen != NULL, "allocation du test de collision");
  for (var = 6; var < 6 + CACHE_SIZE_65 + 1; var++) {
    size_t h = node_hash(var, yes1, no1);
    if (seen[h]) { first = seen[h]; second = var; break; }
    seen[h] = var;
  }
  free(seen);
  check(first && second && first != second, "recherche de collision");
  a = b65_make(first, yes1, no1);
  b = b65_make(second, yes1, no1);
  check(a && b && a != b && cached_nodes() == before + 2, "clés en collision");
  again = b65_make(first, yes1, no1);
  check(again == a, "recherche au fond de la chaîne");
  b65_release(again); b65_release(a);
  check(cached_nodes() == before + 1, "retrait au fond de la chaîne");
  again = b65_make(second, yes1, no1);
  check(again == b, "chaîne valide après retrait");
  b65_release(b); b65_release(again);
  b65_release(yes1); b65_release(no1);
  check(cached_nodes() == before, "cache vide après libération");
  CAMLreturn(Val_unit);
}
