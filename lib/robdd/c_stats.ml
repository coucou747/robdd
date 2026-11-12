(** Nombre de poignées natives encore détenues par des valeurs OCaml. *)
let live_handles = C_native.live_handles

(** Nombre d'appels OCaml de construction explicite d'un nœud C. *)
let node_calls = C_native.node_calls

(** Nombre d'appels OCaml vers les stubs C, hors lecture des compteurs.
    Les callbacks de finalisation, comparaison et hachage ne sont pas inclus. *)
let external_calls = C_native.external_calls

(** Durées et appels directement dans les primitives du backend C68, hors
    marshaling des arguments et attente du verrou commun. *)
let c68_profile_operations = [|
  "constant"; "node"; "top"; "children"; "count"; "not";
  "and"; "or"; "multi_and"; "remove_variables"; "rename_variables"; "truth";
  "and_create_caches"; "and_remove_caches";
  "and_create_caches_in_remove_variables"; "and_remove_caches_in_remove_variables";
  "and_internal_inclusive"; "and_internal_exclusive"; "findInCacheAnd";
  "findInCacheAnd_probes"; "findInCacheAnd_max_chain"; "findInCacheAnd_misses"; "and_exists"
|]
let c68_profile_reset = C_native.c68_profile_reset
let c68_profile_snapshot = C_native.c68_profile_snapshot

let ocaml_remove_profile_reset = Complemented_core.remove_profile_reset
let ocaml_remove_profile_stop = Complemented_core.remove_profile_stop
let ocaml_remove_profile_snapshot = Complemented_core.remove_profile_snapshot

(** Le cache AND persiste entre les opérations ; les scopes du profil historique
    ne correspondent plus à des vidages. Les compteurs ci-dessous sont cumulatifs. *)
type c68_backend = C68 | C68_noalloc
type c68_cache_stats = {
  new_size : int64; old_size : int64;
  hits_new : int64; hits_old : int64; misses : int64;
  promotions : int64; rotations : int64; live_nodes : int64;
}

(** Vide les caches AND et AndExists sous le verrou natif, sans invalider les racines. *)
let c68_cache_clear backend = C_native.c68_cache_clear (backend = C68_noalloc)
let cache_stats_of_array a =
  { new_size = a.(0); old_size = a.(1); hits_new = a.(2); hits_old = a.(3);
    misses = a.(4); promotions = a.(5); rotations = a.(6); live_nodes = a.(7) }
let c68_cache_stats backend =
  cache_stats_of_array (C_native.c68_cache_stats (backend = C68_noalloc))

type c68_and_exists_stats = {
  cache : c68_cache_stats;
  variable_set_changes : int64;
}
let c68_and_exists_cache_stats backend =
  let a = C_native.c68_and_exists_cache_stats (backend = C68_noalloc) in
  { cache = cache_stats_of_array a; variable_set_changes = a.(8) }
