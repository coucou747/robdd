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
  "findInCacheAnd_probes"; "findInCacheAnd_max_chain"; "findInCacheAnd_misses"
|]
let c68_profile_reset = C_native.c68_profile_reset
let c68_profile_snapshot = C_native.c68_profile_snapshot

let ocaml_remove_profile_reset = Complemented_core.remove_profile_reset
let ocaml_remove_profile_stop = Complemented_core.remove_profile_stop
let ocaml_remove_profile_snapshot = Complemented_core.remove_profile_snapshot
