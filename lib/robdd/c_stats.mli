(** Nombre de poignées natives encore détenues par des valeurs OCaml. *)
val live_handles : unit -> int

(** Nombre d'appels OCaml de construction explicite d'un nœud C. *)
val node_calls : unit -> int

(** Nombre d'appels OCaml vers les stubs C, hors lecture des compteurs et
    callbacks de finalisation, comparaison et hachage. *)
val external_calls : unit -> int

val c68_profile_operations : string array
val c68_profile_reset : unit -> unit
val c68_profile_snapshot : unit -> int64 array

val ocaml_remove_profile_reset : unit -> unit
val ocaml_remove_profile_stop : unit -> unit
val ocaml_remove_profile_snapshot : unit -> int64 array

type c68_backend = C68 | C68_noalloc

type c68_cache_stats = private {
  new_size : int64;
  old_size : int64;
  hits_new : int64;
  hits_old : int64;
  misses : int64;
  promotions : int64;
  rotations : int64;
  live_nodes : int64;
}

type c68_and_exists_stats = private {
  cache : c68_cache_stats;
  variable_set_changes : int64;
}

(** Vide les caches AND et AndExists sous le verrou natif, sans invalider les racines. *)
val c68_cache_clear : c68_backend -> unit
val c68_cache_stats : c68_backend -> c68_cache_stats
val c68_and_exists_cache_stats : c68_backend -> c68_and_exists_stats
