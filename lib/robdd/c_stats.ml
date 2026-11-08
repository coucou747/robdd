(** Nombre de poignées natives encore détenues par des valeurs OCaml. *)
let live_handles = C_native.live_handles

(** Nombre d'appels OCaml de construction explicite d'un nœud C. *)
let node_calls = C_native.node_calls
