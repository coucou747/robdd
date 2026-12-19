(** Deterministic topological scheduling of the request DAG. *)

(** Coarse deterministic cost used to prioritize a request. *)
val estimate : Request_ast.packed -> int

(** Return a deterministic order using the module's scheduling or support criteria. *)
val order : Request_ast.t -> Request_ast.packed list

