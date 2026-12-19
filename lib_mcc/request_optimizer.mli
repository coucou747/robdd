(** Type-preserving simplification of request expressions. *)

(** Simplify using the module's retained checked facts. *)
val simplify :
  'a Request_ast.request -> 'a Request_ast.request
