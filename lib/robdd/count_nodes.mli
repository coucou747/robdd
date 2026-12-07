(** Generic cached traversal of physical decision nodes. Keys must identify
    physical nodes independently of complemented edges; leaves return [None].
    The visited cache is local to one call and is released afterwards. *)
module Make (Graph : sig
  type t
  type key
  val key : t -> key option
  val children : t -> t * t
end) : sig
  val count_nodes_with_check : check:(unit -> unit) -> Graph.t -> int
  val count_nodes : Graph.t -> int
end
