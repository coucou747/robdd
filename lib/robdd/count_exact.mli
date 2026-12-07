(* A node is counted once over its own suffix of the variable universe.
   Skipped variables scale edges, rather than creating (node,position) entries. *)
module Make (V : Intf.Variable) (N : sig
  type t
  type key
  val key : t -> key
  val view : t -> [ `Terminal of bool | `Node of V.t * t * t ]
end) : sig
  val count_with_limits : check:(unit -> unit) -> max_entries:int -> V.t list -> N.t -> string
  val count : V.t list -> N.t -> string
end
