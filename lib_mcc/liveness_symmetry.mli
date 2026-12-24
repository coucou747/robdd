(** Representatives of transition obligations under certified Petri automorphisms. *)
val representatives : check:(unit -> unit) -> Petri.t -> string list
