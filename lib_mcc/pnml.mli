(** Parse P/T PNML with checked identifiers and sparse arcs. *)

type transition_arcs = {
  id : string;
  mutable pre : Petri.Arcs.arcs;
  mutable post : Petri.Arcs.arcs;
}

(** Parse the supplied model and validate its structural representation. *)
val parse : string -> Petri.t
