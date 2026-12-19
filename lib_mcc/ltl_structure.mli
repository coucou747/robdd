(** Structural facts used to simplify LTL atoms soundly. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type t = {
  bounds : Z.t option array;
  sums : (int array * Z.t) list;
  paired : bool array;
}

(** Opposite incidence columns identify pairs that exchange tokens. After removing these pairs,
    join the remaining effects of each firing. A component with zero change on every firing
    has a conserved sum. *)
val analyze : check:(unit -> unit) -> Petri.t -> t

(** Compute affected places using the checked ltl structure representation. *)
val affected_places :
  ?ctl:bool ->
  check:(unit -> unit) ->
  Petri.t -> Property.formula list -> int list option

(** Simplify marking atoms using certified structural facts. *)
val simplify_atoms :
  check:(unit -> unit) ->
  Petri.t ->
  t -> Property.formula -> Property.formula
