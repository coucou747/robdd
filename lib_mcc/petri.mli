(** Sparse P/T incidence and concrete firing semantics. Place and transition indices are array
    indices. Timeouts are durations in seconds; deadlines are absolute wall-clock times. A
    supplied [check] remains the caller's cancellation hook. *)

type place = { id : string; initial : Z.t; }
module Arcs = Petri_reduction.Net
type transition =
  Arcs.transition = {
  id : string;
  pre : Arcs.arcs;
  post : Arcs.arcs;
  delta : Arcs.arcs;
}
type t = {
  places : place array;
  transitions : transition array;
  metadata : Xml.t list;
}

(** Convert a P/T net to the shared reduction engine's sparse incidence representation. *)
val reduction_net : t -> Petri_reduction.Net.t

(** Return the initial marking in place-array order. *)
val initial : t -> Z.t array

(** Compute the union of event predecessors, respecting any source restriction. *)
val pre : transition -> int -> Z.t

(** Read the signed sparse transition delta at a place. *)
val delta : transition -> int -> Z.t

(** Whether a transition reads or writes the given original place. *)
val touches : transition -> int -> bool

(** Construct sparse exact arcs and deltas from dense pre/post arrays. *)
val transition_of_arrays :
  string -> Z.t array -> Z.t array -> Arcs.transition

(** Test the input-arc inequalities against a marking. *)
val enabled : transition -> Z.t array -> bool

(** Over a topological prefix, total arrivals bound both the live tokens and the total
    consumption of each place over any execution. *)
val acyclic_bounds : check:(unit -> unit) -> t -> Z.t array option

(** Return producer/consumer indices only when all places satisfy the unit marked-graph
    conditions. *)
val unit_marked_graph :
  check:(unit -> unit) -> t -> (int array * int array) option

(** Check unit marked graph for the supplied representation. *)
val is_unit_marked_graph : check:(unit -> unit) -> t -> bool

(** With only unguarded unit moves on a strongly connected place graph, any token can reach any
    place independently of the other tokens. *)
val connected_unit_transfers : check:(unit -> unit) -> t -> Z.t option

(** Before the kth firing, p holds marking[p] + (k-1) * delta[p]. The caller has already checked
    that the first firing is enabled. *)
val max_enabled_repetitions : transition -> Z.t array -> Z.t option

(** Compute seed repeated firing bounds using the checked petri representation. *)
val seed_repeated_firing_bounds :
  check:(unit -> unit) ->
  eligible:(int -> bool) -> t -> Z.t array -> Z.t array -> unit

(** Apply a transition to a marking; the caller must establish that it is enabled. *)
val fire : transition -> Z.t array -> Z.t array

(** Enumerate enabled original firings and their successor markings. *)
val successors : t -> Z.t array -> (string * Z.t array) list

(** Resolve an original place identifier to its array index. *)
val place_index : t -> string -> int

(** Read the indexed transition or resolve an original transition identifier. *)
val transition : t -> string -> transition
