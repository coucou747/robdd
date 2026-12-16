type place
type arc
type event
type plan
type marking
type unfolding
type ground_binding

val place_id : place -> string
val place_initial : place -> int
val place_strides : place -> int array
val same_place_sorts : plan -> int -> int -> bool
val arc_place : arc -> int
val arc_weight : arc -> int
val event_id : event -> string
val inputs : event -> arc list
val outputs : event -> arc list
val places : plan -> place array
val events : plan -> event array
val without_events : plan -> (string -> bool) -> plan
val coordinates : plan -> int array
val anchor_size : plan -> int
val projection_states : plan -> int
val dense_slots : plan -> Z.t
val payload_slots : plan -> Z.t
val verify_unfolding : check:(unit -> unit) -> plan -> Petri.t -> (unfolding,string) result
val lookup_binding : unfolding -> string -> ground_binding option
val binding_template : ground_binding -> int
val binding_count : unfolding -> int -> int
val binding_colors : plan -> ground_binding -> (int * int) list
val with_binding_observations : plan -> (string * ground_binding) list -> plan
val observation_ids : plan -> string list
val observation_enabled : plan -> marking -> string -> bool option

val index : string list -> (string, int) Hashtbl.t
val compile : check:(unit -> unit) -> string -> plan option
val population_candidates : check:(unit -> unit) -> Petri.t -> string -> int array array list
val initial : marking
val update : plan -> marking -> int -> int -> int -> marking
val token_total : plan -> marking -> int -> Z.t

module Symmetry : sig
  type t
  type bindings

  val create : plan -> t option
  val normalize : check:(unit -> unit) -> plan -> t -> marking -> marking
  val bindings : plan -> t -> marking -> bindings
  val anchor_class_bindings : bindings -> (int * int list) list
end

module States : sig
  type 'a t

  val create : int -> 'a t
  val add : 'a t -> marking -> 'a -> unit
  val find : 'a t -> marking -> 'a
  val mem : 'a t -> marking -> bool
  val length : 'a t -> int
end

type graph = private {
  markings : marking array;
  edge_offsets : int array;
  edge_events : int array;
  edge_targets : int array;
  rounds : int;
  complete : bool;
  expanded_count : int;
}

type traversal = {
  stored : int;
  deadlocks : int;
  rounds : int;
  complete : bool;
}

val each_successor :
  check:(unit -> unit) -> ?symmetry:Symmetry.bindings ->
  plan -> event -> marking -> (marking -> unit) -> unit

val each_marking_successor :
  check:(unit -> unit) -> ?symmetry:Symmetry.t ->
  plan -> marking -> (int -> marking -> unit) -> unit

val traverse :
  check:(unit -> unit) -> memory:int -> ?symmetry:Symmetry.t ->
  ?on_edges:(int -> (int * int) list -> unit) -> ?on_discover:(int -> unit) ->
  ?on_expansion:(int -> marking -> (int * int) list -> bool) ->
  ?on_checkpoint:(int -> int -> bool) ->
  on_marking:(int -> marking -> bool) -> on_round:(int -> int -> unit) ->
  plan -> traversal

val explore :
  check:(unit -> unit) -> memory:int -> ?symmetry:Symmetry.t ->
  ?on_discover:(int -> unit) -> ?on_expansion:(int -> marking -> (int * int) list -> bool) ->
  ?checkpoint_limit:int -> ?on_checkpoint:(graph -> bool) ->
  on_round:(int -> int -> unit) -> plan -> graph

val iter_edges : graph -> int -> (int -> int -> unit) -> unit
val edge_count : graph -> int
