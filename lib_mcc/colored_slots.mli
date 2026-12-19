(** Abstract colored slot encodings, ground bindings and unfolding checks. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type place
type arc
type event
type plan
type marking
type unfolding
type ground_binding

(** Return the original place identifier. *)
val place_id : place -> string

(** Return the initial value of the encoded place. *)
val place_initial : place -> int

(** Return the colored place's coordinate strides. *)
val place_strides : place -> int array

(** Check same place sorts for the supplied representation. *)
val same_place_sorts : plan -> int -> int -> bool

(** Place-array index referenced by this arc. *)
val arc_place : arc -> int

(** Exact multiplicity of the arc. *)
val arc_weight : arc -> int

(** Return the original event identifier. *)
val event_id : event -> string

(** Return the event's input arcs. *)
val inputs : event -> arc list

(** Return the event's output arcs. *)
val outputs : event -> arc list

(** Return the retained places in model order. *)
val places : plan -> place array

(** Return the retained events in model order. *)
val events : plan -> event array

(** Apply without events while retaining the surrounding solver context. *)
val without_events : plan -> (string -> bool) -> plan

(** Return the colored coordinate widths in place order. *)
val coordinates : plan -> int array

(** Compute anchor size using the checked colored slots representation. *)
val anchor_size : plan -> int

(** Number of states in the retained colored projection. *)
val projection_states : plan -> int

(** Number of slots needed by the dense colored representation. *)
val dense_slots : plan -> Z.t

(** Number of payload slots retained by the colored encoding. *)
val payload_slots : plan -> Z.t

(** The spelling of places only proposes a mapping. Unmapped colors must stay empty, and all
    ground firings on the remaining places must match exactly. *)
val verify_unfolding : check:(unit -> unit) -> plan -> Petri.t -> (unfolding,string) result

(** Resolve an original ground transition in a verified unfolding. *)
val lookup_binding : unfolding -> string -> ground_binding option

(** Return the template index for a verified ground binding. *)
val binding_template : ground_binding -> int

(** Number of ground bindings for a template in a checked unfolding. *)
val binding_count : unfolding -> int -> int

(** Decode the original colored coordinates of a verified ground binding. *)
val binding_colors : plan -> ground_binding -> (int * int) list

(** Apply with binding observations while retaining the surrounding solver context. *)
val with_binding_observations : plan -> (string * ground_binding) list -> plan

(** Compute observation ids using the checked colored slots representation. *)
val observation_ids : plan -> string list

(** Compute observation enabled using the checked colored slots representation. *)
val observation_enabled : plan -> marking -> string -> bool option

(** Build the catalogue index for the selected edition. *)
val index : string list -> (string, int) Hashtbl.t

(** Build the corresponding checked representation before solving or evaluating it. *)
val compile : check:(unit -> unit) -> string -> plan option

(** Propose P/T place families by expanding each non-fixed value of a colored sort. The regular
    unfolding names its places as <colored-place>_<tuple>; require a complete, unambiguous
    match before returning any candidate. *)
val population_candidates : check:(unit -> unit) -> Petri.t -> string -> int array array list

(** Return the initial marking in place-array order. *)
val initial : marking

(** Apply a sparse exact marking delta. *)
val update : plan -> marking -> int -> int -> int -> marking

(** Compute the exact total number of tokens in a marking. *)
val token_total : plan -> marking -> int -> Z.t

module Symmetry : sig
  type t
  type bindings

  (** Allocate a fresh instance of the structure described by this module. *)
  val create : plan -> t option

  (** Holding all other sorts fixed, a color's signature is its complete multiset of
      occurrences. Repeated passes let a rename in one sort expose equal signatures in
      another. Every relabeling is still an automorphism. *)
  val normalize : check:(unit -> unit) -> plan -> t -> marking -> marking

  (** Return the retained coordinate bindings. *)
  val bindings : plan -> t -> marking -> bindings

  (** Compute anchor class bindings using the checked colored slots representation. *)
  val anchor_class_bindings : bindings -> (int * int list) list
end

module States : sig
  type 'a t

  (** Allocate a fresh instance of the structure described by this module. *)
  val create : int -> 'a t

  (** Add or intern the supplied value in the owning structure. *)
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

(** Enumerate successors of the supplied state. *)
val each_successor :
  check:(unit -> unit) -> ?symmetry:Symmetry.bindings ->
  plan -> event -> marking -> (marking -> unit) -> unit

(** Enumerate checked successor markings of the supplied concrete marking. *)
val each_marking_successor :
  check:(unit -> unit) -> ?symmetry:Symmetry.t ->
  plan -> marking -> (int -> marking -> unit) -> unit

(** Compute traverse using the checked colored slots representation. *)
val traverse :
  check:(unit -> unit) -> memory:int -> ?symmetry:Symmetry.t ->
  ?on_edges:(int -> (int * int) list -> unit) -> ?on_discover:(int -> unit) ->
  ?on_expansion:(int -> marking -> (int * int) list -> bool) ->
  ?on_checkpoint:(int -> int -> bool) ->
  on_marking:(int -> marking -> bool) -> on_round:(int -> int -> unit) ->
  plan -> traversal

(** Explore from the configured initial set, invoking progress callbacks during work. Overflow
    reports preserve original Petri coordinates. *)
val explore :
  check:(unit -> unit) -> memory:int -> ?symmetry:Symmetry.t ->
  ?on_discover:(int -> unit) -> ?on_expansion:(int -> marking -> (int * int) list -> bool) ->
  ?checkpoint_limit:int -> ?on_checkpoint:(graph -> bool) ->
  on_round:(int -> int -> unit) -> plan -> graph

(** Visit retained graph edges through the callback. *)
val iter_edges : graph -> int -> (int -> int -> unit) -> unit

(** Number of edges retained by the explicit graph. *)
val edge_count : graph -> int
