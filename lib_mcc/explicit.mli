(** Concrete state exploration, coverability searches and firing witnesses. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type graph = {
  states : Z.t array array;
  edges : (string * int) list array;
  parents : (int * string) option array;
}

(** Explore from the configured initial set, invoking progress callbacks during work. Overflow
    reports preserve original Petri coordinates. *)
val explore :
  ?check:(unit -> unit) ->
  ?bounds:Z.t array ->
  ?certified_bounds:bool array ->
  ?on_bound_exceeded:(Bound.witness -> unit) ->
  bound:Z.t -> Petri.t -> graph

(** Reconstruct original transition identifiers leading to the selected explicit state. *)
val trace : graph -> int -> string list

(** Sample real firings and retain checked deadlock witnesses. *)
val sample_deadlocks :
  check:(unit -> unit) ->
  samples:int ->
  steps:int ->
  Petri.t -> ((string * Z.t array) list * Z.t array) Seq.t

(** Keep an indexed set of enabled firings. Only guards reading a changed place need
    reevaluation after a concrete step. *)
val find_deadlock :
  ?workers:int ->
  check:(unit -> unit) ->
  samples:int ->
  steps:int -> Petri.t -> (string list * Z.t array list) option
type bound_goal = {
  demand : Petri.Arcs.arcs;
  path : int list;
  missing : Z.t;
  depth : int;
  order : int;
}
module Bound_goals :
  sig
    type t
    val create : unit -> t
    val length : t -> int
    val is_empty : t -> bool

    (** Add or intern the supplied value in the owning structure. *)
    val add : t -> bound_goal -> unit
    
    val min_elt : t -> bound_goal option
    
    val pop_min : t -> bound_goal option
    
    val clear : t -> unit
    val copy : t -> t
    
    val of_list : bound_goal list -> t

  end

type coverability = Covered of int list | Uncoverable | Incomplete

(** Demands are sorted, sparse markings. If the smaller demand is already covered by the
    backwards closure, so is every marking above it. *)
val demand_leq : ('a * Z.t) list -> ('a * Z.t) list -> bool

(** Create a resumable concrete coverability search under the supplied certificates. *)
val create_coverability_search :
  check:(unit -> unit) ->
  budget:Planner_budget.t ->
  Petri.t ->
  disabled:bool array ->
  initial:Z.t array ->
  certified:bool array ->
  bounds:Z.t array ->
  (int array * Z.t) list ->
  cache_terms:int ->
  deadline:float -> Petri.Arcs.arcs -> coverability

(** Compute replay coverability using the checked explicit representation. *)
val replay_coverability :
  check:(unit -> unit) ->
  Petri.t -> Z.t array -> (int * Z.t) list -> int list -> Z.t array

(** Only decisive answers leave the probe. A positive firing path is always replayed on the
    source net before it can establish a verdict. *)
val short_quasi_liveness :
  check:(unit -> unit) -> timeout:float -> Petri.t -> bool

(** Compute growing cycle using the checked explicit representation. *)
val growing_cycle :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  event:string -> places:int list -> (string list * string list) option

(** Attempt a direct OneSafe or QuasiLiveness proof before symbolic exploration. *)
val direct_safety_or_quasi :
  ?workers:int ->
  timeout:float ->
  check:(unit -> unit) ->
  Petri.t ->
  Reduction.t ->
  one_safe:bool -> (bool * (string * string list) option) option

(** Construct a firing schedule and check the required enabled-step conditions. *)
val schedule_firings :
  ?on_stop:(Z.t array -> (string * Z.t) list -> bool) ->
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Z.t array ->
  Z.t array -> observe:(Z.t array -> (string * Z.t) list -> bool) -> unit

(** The maxima of an incomplete exploration are only lower bounds. Publish them as exact
    StateSpace metrics once a constructive firing witness reaches a certified structural
    upper bound. *)
val state_space_witnesses :
  check:(unit -> unit) ->
  timeout:float ->
  on_result:(string -> Z.t -> int list -> unit) ->
  Petri.t -> Reduction.t -> Z.t option * Z.t option

(** Search real firing paths attaining certified upper bounds and report checked witnesses. *)
val upper_bound_witnesses :
  ?workers:int ->
  ?timeout:float ->
  ?on_certified:(('a * Z.t) list -> unit) ->
  ?state_equation:bool ->
  ?on_excluded:('a -> Z.t -> unit) ->
  check:(unit -> unit) ->
  on_result:('a -> Z.t -> unit) ->
  Petri.t ->
  Reduction.t ->
  ('a * string list) list -> ('a * (Z.t * (string * Z.t) list)) list

(** Every path in this subnet is a path of the original net. The limits constrain the search for
    witnesses, never the verdict. *)
val stable_marking_witnesses :
  check:(unit -> unit) ->
  Petri.t -> int list list -> string list list option
