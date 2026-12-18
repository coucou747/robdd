type kind = Counter | Exclusive

type group = private {
  places : int array;
  coefficients : Z.t array;
  kind : kind;
  exact : bool;
  total : Z.t;
}

type counter = private { step : Z.t; residue : Z.t }
type t

val groups : t -> group array

(** Replace the group order while retaining the reduction's certificates. *)
val with_group_order : t -> group array -> t

val equations : t -> (int * Petri_reduction.Equations.affine) list
val residual : t -> Petri_reduction.Equations.affine list
val constants : t -> Z.t option array
val bounds : t -> Z.t array
val counters : t -> counter array
val certified : t -> bool array
val invariant_bounds : t -> bool array

(** Bounds implied by stored fields in the current layout. *)
val implied_bounds : t -> bool array

val reachable_sums : t -> (int array * Z.t) list
val marking_sums : t -> Marking_facts.sum list
val completed_invariants : t -> int
val retained_guards : t -> int list
val initial_floor : t -> bool array
val repeated_firing_floor : t -> bool array
val transition_representative : t -> int array
val disabled_transitions : t -> bool array
val before : t -> Z.t
val after : t -> Z.t

val width : string -> Z.t -> Z.t
val counter_at_most : counter -> Z.t -> Z.t
val counter_bound : counter -> Z.t -> Z.t
val counter_value : counter -> Z.t -> Z.t
val counter_delta : counter -> Z.t -> Z.t
val one_safe : t -> bool

(** [certified_bounds] are upper bounds already proved on the reachable
    markings, keyed by place identifier. [certified_sums] are marking
    bounds proved during the current examination, using this net's place
    indices. With multiple workers, [check] can be called from more than
    one domain. *)
val analyze :
  ?check:(unit -> unit) -> ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list -> ?certified_sums:Marking_facts.sum list -> ?guard_seeds:int list ->
  ?marking_certificates:bool -> Petri.t -> Config.t -> t

(** Verified bounds from nonincreasing place sums seeded at the specified
    place indices. The deadline bounds the search for additional proofs.
    [on_group] runs on the calling domain. [check] can run concurrently. *)
val targeted_place_bounds :
  ?workers:int -> ?on_group:(int array -> Z.t -> unit) ->
  check:(unit -> unit) -> deadline:float -> Petri.t -> int list -> (int * Z.t) list

val guard_thresholds : Petri.t -> t -> Z.t list array
val guard_work_limit : int
val dense_domain_equation : Petri_reduction.Equations.affine -> bool

val guard_estimator :
  check:(unit -> unit) -> thresholds:Z.t list array -> Petri.t -> Config.t ->
  t -> int -> Petri_reduction.Equations.affine -> int * int

val retain_guard_places :
  check:(unit -> unit) -> accept:(critical:bool -> t -> bool) -> Petri.t -> Config.t -> t -> t

val optimize_guards :
  check:(unit -> unit) -> accept:(t -> bool) -> thresholds:Z.t list array ->
  Petri.t -> Config.t -> t -> t

val to_json : ?required:Z.t -> ?capacity:int -> Petri.t -> t -> Yojson.Safe.t
