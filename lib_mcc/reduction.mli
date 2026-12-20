(** Verified structural reductions and reconstruction of original markings. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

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

(** Return the checked place groups retained by reduction. *)
val groups : t -> group array

(** Replace the group order while retaining the reduction's certificates. *)
val with_group_order : t -> group array -> t

(** Compute equations using the checked reduction representation. *)
val equations : t -> (int * Petri_reduction.Equations.affine) list

(** Compute residual using the checked reduction representation. *)
val residual : t -> Petri_reduction.Equations.affine list

(** Compute constants using the checked reduction representation. *)
val constants : t -> Z.t option array

(** Return per-place limits; certification data distinguishes proved limits from exploration
    bounds. *)
val bounds : t -> Z.t array

(** Return the verified per-place counter reconstructions. *)
val counters : t -> counter array

(** Return which per-place bounds have certificates. *)
val certified : t -> bool array

(** Return which bounds follow from marking invariants. *)
val invariant_bounds : t -> bool array

(** Bounds implied by stored fields in the current layout. *)
val implied_bounds : t -> bool array

(** Return the token-sum facts proved on reachable markings. *)
val reachable_sums : t -> (int array * Z.t) list

(** Return certified exact or upper linear token sums. *)
val marking_sums : t -> Marking_facts.sum list

(** Compute completed invariants using the checked reduction representation. *)
val completed_invariants : t -> int

(** Compute retained guards using the checked reduction representation. *)
val retained_guards : t -> int list

(** Compute an exploration floor that includes the original initial marking. *)
val initial_floor : t -> bool array

(** Compute an exploration floor justified by repeated concrete firings. *)
val repeated_firing_floor : t -> bool array

(** Compute transition representative using the checked reduction representation. *)
val transition_representative : t -> int array

(** Return transition identifiers proved disabled by the reduction. *)
val disabled_transitions : t -> bool array

(** Return the state or context before the recorded stage. *)
val before : t -> Z.t

(** Return the state or context after the recorded stage. *)
val after : t -> Z.t

(** Exact total-token maximum when the initial marking attains an upper bound
    certified by individual bounds or positive marking sums. Encoding floors
    alone never suffice. The net must be the one used for this reduction. *)
val attained_initial_total : ?check:(unit -> unit) -> Petri.t -> t -> Z.t option

(** Compute the number of bits required for the exact nonnegative bound. *)
val width : string -> Z.t -> Z.t

(** Translate an original-value upper bound into a reduced counter limit. *)
val counter_at_most : counter -> Z.t -> Z.t

(** Return the reduced counter bound corresponding to an original bound. *)
val counter_bound : counter -> Z.t -> Z.t

(** Reconstruct an original token value from reduced counter units. *)
val counter_value : counter -> Z.t -> Z.t

(** Translate a transition delta into reduced counter units. *)
val counter_delta : counter -> Z.t -> Z.t

(** Whether the retained bounds certify that every place is one-safe. *)
val one_safe : t -> bool

(** [certified_bounds] are upper bounds already proved on the reachable markings, keyed by place
    identifier. [certified_sums] are marking bounds proved during the current examination,
    using this net's place indices. With multiple workers, [check] can be called from more
    than one domain. *)
val analyze :
  ?check:(unit -> unit) -> ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list -> ?certified_sums:Marking_facts.sum list -> ?guard_seeds:int list ->
  ?marking_certificates:bool -> Petri.t -> Config.t -> t

(** Verified bounds from nonincreasing place sums seeded at the specified place indices. The
    deadline bounds the search for additional proofs. [on_group] runs on the calling domain.
    [check] can run concurrently. *)
val targeted_place_bounds :
  ?workers:int -> ?on_group:(int array -> Z.t -> unit) ->
  check:(unit -> unit) -> deadline:float -> Petri.t -> int list -> (int * Z.t) list

(** Test thresholds requested by the transition compiler, with duplicates removed because the
    compiler shares each comparison for a given place. *)
val guard_thresholds : Petri.t -> t -> Z.t list array

(** Estimate the work of the weighted comparison without allocating ROBDDs. Use the same suffix
    bound and gcd pruning as its compiler, with a small fixed work limit so pivot selection
    cannot recreate the expensive guard. *)
val guard_work_limit : int

(** Compute dense domain equation using the checked reduction representation. *)
val dense_domain_equation : Petri_reduction.Equations.affine -> bool

(** Compute guard estimator using the checked reduction representation. *)
val guard_estimator :
  check:(unit -> unit) -> thresholds:Z.t list array -> Petri.t -> Config.t ->
  t -> int -> Petri_reduction.Equations.affine -> int * int

(** Compute retain guard places using the checked reduction representation. *)
val retain_guard_places :
  check:(unit -> unit) -> accept:(critical:bool -> t -> bool) -> Petri.t -> Config.t -> t -> t

(** Compute optimize guards using the checked reduction representation. *)
val optimize_guards :
  check:(unit -> unit) -> accept:(t -> bool) -> thresholds:Z.t list array ->
  Petri.t -> Config.t -> t -> t

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json : ?required:Z.t -> ?capacity:int -> Petri.t -> t -> Yojson.Safe.t
