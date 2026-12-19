(** Public entry points for bounded early proofs. Probes publish only certified answers.
    Timeouts are durations in seconds; deadlines are absolute wall-clock times. A supplied
    [check] remains the caller's cancellation hook. *)

exception Budget
exception Finished
type phase =
  {
  entry : string;
  separator : string;
  after : Petri.t;
}

(** Run a probe for at most 5% of the remaining timeout, capped at 30 seconds. Catches [Budget],
    [Finished] and [Planner_budget.Exhausted]; other exceptions propagate. *)
val within :
  check:(unit -> unit) ->
  start:float ->
  Config.t -> ((unit -> unit) -> float -> unit) -> unit

(** Sample real firings with an incrementally maintained enabled set. Paths passed to observers
    are newest-first. Without [lasso_depth], lasso tracking is disabled; [samples] defaults
    to 512 and [seed] to 38455. *)
val walks :
  check:(unit -> unit) ->
  ?lasso_depth:int ->
  ?samples:int ->
  ?seed:int ->
  ?prefer:(Petri.transition -> Z.t array -> bool) ->
  Petri.t ->
  observe:(int -> Z.t array -> string list -> unit) ->
  deadlock:(string list -> unit) ->
  lasso:(string list -> Z.t array array -> int -> unit) -> unit

(** Search for firing paths changing every observed place and return their evidence when all
    changes are witnessed. *)
val stable_changes :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Config.t ->
  [> `Assoc of (string * [> `List of [> `String of string ] list ]) list ]
  list option

(** Search real firing paths biased toward disabling transitions; return a replayable deadlock
    if found. *)
val directed_deadlock :
  check:(unit -> unit) ->
  Petri.t -> (string list * Z.t array list) option

(** Build a concrete firing preference biased toward the formula's fireability obligations. *)
val fireability_preference :
  check:(unit -> unit) ->
  Petri.t ->
  Property.formula -> Petri.transition -> Z.t array -> bool

(** Publish CTL answers justified by checked concrete lassos. Failure to find a lasso publishes
    no answer. *)
val ctl_lassos :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Property.t list ->
  (string -> bool -> (string list * int) list -> unit) -> unit

(** Build a bounded concrete prefix and return only answers justified by that prefix; [None]
    means undecided. *)
val ctl_prefix :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t -> Property.formula -> bool option

(** Extract the marking target, decisive answer and step requirement of a supported temporal
    obligation. *)
val target :
  Property.formula -> (Property.formula * bool * bool) option

(** Build an incremental observer and a completion predicate. Published answers are removed from
    its pending set. *)
val observer :
  check:(unit -> unit) ->
  compile:(Property.formula -> 'a -> bool) ->
  publish:(string -> bool -> 'b -> unit) ->
  Property.t list -> (int -> 'a -> 'b -> unit) * (unit -> bool)

(** Return a certified total-token upper bound when the structural argument succeeds. *)
val total_bound : check:(unit -> unit) -> Petri.t -> Z.t option

(** Extract the transition groups observed by a Liveness or QuasiLiveness formula. *)
val group_targets :
  live:bool ->
  Petri.t ->
  Property.formula option -> string list list option

(** Attempt early Liveness or QuasiLiveness proofs and publish certified evidence. *)
val global_exam :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Config.t ->
  Property.formula option ->
  (bool ->
   string ->
   (string *
    [> `Int of int
     | `List of
         [> `Assoc of
              (string * [> `List of [> `String of string ] list ]) list
          | `String of string ]
         list
     | `String of string ])
   list -> unit) ->
  unit

(** Recognize a checked forced initial step and retain its original transition and separator
    names. *)
val initial_phase :
  check:(unit -> unit) ->
  Petri.t -> Early_global.phase option

(** Compute or certify the requested state-space information, reporting only exact attained
    maxima or exact completed counts. *)
val state_space :
  ?on_bounds:((string * Z.t) list -> unit) ->
  ?on_witness:(string -> Z.t -> int list -> unit) ->
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Config.t ->
  on_total:(Z.t -> unit) -> (string -> Z.t -> unit) -> unit

(** Check whether a concrete prefix reaches an absorbing region sufficient to decide the
    formula. *)
val absorbing_ltl :
  check:(unit -> unit) ->
  Petri.t ->
  Z.t array array -> Property.formula -> bool option

(** Evaluate an LTL formula on a finite marking sequence with the given loop entry. *)
val ltl_holds :
  check:(unit -> unit) ->
  Petri.t ->
  Z.t array array -> int -> Property.formula -> bool

(** Search and replay short concrete LTL counterexamples within the supplied deadline. *)
val short_ltl_witnesses :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (string -> bool -> (string list * int) option -> unit) -> unit

(** Compile a partial prefix evaluator. [None] means that the finite prefix does not decide the
    formula. *)
val ltl_prefix :
  simplify:(Property.formula -> Property.formula) ->
  concrete:(Property.formula -> 'a -> bool) ->
  Property.formula -> 'a array -> bool option

(** Search concrete paths directed at unresolved LTL obligations and replay every reported
    prefix or lasso. *)
val targeted_ltl_witnesses :
  check:(unit -> unit) ->
  simplify:(Property.formula -> Property.formula) ->
  ?on_prefix:(string list -> Z.t array array -> unit) ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (check:(unit -> unit) -> string list -> Z.t array array -> int -> unit) ->
  unit

(** Replay the proposed firings and check the loop boundary; reject invalid or disabled firings
    with [None]. *)
val replay_ltl_cycle :
  check:(unit -> unit) ->
  Petri.t -> loop:int -> string option list -> Z.t array array option

(** Search concrete recurrent firing patterns and replay them before reporting a lasso. *)
val ltl_recurrence_witnesses :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (check:(unit -> unit) -> string list -> Z.t array array -> int -> unit) ->
  unit

(** Run bounded LTL simplification and concrete witness passes, publishing only justified
    answers. *)
val ltl :
  check:(unit -> unit) ->
  deadline:float ->
  ?structure:Ltl_structure.t ->
  ?publish_prefix:(string -> string list -> unit) ->
  ?publish_absorbing:(string -> string list -> unit) ->
  Petri.t ->
  Config.t ->
  string ->
  on_input:(int -> unit) ->
  (string -> bool -> (string list * int) option -> unit) -> unit
