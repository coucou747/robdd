(** Shared probe budgets, incremental concrete walks and directed witnesses. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

exception Budget
exception Finished

(** Run a probe for at most 5% of the remaining timeout, capped at 30 seconds. Catches [Budget],
    [Finished] and [Planner_budget.Exhausted]; other exceptions propagate. *)
val within :
  check:(unit -> unit) ->
  start:float ->
  Config.t -> ((unit -> unit) -> float -> unit) -> unit

(** Sample real firings. Track the enabled set incrementally, and keep only the current walk.
    The endpoint must be checked before declaring a lasso. *)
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
