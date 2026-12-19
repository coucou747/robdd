(** Public solving and strategy-inspection entry points. *)

exception Adaptive_error of Status.t * string * Yojson.Safe.t

(** Stream a file and return its hexadecimal SHA-256 digest. File I/O exceptions propagate. *)
val sha : string -> string

(** Load an isolated temporal job, solve it and return its generation-tagged result. *)
val run_ltl_job : string -> Yojson.Safe.t

(** Solve a P/T or colored input with the configured examination. [native_unfolder] selects the
    temporal/unfolding executable. Status failures propagate as [Status.Error] or
    [Adaptive_error] with retained bound history. StateSpace returns the four
    exact MCC metrics. Optional metrics that were not computed are [null];
    diagnostics add state/deadlock counts and ROBDD nodes when supported. *)
val run :
  ?native_unfolder:string -> ?properties:string ->
  string -> Config.t -> Yojson.Safe.t

(** Solve a P/T model. [start] preserves a caller's original timeout origin across nested work;
    [properties] names the property file. *)
val run_pt :
  ?properties:string -> ?generic_formula:Property.formula ->
  ?parse_step:string -> ?start:float ->
  string -> Config.t -> Yojson.Safe.t

(** Prepare and describe the automatic strategy, including any supplied adaptive-bound history. *)
val inspect_auto_strat :
  ?native_unfolder:string -> ?properties:string ->
  ?bound_history:Yojson.Safe.t list ->
  string -> Config.t -> Yojson.Safe.t
