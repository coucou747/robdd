(** Derive symbolic ordering hints from checked symmetries. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

(** Return the deterministic support ranks. *)
val ranks : int -> Symmetry.family list -> int array

(** Compute candidate using the checked symmetry order representation. *)
val candidate :
  Petri.t ->
  Config.t ->
  Symbolic.plan ->
  Symmetry.family list -> Symbolic.plan option
type measurement = {
  preparation_nodes : int;
  preparation_operations : int;
  reached_nodes : int;
}

(** Compute improves using the checked symmetry order representation. *)
val improves : baseline:measurement -> measurement -> bool

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json : measurement -> [> `Assoc of (string * [> `Int of int ]) list ]
exception Probe_limit

(** Measure the supplied operation under the active profiling hooks. *)
val measure :
  check:(unit -> unit) ->
  Petri.t -> Config.t -> Symbolic.plan -> measurement
