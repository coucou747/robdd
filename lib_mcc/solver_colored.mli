(** Colored examination orchestration and checked P/T fallbacks. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Compute colored upper bounds using the checked solver colored representation. *)
val colored_upper_bounds :
  run_pt:Solver_backend_types.pt_entry ->
  ?native_unfolder:string ->
  start:float ->
  check:(unit -> unit) ->
  properties:string -> string -> Config.t -> Yojson.Safe.t

(** Compute colored symbolic liveness using the checked solver colored representation. *)
val colored_symbolic_liveness :
  start:float ->
  parsed:float ->
  check:(unit -> unit) ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  Config.t ->
  Colored_pnml.Model.t -> [> `Assoc of (string * Yojson.Safe.t) list ] option

(** Select colored proofs and checked P/T fallbacks. StateSpace only selects
    counters that provide all four exact MCC metrics. *)
val run :
  run_pt:Solver_backend_types.pt_entry ->
  run_pt_with_fallback:Solver_backend_types.pt_runner ->
  ?native_unfolder:string ->
  ?properties:string -> string -> Config.t -> Yojson.Safe.t
