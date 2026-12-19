(** Prepare P/T requests and route them to direct, component or adaptive solving. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Execute this module's solving stage using the supplied model, context and callbacks. *)
val solve :
  check:(unit -> unit) ->
  config:Config.t ->
  cooperative_ctl:bool ->
  early_enabled:bool ->
  early_ltl:(string * Yojson.Safe.t) list ref ->
  generic_formula:Property.formula option ->
  net:Petri.t ->
  net_override:'a option ->
  parsed:float ->
  path:string ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  record_state_space_witness:(Petri.t ->
                              'b list ref ->
                              string -> Z.t -> int list -> unit) ->
  start:float ->
  variable_fallback:(string list option -> exn -> Yojson.Safe.t) option ->
  run_pt_with_fallback:Solver_backend_types.pt_runner ->
  ?sum_cap:Z.t ->
  ?certified_predicates:Property.formula list ->
  ?state_space_metrics:(string * Z.t) list ->
  ?state_space_evidence:'b list ->
  Petri.t ->
  (string * Z.t) list -> string option -> string list option -> Yojson.Safe.t
