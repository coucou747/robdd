(** Adaptive selection, bound expansion and retry orchestration. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Solve unresolved properties with adaptive bounds while retaining certified facts and
    history. *)
val solve_remaining :
  certified_bounds:(string * Z.t) list ->
  certified_predicates:Property.formula list ->
  check:(unit -> unit) ->
  component_deadlock:bool ->
  config:Config.t ->
  cooperative_ctl:bool ->
  early_enabled:bool ->
  early_ltl:(string * Yojson.Safe.t) list ref ->
  generic_formula:Property.formula option ->
  grid_details:(string * Yojson.Safe.t) list ->
  grid_group:Grid_symmetry.group option ->
  local:Solver_components.component_verdicts option ->
  net:Petri.t ->
  paired_model:string option ->
  parsed:float ->
  prefiltered_ids:string list option ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  record_state_space_witness:(Petri.t ->
                              'a ref -> string -> Z.t -> int list -> unit) ->
  request_plan:(Yojson.Safe.t * Problem_graph.decomposition option)
               option ->
  run_component:(string -> string option -> Config.t -> Yojson.Safe.t) ->
  start:float ->
  state_space_evidence:'a ->
  state_space_metrics:(string * Z.t) list ->
  sum_cap:Z.t option -> string option -> Yojson.Safe.t
