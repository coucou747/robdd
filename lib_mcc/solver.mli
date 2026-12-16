exception Adaptive_error of Status.t * string * Yojson.Safe.t

val sha : string -> string
val run_ltl_job : string -> Yojson.Safe.t

val run :
  ?native_unfolder:string -> ?properties:string ->
  string -> Config.t -> Yojson.Safe.t

val run_pt :
  ?properties:string -> ?generic_formula:Property.formula ->
  ?parse_step:string -> ?start:float ->
  string -> Config.t -> Yojson.Safe.t

val inspect_auto_strat :
  ?native_unfolder:string -> ?properties:string ->
  ?bound_history:Yojson.Safe.t list ->
  string -> Config.t -> Yojson.Safe.t
