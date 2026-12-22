(** Cooperative CTL/LTL contexts, legacy worker jobs and certified feedback. Compatible
    queries share one in-process solver invocation for their allocated budget, so
    symbolic roots and temporal checkpoints stay live. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains
    the caller's cancellation hook. *)

(** Validate an isolated worker's property identifier and generation before interpreting its
    result. *)
val ltl_worker_status :
  id:string ->
  generation:int ->
  Yojson.Safe.t ->
  (bool * Yojson.Safe.t, Ltl_isolation.failure) Result.t

(** Write an isolated temporal job and supervise its execution until the supplied limit. *)
val run_temporal_worker :
  executable:string ->
  check:(unit -> unit) ->
  until:float ->
  memory:int ->
  directory:string ->
  ?on_progress:(unit -> unit) ->
  ?cooperative_ctl:bool ->
  id:string ->
  generation:int ->
  invariants:Property.formula list ->
  bounds:(string * Z.t) list ->
  config:Config.t ->
  Petri.t ->
  Property.t list ->
  (Unix.process_status, Ltl_isolation.failure) Result.t

(** Schedule compatible queries in one in-process context and refresh certified
    facts between model generations. *)
val cooperative_temporal :
  run_context:(check:(unit -> unit) -> until:float -> cooperative_ctl:bool ->
    invariants:Property.formula list -> bounds:(string * Z.t) list ->
    Petri.t -> Property.t list -> Yojson.Safe.t) ->
  check:(unit -> unit) ->
  start:float ->
  progress:(details:(string *
                     [> `Assoc of (string * [> `Int of int ]) list
                      | `Float of float
                      | `Int of int
                      | `List of [> `String of string ] list
                      | `String of string ])
                    list ->
            string -> string option -> unit) ->
  guard_seeds:int list ->
  ?certified_predicates:Property.formula list ->
  ?certified_bounds:(string * Z.t) list ->
  ?variable_fallback:(string list option -> exn -> Yojson.Safe.t) ->
  ?ctl_plan:(Population.t * Property.t list) list ->
  Config.t ->
  Petri.t ->
  Property.t list ->
  (string * [> `Bool of bool ]) list ->
  [> `Assoc of
       (string *
        [> `Assoc of (string * [> `Bool of bool | `Float of float ]) list
         | `Bool of bool
         | `Null
         | `String of string ])
       list ]
