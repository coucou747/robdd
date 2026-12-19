(** Rewrite colored models using checked structural facts. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

module Model = Colored_pnml.Model
module Simulation = Colored_pnml.Simulation
type result = {
  remaining : Property.t list;
  answers : (string, Yojson.Safe.t) Hashtbl.t;
  dead_events : string list;
  empty_places : string list;
}

(** Extract the marking target, decisive answer and step requirement of a supported temporal
    obligation. *)
val target : Property.t -> (Property.formula * bool) option

(** Explore from the configured initial set, invoking progress callbacks during work. Overflow
    reports preserve original Petri coordinates. *)
val explore :
  check:(unit -> unit) ->
  deadline:float ->
  ?key:(Simulation.States.key -> Simulation.States.key) ->
  starts:Simulation.States.key list ->
  publish:('a -> bool -> Property.formula option -> unit) ->
  Model.t -> ('a * Property.formula * bool) list -> unit

(** Compute aggregate dead events using the checked colored optimization representation. *)
val aggregate_dead_events :
  check:(unit -> unit) -> deadline:float -> Model.t -> string list

(** Execute the stage or subprocess described by this module. *)
val run :
  check:(unit -> unit) ->
  available:(unit -> bool) ->
  deadline:float ->
  structural:bool ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  prove:(Model.t ->
         Property.t list ->
         on_answer:(string -> [> `Bool of bool ] -> unit) ->
         on_absence:(Property.formula -> unit) ->
         on_witness:(Simulation.marking -> unit) -> unit) ->
  Model.t -> Property.t list -> result
type graph_summary = {
  states : Z.t;
  transitions : Z.t;
  deadlocks : Z.t;
  maximum : Z.t;
  maximum_sum : Z.t;
  liveness : bool option;
  orbits : int;
}

(** Compute an exact graph. With [count=false], liveness quantifies over original
    transitions, using the union of their enabled bindings. An empty transition
    set is live; a transition with no possible binding is not live. *)
val exact_graph :
  check:(unit -> unit) ->
  deadline:float ->
  count:bool -> ?seed:Simulation.marking -> Model.t -> graph_summary option

(** A non-live original transition in the exact closure of a reachable marking also refutes liveness from
    the original initial marking. Keep the concrete prefix so the seed of the certificate
    can be reconstructed. *)
val liveness_region :
  check:(unit -> unit) ->
  deadline:float ->
  Model.t ->
  [> `Assoc of
       (string *
        [> `Int of int
         | `List of
             [> `Assoc of
                  (string *
                   [> `List of [> `Int of int ] list | `String of string ])
                  list ]
             list
         | `String of string ])
       list ]
  option
