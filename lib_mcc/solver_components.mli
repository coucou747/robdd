(** Compose independently solved StateSpace, deadlock, bound and reachability requests. Timeouts
    are durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Solve and compose independent state space requests using certified component maps. *)
val solve_independent_state_space :
  check:(unit -> unit) ->
  run_component:(string -> 'a option -> Config.t -> Yojson.Safe.t) ->
  Config.t ->
  Problem_graph.decomposition ->
  [> `Assoc of
       (string *
        [> `Assoc of 'b list
         | `Bool of bool
         | `Int of int
         | `List of [> `Assoc of (string * Yojson.Safe.t) list ] list
         | `Null
         | `String of string ])
       list ]
  option

(** Serialize a certified deadlock verdict and its optional trace. *)
val deadlock_result :
  implementation:string ->
  details:(string *
           ([> `Assoc of (string * [> `Bool of bool ]) list
             | `Bool of bool
             | `Int of int
             | `Null
             | `String of string ]
            as 'a))
          list ->
  'a -> 'a -> bool -> [> `Assoc of (string * 'a) list ]

(** Solve and compose independent deadlock requests using certified component maps. *)
val solve_independent_deadlock :
  check:(unit -> unit) ->
  run_component:(string -> 'a option -> Config.t -> Yojson.Safe.t) ->
  Config.t ->
  Petri.t ->
  Problem_graph.decomposition ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Bool of bool
               | `Int of int
               | `List of
                   [> `List of [> `String of string ] list
                    | `String of string ]
                   list
               | `String of string ])
             list
         | `Bool of bool
         | `Int of int
         | `List of [> `Assoc of (string * Yojson.Safe.t) list ] list
         | `Null
         | `String of string ])
       list ]
  option

(** Solve and compose independent upper bounds requests using certified component maps. *)
val solve_independent_upper_bounds :
  check:(unit -> unit) ->
  run_component:(string -> string option -> Config.t -> Yojson.Safe.t) ->
  Config.t ->
  Problem_graph.decomposition ->
  string ->
  [> `Assoc of
       (string *
        [> `Assoc of (string * Yojson.Safe.t) list
         | `Bool of bool
         | `Int of int
         | `List of [> `Assoc of (string * Yojson.Safe.t) list ] list
         | `Null
         | `String of string ])
       list ]
  option

(** Rewrite an original predicate into a certified component's coordinates. *)
val component_predicate :
  Problem_graph.decomposition ->
  Property.formula -> Property.formula

(** Return the independent components observed by this request. *)
val request_predicate_components :
  Problem_graph.decomposition ->
  Property.formula -> Problem_graph.problem_id list option

(** Return the independent component supporting this request, when there is exactly one. *)
val request_predicate_component :
  Problem_graph.decomposition ->
  Property.formula -> Problem_graph.problem_id option
type local_query = {
  component : int;
  formula : Property.formula;
  mutable answer : bool option;
}
type factored_local_query =
    Local_constant of bool
  | Local_leaf of local_query
  | Local_all of factored_local_query list
  | Local_any of factored_local_query list
type component_verdicts = {
  input : Property.t list;
  remaining : Property.t list;
  verdicts : (string * Yojson.Safe.t) list;
  component_count : int;
  profiles : Yojson.Safe.t list;
}

(** Solve and compose independent reachability requests using certified component maps. *)
val solve_independent_reachability :
  start:float ->
  check:(unit -> unit) ->
  run_component:(string -> string option -> Config.t -> Yojson.Safe.t) ->
  marking_only:bool ->
  Config.t ->
  Problem_graph.decomposition -> string -> component_verdicts option
