(** Replay colored firings to certify attained upper bounds. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

module C = Colored_pnml
module M = C.Model
module S = C.Simulation
type firing = { event : int; binding : (int * int) list; }

(** Replay the supplied original firing sequence and validate each enabled step. *)
val replay :
  check:(unit -> unit) -> M.t -> S.marking -> firing list -> S.marking

(** The aggregate path is a proposal. Join each step against the real marking, keep alternate
    bindings on failure, then replay any witness with the original arc multiplicities and
    color guards. *)
val concretize :
  check:(unit -> unit) ->
  deadline:float ->
  M.t ->
  S.States.key ->
  S.event_plan array ->
  ('a, int) Hashtbl.t -> ('a * Z.t) list -> (S.marking * firing list) option

(** Execute the stage or subprocess described by this module. *)
val run :
  check:(unit -> unit) ->
  timeout:float ->
  Config.t ->
  M.t ->
  Petri.Arcs.t ->
  ('a * string list) list ->
  observe:('a -> Z.t -> (S.marking * firing list) option -> unit) -> unit

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  M.t ->
  firing list ->
  [> `List of
       [> `Assoc of
            (string *
             [> `List of [> `List of [> `Int of int ] list ] list
              | `String of string ])
            list ]
       list ]

(** Compute sum delta using the checked colored upper witness representation. *)
val sum_delta : int list -> Petri.Arcs.transition -> Z.t

(** Return a common certified upper limit for the supplied coordinates. *)
val common_ceiling :
  check:(unit -> unit) ->
  timeout:float -> Petri.Arcs.t -> int list -> Z.t -> bool

(** Extend the retained structure while preserving existing coordinate identities. *)
val extend :
  check:(unit -> unit) ->
  deadline:float ->
  M.t ->
  Petri.Arcs.t ->
  Config.t ->
  pool:int list ->
  ceiling:Z.t ->
  initial:S.marking ->
  prefix:firing list -> target:int -> (S.marking * firing list) option

(** Compute increase using the checked colored upper witness representation. *)
val increase :
  check:(unit -> unit) ->
  deadline:float ->
  M.t ->
  Petri.Arcs.t ->
  S.marking ->
  places:int list -> target:Z.t -> (S.marking * firing list) option
