(** Certify independent components and retain original coordinate maps. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type problem_id = int

(** Identifier reserved for the undecomposed global problem. *)
val global_component : int

type independence_certificate = {
  place_component : int array;
  transition_component : int array;
  component_count : int;
  has_global_stutter : bool;
}
type component = {
  id : problem_id;
  net : Petri.t;
  original_places : int array;
  original_transitions : int array;
}
type decomposition = {
  parent : problem_id;
  children : component array;
  certificate : independence_certificate;
  disabled_transitions : string list;
}

(** Check the certificate for supports before reporting a result. *)
val certify_supports :
  check:(unit -> unit) ->
  places:int ->
  disabled:(int -> bool) -> int list array -> independence_certificate

(** Check the certificate for independence before reporting a result. *)
val certify_independence :
  ?disabled:(int -> bool) ->
  check:(unit -> unit) -> Petri.t -> independence_certificate

(** Certify and extract independent P/T components. *)
val decompose :
  check:(unit -> unit) -> Petri.t -> decomposition option

(** Reduce first, then certify independent components and their original-coordinate maps. *)
val decompose_after_reduction :
  ?more_than:int ->
  ?workers:int ->
  ?constant_guards:bool ->
  check:(unit -> unit) -> Petri.t -> decomposition option
