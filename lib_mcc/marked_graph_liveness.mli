(** Check unit marked-graph liveness certificates. Timeouts are durations in seconds; deadlines
    are absolute wall-clock times. A supplied [check] remains the caller's cancellation
    hook. *)

type t = Firing_order of int list | Unmarked_cycle of int list

(** Every directed circuit conserves its token sum. If an initially empty circuit exists, its
    transitions can never be the first to fire on it. Otherwise, at every reachable marking
    the empty places form a DAG. Firing each transition once in its topological order is
    possible: an input either already had a token or just received one from its producer,
    and only the current transition can consume it. *)
val prove : check:(unit -> unit) -> Petri.t -> t option

(** Return or publish the established examination verdict. *)
val verdict : t -> bool

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  Petri.t ->
  t ->
  [> `Assoc of
       (string *
        [> `List of [> `String of string ] list | `String of string ])
       list ]
