(** Checked observation supports for property-directed reductions. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type t = {
  net : Petri.t;
  writers : int list array;
  transition_index : (string, int) Hashtbl.t;
}

(** Allocate a fresh instance of the structure described by this module. *)
val create : check:(unit -> unit) -> Petri.t -> t

(** A common backward dependency cone makes per-property workers rebuild most of the same
    symbolics. This is a scheduling heuristic, not a CTL reduction. *)
val share_context :
  check:(unit -> unit) -> Petri.t -> Property.t list -> bool

(** Return the original coordinates observed or changed by this value. *)
val support :
  check:(unit -> unit) ->
  t -> Property.formula -> (int list * int list) option

(** Project the representation onto the supplied support. *)
val project : t -> int list * int list -> Petri.t

(** In an overapproximation, retained guards can be added incrementally. Prefer bounded places
    used by the largest number of visible writers. *)
val refine :
  check:(unit -> unit) ->
  bounds:'a option array -> t -> int list -> int list option
