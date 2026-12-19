(** Overflow witnesses and adaptive expansion of per-place bounds. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type violation = {
  place : int;
  previous : Z.t;
  required : Z.t;
  certified : bool;
}
type witness = {
  transition : string;
  variables : int option;
  violations : violation list;
}
exception Overflow of witness

(** These are encoding floors, not asserted upper bounds. A verified place orbit has equal
    reachable maxima, so every member can reuse the same increased floor. Record which
    members were raised by symmetry alone. *)
val expand_floors :
  check:(unit -> unit) ->
  orbit:(int -> int list) ->
  Z.t array -> violation list -> Z.t array * (int * int) list
