(** Discover transition loops eligible for checked symbolic shortcuts. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type t = { transitions : int list; power_count : int; }

(** A projection onto 1-safe places identifies changes in control state. A net displacement in
    the remaining places makes repetition useful. *)
val find :
  check:(unit -> unit) -> Petri.t -> Reduction.t -> t list
