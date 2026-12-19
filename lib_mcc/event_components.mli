(** Connected components of transition supports. Timeouts are durations in seconds; deadlines
    are absolute wall-clock times. A supplied [check] remains the caller's cancellation
    hook. *)

(** Connected components of the read/write supports. Empty supports are kept apart from the
    components that carry state. *)
val labels :
  check:(unit -> unit) -> vertices:int -> int list array -> int array
