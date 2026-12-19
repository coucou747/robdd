(** Detect and encode certified phase restrictions. Timeouts are durations in seconds; deadlines
    are absolute wall-clock times. A supplied [check] remains the caller's cancellation
    hook. *)

type t = { group : int; zeros : int list array; sources : int option array; }

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect :
  check:(unit -> unit) -> Petri.t -> Reduction.t -> t option
