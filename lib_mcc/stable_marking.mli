(** Concrete certificates that every place can or cannot change. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type proof = {
  startup : string list;
  groups : int;
  pairs : int;
  triples : int;
  visited : int;
}
exception Unsupported_shape

(** Attempt the module's certified proof procedure; publish only established conclusions. *)
val prove : check:(unit -> unit) -> Petri.t -> proof option
