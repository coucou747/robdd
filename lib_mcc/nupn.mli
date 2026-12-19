(** Parse and certify NUPN exclusive-place groups. Timeouts are durations in seconds; deadlines
    are absolute wall-clock times. A supplied [check] remains the caller's cancellation
    hook. *)

(** Convert the configured memory budget into machine words. *)
val words : string -> string list

(** Compute a deterministic FORCE support ordering. *)
val order_force :
  ?check:(unit -> unit) ->
  Petri.t -> int array list -> int array list

(** Compute certify using the checked nupn representation. *)
val certify :
  check:(unit -> unit) -> Petri.t -> int array list -> unit

(** Return the checked place groups retained by reduction. *)
val groups :
  ?check:(unit -> unit) ->
  ?certificate:bool -> Petri.t -> int array list
