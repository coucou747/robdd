(** Checked colored symmetries that preserve CTL observations. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

exception Budget

(** Test membership in the supplied set or representation. *)
val contains : Colored_pnml.Model.sort -> Colored_pnml.Model.sort -> bool

(** Check the certificate for swap before reporting a result. *)
val certify_swap :
  check:(unit -> unit) ->
  Colored_pnml.Model.t -> Colored_pnml.Model.sort -> int -> int -> bool

(** Attempt the module's certified proof procedure; publish only established conclusions. *)
val prove :
  check:(unit -> unit) ->
  deadline:float ->
  Colored_pnml.Model.t ->
  Property.t list -> (string -> bool -> int -> unit) -> unit
