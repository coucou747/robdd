(** Find concrete firing circuits for temporal witnesses. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type cycle = { events : int list; support : int list; }

(** Compute balanced using the checked ltl circuits representation. *)
val balanced :
  check:(unit -> unit) ->
  accept:(int list -> bool) ->
  seed:Z.t array ->
  allowed:(int -> bool) ->
  required:(Petri.transition -> bool) list -> Petri.t -> unit

(** Apply a sparse exact marking delta. *)
val update : Petri.t -> Z.t array -> bool -> int -> unit

(** Discover candidates and validate the certificates required by this module before returning
    them. *)
val discover :
  check:(unit -> unit) ->
  ?marking:Z.t array ->
  ?depth_limit:int ->
  ?allow:(int -> bool) ->
  Petri.t -> Ltl_structure.t -> cycle list
