(** Coordinate the bounded LTL proof and witness passes. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

(** Run bounded LTL simplification and concrete witness passes, publishing only justified
    answers. *)
val ltl :
  check:(unit -> unit) ->
  deadline:float ->
  ?structure:Ltl_structure.t ->
  ?publish_prefix:(string -> string list -> unit) ->
  ?publish_absorbing:(string -> string list -> unit) ->
  Petri.t ->
  Config.t ->
  string ->
  on_input:(int -> unit) ->
  (string -> bool -> (string list * int) option -> unit) -> unit
