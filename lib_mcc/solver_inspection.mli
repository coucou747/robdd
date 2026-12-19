(** Inspect strategy choices using the same checked preparation as solving. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Construct checked colored ctl from the supplied checked representation. *)
val prepare_checked_colored_ctl :
  check:(unit -> unit) ->
  report:(string ->
          (string *
           [> `Int of int
            | `List of [> `String of string ] list
            | `String of string ])
          list -> unit) ->
  string ->
  string option ->
  Config.t ->
  (Colored_slots.plan *
   (Property.t * (string * Colored_slots.ground_binding) list)
   list)
  option

(** Prepare and describe the automatic strategy, including any supplied adaptive-bound history. *)
val inspect_auto_strat :
  ?native_unfolder:string ->
  ?properties:string ->
  ?bound_history:Yojson.Safe.t list ->
  string -> Config.t -> [> `Assoc of (string * Yojson.Safe.t) list ]
