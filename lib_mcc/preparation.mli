(** Coordinate structural preparation and its budgets. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

(** Compute inspect using the checked preparation representation. *)
val inspect :
  ?check:(unit -> unit) ->
  Petri.t ->
  Config.t -> [> `Assoc of (string * Yojson.Safe.t) list ]

(** Return the coordinate allocations of the retained subspaces. *)
val layouts :
  ?check:(unit -> unit) ->
  Petri.t ->
  Config.t ->
  [> `Assoc of (string * [> `Assoc of (string * Yojson.Safe.t) list ]) list ]
