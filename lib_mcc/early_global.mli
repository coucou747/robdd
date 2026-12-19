(** Early global-property proofs, initial phases and exact StateSpace maxima. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Return a certified total-token upper bound when the structural argument succeeds. *)
val total_bound : check:(unit -> unit) -> Petri.t -> Z.t option

(** Extract the transition groups observed by a Liveness or QuasiLiveness formula. *)
val group_targets :
  live:bool ->
  Petri.t ->
  Property.formula option -> string list list option

(** Attempt early Liveness or QuasiLiveness proofs and publish certified evidence. *)
val global_exam :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Config.t ->
  Property.formula option ->
  (bool ->
   string ->
   (string *
    [> `Int of int
     | `List of
         [> `Assoc of
              (string * [> `List of [> `String of string ] list ]) list
          | `String of string ]
         list
     | `String of string ])
   list -> unit) ->
  unit
type phase = { entry : string; separator : string; after : Petri.t; }

(** A unique initial firing and a non-replenished place that it empties certify that the initial
    marking is disjoint from the entire suffix. Every guard on that place is impossible in
    the suffix. *)
val initial_phase : check:(unit -> unit) -> Petri.t -> phase option

(** Compute or certify the requested state-space information, reporting only exact attained
    maxima or exact completed counts. *)
val state_space :
  ?on_bounds:((string * Z.t) list -> unit) ->
  ?on_witness:(string -> Z.t -> int list -> unit) ->
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Config.t ->
  on_total:(Z.t -> unit) -> (string -> Z.t -> unit) -> unit
