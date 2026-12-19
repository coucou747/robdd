(** Compute and check invariants on colored aggregate models. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

(** Construct the aggregate P/T marking or net used by the colored analysis. *)
val aggregate : Colored_slots.plan -> Petri_reduction.Net.t

(** Construct or evaluate the supplied exact token sum. *)
val sum : Z.t -> (int * Z.t) list -> string

(** Compute boolean using the checked colored invariants representation. *)
val boolean : string -> bool -> string list -> string

(** Compile the supplied observation into a marking predicate. *)
val predicate :
  check:(unit -> unit) ->
  (string -> int) -> bool -> Property.formula -> string

(** Resolve the repository helper script used for this operation. *)
val script :
  check:(unit -> unit) ->
  query_ms:int ->
  Colored_slots.plan ->
  ('a * Property.formula * 'b) list -> string
exception Proof_budget

(** Attempt the module's certified proof procedure; publish only established conclusions. *)
val prove :
  check:(unit -> unit) ->
  timeout:float ->
  Colored_slots.plan ->
  ('a * Property.formula * bool) list -> ('a * bool) list
