(** Symmetries that preserve the observations of P/T properties. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

type permutation = { places : int array; events : int array; }

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect : check:(unit -> unit) -> Petri.t -> permutation list

(** Compute preserving using the checked pt observation symmetry representation. *)
val preserving :
  check:(unit -> unit) ->
  Petri.t ->
  Property.formula list -> permutation list -> permutation list

(** Canonicalize the supplied value under the checked equivalence. *)
val normalize :
  check:(unit -> unit) -> permutation list -> Z.t array -> Z.t array

(** Return the retained finite graph. *)
val graph :
  check:(unit -> unit) ->
  limit:int ->
  Petri.t -> permutation list -> Z.t array array * int list array

(** Check the certificate for ctl before reporting a result. *)
val prove_ctl :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Property.t list -> (string -> bool -> int -> unit) -> unit
