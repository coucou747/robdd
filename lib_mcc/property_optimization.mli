(** Coordinate bounded reductions and partial property proofs. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Backends accept only certified reductions. A pass can make progress by changing the model or
    by publishing another verdict. *)
val run :
  check:(unit -> unit) ->
  available:(unit -> bool) ->
  pending:(unit -> 'a list) ->
  prove:(pass:int -> 'b -> unit) ->
  reduce:('b -> 'b option) ->
  symmetry:('b -> 'c) -> split:('b -> 'c -> unit) -> 'b -> 'b

(** A proof of absence of a disjunction is also a proof of absence of each alternative. Keep all
    other predicates intact. *)
val absent_parts :
  (Property.formula -> unit) -> Property.formula -> unit

(** Return the facts already established by this computation. *)
val known :
  absent:(Property.formula -> bool) ->
  Property.formula -> bool option

(** Compute rewrite using the checked property optimization representation. *)
val rewrite :
  ?absent:(Property.formula -> bool) ->
  check:(unit -> unit) ->
  dead:(string -> bool) ->
  constant:(string -> Z.t option) ->
  Property.formula -> Property.formula
