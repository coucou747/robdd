(** Independent CTL fixed-point evaluation on finite explicit graphs. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** The finite graph uses the solver's deadlock convention. AX is vacuous; strong eventuality
    and until require a successor outside their goal. *)
val make_csr :
  check:(unit -> unit) ->
  int array ->
  int array ->
  atom:(int -> Property.formula -> bool) ->
  Property.formula -> bool array

(** Construct the checked structure from the supplied parameters. *)
val make :
  check:(unit -> unit) ->
  (int * int) list array ->
  atom:(int -> Property.formula -> bool) ->
  Property.formula -> bool array

(** A frontier can omit successors. Compute lower and upper truth sets independently and report
    a verdict only when the two agree. *)
val make_prefix :
  check:(unit -> unit) ->
  successors:int list array ->
  complete:bool array ->
  atom:(int -> Property.formula -> bool option) ->
  Property.formula -> bool option
