(** Sound partial CTL answers from prefixes, lassos and concrete observations. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Publish CTL answers justified by checked concrete lassos. Failure to find a lasso publishes
    no answer. *)
val ctl_lassos :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Property.t list ->
  (string -> bool -> (string list * int) list -> unit) -> unit

(** Build a bounded concrete prefix and return only answers justified by that prefix; [None]
    means undecided. *)
val ctl_prefix :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t -> Property.formula -> bool option

(** [step] requires a genuine firing between the initial marking and the witness. In the other
    direction, a globally impossible target refutes the request regardless of the initial
    marking's outgoing firings. *)
val target :
  Property.formula -> (Property.formula * bool * bool) option

(** Distance to a Boolean fireability goal. Score how many tokens are missing from guards, or
    would have to move to disable a guard. This only guides choices among actual enabled
    firings. *)
val combine_answers : bool -> bool option list -> bool option

(** Build an incremental observer and a completion predicate. Published answers are removed from
    its pending set. *)
val observer :
  check:(unit -> unit) ->
  compile:(Property.formula -> 'a -> bool) ->
  publish:(string -> bool -> 'b -> unit) ->
  Property.t list -> (int -> 'a -> 'b -> unit) * (unit -> bool)
