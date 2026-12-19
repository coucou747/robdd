(** LTL prefix and lasso semantics, witness construction and replay. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Simplify an LTL formula to a constant when structural facts suffice. *)
val ltl_constant :
  (Property.formula -> Property.formula) ->
  Property.formula -> bool option
val ltl_boolean :
  (Property.formula -> Property.formula) ->
  bool -> Property.formula list -> bool option

(** Evaluate a finite lasso with a caller-supplied atom evaluator. *)
val ltl_holds_with :
  check:(unit -> unit) ->
  atom:(Property.formula -> int -> bool) ->
  int -> int -> Property.formula -> bool

(** Evaluate an LTL formula on a finite marking sequence with the given loop entry. *)
val ltl_holds :
  check:(unit -> unit) ->
  Petri.t ->
  Z.t array array -> int -> Property.formula -> bool

(** A nonincreasing nonnegative sum stays empty once it reaches zero. Monotone signed
    expressions also preserve a comparison once it holds on the side towards which the
    expression moves. *)
val absorbing_ltl :
  check:(unit -> unit) ->
  Petri.t ->
  Z.t array array -> Property.formula -> bool option

(** Replay the proposed firings and check the loop boundary; reject invalid or disabled firings
    with [None]. *)
val replay_ltl_cycle :
  check:(unit -> unit) ->
  Petri.t -> loop:int -> string option list -> Z.t array array option

(** For a finite prefix, unknown suffix values remain unknown. In particular globally and strong
    until cannot be concluded from an unfinished prefix. *)
val ltl_prefix :
  simplify:(Property.formula -> Property.formula) ->
  concrete:(Property.formula -> 'a -> bool) ->
  Property.formula -> 'a array -> bool option

(** Search concrete paths directed at unresolved LTL obligations and replay every reported
    prefix or lasso. *)
val targeted_ltl_witnesses :
  check:(unit -> unit) ->
  simplify:(Property.formula -> Property.formula) ->
  ?on_prefix:(string list -> Z.t array array -> unit) ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (check:(unit -> unit) -> string list -> Z.t array array -> int -> unit) ->
  unit

(** Search and replay short concrete LTL counterexamples within the supplied deadline. *)
val short_ltl_witnesses :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (string -> bool -> (string list * int) option -> unit) -> unit

(** Search for replayable circuits satisfying the guarded LTL witness obligations. *)
val guarded_ltl_circuits :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (check:(unit -> unit) -> string list -> Z.t array array -> int -> unit) ->
  unit

(** A counterexample to GF p has a reachable cycle entirely outside p. Prefer increasing the
    violated comparison until that region is reached, then sample firings that stay in it
    and try comparison-preserving circuits. *)
val ltl_recurrence_witnesses :
  check:(unit -> unit) ->
  deadline:float ->
  Petri.t ->
  Ltl_structure.t ->
  Property.t list ->
  (check:(unit -> unit) -> string list -> Z.t array array -> int -> unit) ->
  unit
