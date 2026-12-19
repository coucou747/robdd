(** Verified linear marking facts and exact integer rewrites. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type sum = { terms : (int * Z.t) list; limit : Z.t; exact : bool; }

(** Close a unit sum by adding places that pay for an increase. The answer is certified only
    after the sum has nonpositive change on every transition. *)
val nonincreasing_unit_sum :
  check:(unit -> unit) ->
  ?tie_break:(int -> int) -> Petri.t -> int -> sum option

(** Construct verified marking sums from the supplied invariant vectors. *)
val sums :
  check:(unit -> unit) ->
  initial:Z.t array ->
  vectors:Z.t array array -> (int array * Z.t) list -> sum list

(** Complete a signed conservation law by adding exact, positive laws that pay for its negative
    coefficients. Unlike pairwise combinations, this can combine any number of disjoint
    local conservation laws with a global balance. All resulting coefficients and the
    incidence identity are checked on the original net before the result is used. *)
val complete_positive :
  ?limits:Z.t option array ->
  check:(unit -> unit) ->
  Petri.t ->
  initial:Z.t array ->
  basis:Z.t array array ->
  positive:Z.t array array ->
  unit_sums:int array list -> uncovered:bool array -> Z.t array array

(** Bound a sum of all places by a cover of certified positive marking sums. Overlap is allowed
    because tokens and all coefficients are nonnegative. Replace individual bounds only when
    the cover improves them or supplies a bound for a previously uncovered place. *)
val total_upper :
  check:(unit -> unit) -> bounds:Z.t option array -> sum list -> Z.t option

(** Index positive sums by the places mentioned in a guard. A lower bound outside a sum cannot
    contribute to its infeasibility. *)
val guard_checker :
  check:(unit -> unit) ->
  limits:Z.t option array -> sum list -> (int * Z.t) list -> bool

(** Combine sparse token requirements by taking each place's maximum demand. *)
val merge_guards : ('a * Z.t) list -> ('a * Z.t) list -> ('a * Z.t) list

(** Compute rewrite linear using the checked marking facts representation. *)
val rewrite_linear :
  bounds:Z.t array ->
  sum list -> Z.t * (int * Z.t) list -> Z.t * (int * Z.t) list
