(** Mutable certified facts shared between proof passes; ownership stays with the caller.
    Timeouts are durations in seconds; deadlines are absolute wall-clock times. A supplied
    [check] remains the caller's cancellation hook. *)

type t

(** Allocate a fresh instance of the structure described by this module. *)
val create : Petri.t -> t

(** Tighten the retained certified total-token bound. *)
val cap_total : t -> Z.t -> unit

(** Return a certified total-token upper bound when the structural argument succeeds. *)
val total_bound : t -> Z.t option

(** Return certified token-sum upper bounds. *)
val sum_bounds : t -> (int array * Z.t) list

(** A refuted reachability target is absent from every reachable marking. *)
val forbid : t -> Property.formula -> unit

(** Return the certified invariants currently retained by the analysis. *)
val invariants : t -> (Property.formula -> 'a) -> 'a list

(** Record a proved temporal answer as reusable certified marking facts when permitted. *)
val learn_ltl :
  remember:(Property.formula -> bool) ->
  t -> Property.formula -> bool -> unit

(** Simplify using the module's retained checked facts. *)
val simplify : t -> Property.formula -> Property.formula

(** These targets are upward closed, so a completed backward coverability search can prove that
    they are unreachable even on an unbounded net. *)
val demands :
  ?multi_place:bool ->
  check:(unit -> unit) ->
  transition:(string -> Petri.transition) ->
  t -> Property.formula -> Petri.Arcs.arcs list option

(** Return the named bounds established by retained certificates. *)
val certified_bounds : t -> (string * Z.t) list

(** Apply checked reductions and retain reconstruction information. *)
val reduce :
  check:(unit -> unit) ->
  t ->
  (Petri.t * (Property.formula -> Property.formula) *
   (string * [> `Int of int ]) list)
  option
