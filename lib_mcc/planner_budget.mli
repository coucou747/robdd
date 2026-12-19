(** Wall-clock budgets for optional planning work. *)

type t = { started : float; seconds : float; }
exception Exhausted

(** Create a planning budget from the configured remaining solver time. *)
val create : timeout:float -> t

(** Compute check using the checked planner budget representation. *)
val check : t -> unit

(** Elapsed wall-clock seconds since the budget started. *)
val elapsed : t -> float

(** Return the applicable resource limit. *)
val limit : t -> float
