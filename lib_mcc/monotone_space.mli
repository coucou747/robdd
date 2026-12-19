(** Certified monotone-phase decomposition and exact symbolic phase counting. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type marker = {
  place : int;
  initial : bool;
  changes : int list;
  readers : int;
}
type key = int * int
type plan = private {
  net : Petri.t;
  reduction : Reduction.t;
  family : marker array;
  roles : Symmetry.family option;
  swaps : int array array;
  singles : marker array;
  controls : marker array;
  moves : int list array;
  derived : (int * int * int list) list;
  needs : int list array;
  sums : Marking_facts.sum list;
  stride : int;
}
exception Reject of string

(** Return diagnostic fields describing the supplied plan or result. *)
val diagnostics :
  plan ->
  (string * [> `Int of int | `List of [> `String of string ] list ]) list

(** Build the module's checked plan from the supplied model and options. *)
val prepare :
  check:(unit -> unit) ->
  families:Symmetry.family list ->
  ?sum_cap:Z.t ->
  Petri.t -> Config.t -> Symbolic.plan -> plan option

(** Return the constant assignments of a mixed update. *)
val fixed_values :
  check:(unit -> unit) -> plan -> int * int -> Z.t option array
type edge = Internal | Crossing of key | Noncanonical | Impossible

(** Classify a phase transition as internal, crossing, noncanonical or impossible. *)
val edge : plan -> int * int -> int -> edge

(** Test whether an event is compatible with the supplied fixed phase values. *)
val possible :
  Z.t option array -> bool array -> Petri.transition -> bool

(** Compute the exact binomial coefficient. *)
val choose : int -> int -> Z.t

module type Bdd = sig
  include Robdds.Intf.S with type var=int
  val restrict_constants : (int * bool) list -> t -> t
  val and_exists_many : VarsSet.t -> t -> t array -> t array
  val and_exists_assign : VarsSet.t -> t -> t -> t -> t
  val and_exists_assign_except : VarsSet.t -> t -> t -> t -> t -> t
  val intersects : t -> t -> bool
  val with_operation_check : check:(unit -> unit) -> (unit -> 'a) -> 'a
end

type result = {
  states : Z.t;
  transitions : Z.t;
  max_tokens : Z.t;
  max_place : Z.t;
  phases : int;
  peak_bits : int;
  peak_internal : int;
}
module Make :
  (B : Bdd) ->
    sig

      type frame = { values : Z.t option array; fixed : (int * bool) list; }
      type entry = {
        mutable seed : B.t;
        mutable quotients : (key * Symbolic.Make(B).phase_transfer) list;
        may : bool array;
      }

      (** All passes draw from the same phase allowance. Reserve half of the admissible phase
          time for transitive applications and reconstruction; preparation can borrow within
          its half when it demonstrates progress. *)
      val phase_budget :
        now:(unit -> float) ->
        check:(unit -> unit) ->
        auxiliary_remaining:float ref ->
        materialization_estimate:float ref ->
        available:float ->
        backlog:int ->
        may_cross:bool ->
        (unit -> (string * [> `Float of float | `Int of int ]) list) *
        ((check:(unit -> unit) -> unit) -> bool) *
        (retry:bool -> (check:(unit -> unit) -> unit) -> bool) *
        ((check:(unit -> unit) -> unit) -> bool) *
        ((check:(unit -> unit) -> unit) -> bool) *
        ((check:(unit -> unit) -> unit) -> bool) * (B.t list -> int option) *
        ([< `Application of float * bool
          | `Compaction of float
          | `Population of float * bool * int
          | `Proof ] ->
         unit) *
        (float -> unit)

      (** Count closed phases and their four exact MCC metrics. If no total
          maximum is supplied, use the initial total only when it attains the
          sum of individually certified global bounds. *)
      val solve :
        check:(unit -> unit) ->
        progress:(string -> (string * Yojson.Safe.t) list -> unit) ->
        ?on_states_complete:(Z.t -> unit) ->
        backend:Config.backend ->
        known_max_tokens:Z.t option ->
        known_max_place:Z.t option ->
        Symbolic.plan ->
        Petri.t -> Config.t -> plan -> result
    end
