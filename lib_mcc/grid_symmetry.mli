(** Checked coordinate symmetries and grid quotients. Timeouts are durations in seconds;
    deadlines are absolute wall-clock times. A supplied [check] remains the caller's
    cancellation hook. *)

type group = { generators : int array list; permutations : int array list; }

(** A cyclic subgroup of a certified family also preserves synchronizing arcs. Its explicit
    orbit and stabilizer fit without enumerating S_n. *)
val coupled_population :
  check:(unit -> unit) -> Petri.t -> group option

(** Compute rename using the checked grid symmetry representation. *)
val rename : 'a array -> (int * 'b) list -> ('a * 'b) list

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect :
  check:(unit -> unit) -> prefer_axes:bool -> Petri.t -> group option

(** Adaptive bounds need only place orbits, not the explicit permutation group. Reuse an
    existing certificate or discover generators on demand. *)
val certified_place_orbits :
  check:(unit -> unit) ->
  deadline:float ->
  ?group:group ->
  ?local_families:Symmetry.family list ->
  Petri.t -> int list array
type counts = {
  markings : Z.t;
  deadlocks : Z.t;
  firings : Z.t;
  maximum_sum : Z.t;
  maximum_place : Z.t;
}
type result =
    Complete of counts
  | Deadlock of string list * Z.t array list
  | Incomplete
type metrics = {
  mutable states : int;
  mutable examined : int;
  mutable initial_enabled : int;
  mutable initial_orbits : int;
}

(** Allocate a fresh set of mutable model counters. *)
val metrics : unit -> metrics

(** Explore from the configured initial set, invoking progress callbacks during work. Overflow
    reports preserve original Petri coordinates. *)
val explore :
  check:(unit -> unit) ->
  deadline:float ->
  limit:int ->
  stop_at_deadlock:bool -> metrics -> group -> Petri.t -> result
