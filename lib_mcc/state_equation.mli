(** Checked state-equation bounds and candidate firing vectors. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Compute application using the checked state equation representation. *)
val application : string -> string list -> string

(** Parse an exact numeric value from its syntax node. *)
val number : Z.t -> string

(** Return the original name of an indexed place. *)
val place_name : int -> string

(** Execute the stage or subprocess described by this module. *)
val run : check:(unit -> unit) -> string -> string list
exception Probe_expired

(** Compute equations using the checked state equation representation. *)
val equations :
  check:(unit -> unit) ->
  logic:string ->
  sort:string ->
  timeout_ms:int -> Petri_reduction.Net.t -> Buffer.t * (string -> unit)

(** The counts of actual firings satisfy the relaxed state equation. An unsatisfiable goal is
    therefore unreachable in the original network. *)
val excluded :
  ?sparse:bool ->
  check:(unit -> unit) ->
  timeout:float -> Petri_reduction.Net.t -> ('a * string) list -> 'a list

(** Propose a short nonempty multiset with zero net effect. It must still be ordered and
    replayed before it can serve as a cycle witness. *)
val balanced_firings :
  check:(unit -> unit) ->
  limit:int ->
  groups:int list list ->
  blocked:int list list -> Petri_reduction.Net.t -> int list option
type threshold_result = Excluded | Candidate of Z.t array | Unknown

(** Compute deadlock candidate using the checked state equation representation. *)
val deadlock_candidate :
  check:(unit -> unit) ->
  deadline:float ->
  ?max_firings:Z.t ->
  ?blocked:Z.t array list ->
  Petri_reduction.Net.t ->
  bounds:Z.t array ->
  certified:bool array ->
  sums:Marking_facts.sum list -> threshold_result

(** Check the state equation for a marking above the threshold. A candidate firing vector is a
    necessary-condition witness, not a reachability proof. *)
val threshold_marking :
  per_place:bool ->
  check:(unit -> unit) ->
  deadline:float ->
  Petri_reduction.Net.t -> int list -> Z.t -> threshold_result

(** A candidate firing vector is advisory. The separate exclusion query certifies the upper
    bound even when optimization is interrupted. *)
val maximize_marking :
  ?per_place:bool ->
  check:(unit -> unit) ->
  deadline:float ->
  Petri_reduction.Net.t -> int list -> (Z.t * Z.t array) option

(** Compute exclude with invariants using the checked state equation representation. *)
val exclude_with_invariants :
  check:(unit -> unit) ->
  timeout:float ->
  bounds:Z.t array ->
  certified:bool array ->
  sums:(int array * Z.t) list ->
  ?weighted_sums:((int * Z.t) list * Z.t * bool) list ->
  ('a * int list * string) list -> 'a list
