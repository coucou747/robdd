(** Allocate state and scratch coordinates, including adaptive reservations. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type assignment = Code of Z.t | Values of (int * Z.t) list
type frame = { source : int array array; target : int array array; }
type reservation = {
  slots : int array array;
  scratch : bool array;
  span : int;
}
type t = {
  state : Z.t;
  temporary : Z.t;
  required : Z.t;
  assignments : (int * assignment option) list array;
  widths : Z.t array;
  affected : int list array;
  compact : bool;
  copied : bool array;
  shared_temporaries : bool;
  union_width : int;
  positions : (int * int) list option;
  reservation : reservation option;
  ordering : Transition_order.report option;
}

(** Compute the exact encoded width of a reduced group. *)
val group_width :
  Config.t -> Reduction.t -> Reduction.group -> Z.t

(** Return the checked direct assignment available for this transition and group. *)
val assignment :
  Reduction.t ->
  Petri.transition -> Reduction.group -> assignment option

(** Map each original place to its containing group. *)
val groups_by_place : int -> Reduction.group array -> int array

(** Return groups whose updates require a relational encoding. *)
val relational_groups : ('a * 'b option) list -> 'a list

(** Construct the checked structure from the supplied parameters. *)
val make :
  ?check:(unit -> unit) ->
  Petri.t -> Config.t -> Reduction.t -> t

(** List fields by increasing bit significance. The ROBDD visits the resulting variable indices
    in reverse, so high bits are tested first. *)
val bit_order : t -> (int * int) list

(** Return the contiguous coordinate order available for this layout. *)
val contiguous_positions : t -> (int * int) list

(** Number of nodes of the conjunction of independent binary field bounds
    in the supplied increasing coordinate order, excluding affine equations. *)
val bound_domain_nodes : Reduction.t -> t -> (int * int) list -> Z.t

(** Reserve inactive high bits only for adaptive counters. Each counter also has adjacent
    scratch slots, regardless of whether its current updates require a relation. These holes
    do not belong to the state support. *)
val reserve_indices :
  check:(unit -> unit) ->
  Reduction.t -> t -> (int * int) list -> t option

(** Keep every existing coordinate, even when a counter outgrows its reserved slots. Additional
    capacity is appended so old indices remain stable. *)
val extend_reservation :
  check:(unit -> unit) ->
  Reduction.t -> t -> reservation -> int array -> t option

(** Shared frames preserve the chosen state order and insert a scratch bit next to each touched
    state bit. *)
val frame : ?interleaved:(int * int) list -> t -> changed:int list -> frame

(** Apply checked reductions and retain reconstruction information. *)
val reduce :
  ?check:(unit -> unit) ->
  ?prefer_local_guards:bool ->
  ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list ->
  ?certified_sums:Marking_facts.sum list ->
  ?marking_certificates:bool ->
  Petri.t -> Config.t -> Reduction.t

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  t ->
  [> `Assoc of
       (string *
        [> `Assoc of (string * [> `Int of int | `String of string ]) list
         | `Bool of bool
         | `String of string ])
       list ]
