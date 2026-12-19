(** Shared layouts, deferred values and restart schemas; no backend manager is allocated here.
    Timeouts are durations in seconds; deadlines are absolute wall-clock times. A supplied
    [check] remains the caller's cancellation hook. *)

module V :
  sig
    type t = int

    (** Compare the supplied structural or ordering values deterministically. *)
    val compare : int -> int -> int

    (** Test equality using this representation's structural equality. *)
    val equal : int -> int -> bool

    (** Build the catalogue index for the selected edition. *)
    val index : 'a -> 'a

    (** Print the supplied value to the formatter. *)
    val pp : Format.formatter -> int -> unit
  end
type legacy_layout = {
  compressed : bool;
  bounds : Z.t array;
  groups : int array list;
  width_z : int array -> Z.t;
  legacy_required : Z.t;
  ordering : Transition_order.report option;
}
type marking_constraint =
    At_most of Z.t * (int * Z.t) list
  | All of marking_constraint list
  | Any of marking_constraint list
  | Not of marking_constraint
type plan =
    Legacy of legacy_layout
  | Reduced of Reduction.t * Layout.t * (string * float) list
type restart_key =
    Counter_key of int * Z.t * Z.t
  | Exclusive_key of int list * bool
type restart_schema = {
  restart_fields : (restart_key * int array) array;
  restart_constants : Z.t option array;
  restart_bounds : Z.t array;
  restart_equations : (int * Petri_reduction.Equations.affine) list;
  restart_reservation : Layout.reservation option;
}
type 'a block_checkpoint = {
  transition_ids : string list;
  epoch : int;
  root : 'a;
}

(** Watermarks were created in chronological order from a monotonically growing reachable set.
    For a regrouped block, the oldest watermark of all its original transitions is therefore
    a common processed subset. *)
val match_block_checkpoints :
  string list array ->
  'a block_checkpoint list -> 'a block_checkpoint option array

(** Return current-frame variable positions for the configured layout. *)
val state_positions :
  Config.t -> Layout.t -> (int * int) list

(** Describe the state coordinate identities needed to translate committed roots. *)
val restart_schema : Config.t -> plan -> restart_schema option

(** A retained marking must have the same decoded fields, including the eliminated places. Only
    the width of stored binary counters may grow. *)
val restart_groups : restart_schema -> restart_schema -> int array option

(** Test whether overflow checks already committed under the old schema remain valid. *)
val restart_checks_preserved : restart_schema -> restart_schema -> bool

(** Return the state-bit identities of the restart schema. *)
val restart_bits : restart_schema -> (int * int * int) list

(** Reserve stable coordinates for adaptive extensions without dropping the old schema. *)
val reserve_restart_plan :
  check:(unit -> unit) ->
  ?previous:restart_schema -> Config.t -> plan -> plan option

(** Align a new layout with retained coordinates when a compatible reservation exists. *)
val align_restart_plan :
  check:(unit -> unit) ->
  restart_schema -> Config.t -> plan -> plan option

(** Return the coordinate translation and zero extensions when the schemas are compatible. *)
val restart_mapping :
  restart_schema -> restart_schema -> ((int * int) list * int list) option

(** Return the exact coordinate capacity required by a legacy layout. *)
val legacy_required : legacy_layout -> Z.t

(** Return the legacy layout's per-place encoding bounds. *)
val legacy_bounds : legacy_layout -> Z.t array

(** Return the original place groups of the legacy layout. *)
val legacy_groups : legacy_layout -> int array list

(** Return the ordering report retained by legacy preparation. *)
val legacy_ordering : legacy_layout -> Transition_order.report option

(** Apply with legacy group order while retaining the surrounding solver context. *)
val with_legacy_group_order :
  legacy_layout -> int array list -> legacy_layout

(** Compute ordering place support using the checked symbolic layout representation. *)
val ordering_place_support :
  ?reduction:Reduction.t -> int -> int array array -> int list array

(** Return original transition read/write supports under the selected reduction. *)
val transition_supports :
  ?check:(unit -> unit) ->
  ?reduction:Reduction.t ->
  Petri.t -> int array array -> int list array

(** Compute transition permutation using the checked symbolic layout representation. *)
val transition_permutation :
  ?check:(unit -> unit) ->
  ?reduction:Reduction.t ->
  ?comparisons:(int list * int) list ->
  ?comparison_order:string ->
  Petri.t ->
  int array array -> int array * Transition_order.report

(** Order transitions using their checked supports. *)
val transition_order :
  ?check:(unit -> unit) ->
  ?reduction:Reduction.t ->
  Petri.t ->
  int array array -> int array array * Transition_order.report

(** Construct a legacy binary layout with the explicit per-place bounds. *)
val bounded_binary : Z.t array -> legacy_layout

(** Return the coordinate capacity required by this layout or model, including its scratch
    coordinates. *)
val required_variables : plan -> Z.t

(** Construct legacy from the supplied checked representation. *)
val prepare_legacy :
  ?check:(unit -> unit) ->
  ?floor_bounds:Z.t array ->
  Petri.t -> Config.t -> legacy_layout

(** Build the module's checked plan from the supplied model and options. *)
val prepare :
  ?check:(unit -> unit) ->
  ?progress:(string -> unit) ->
  ?prefer_local_guards:bool ->
  ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list ->
  ?certified_sums:Marking_facts.sum list ->
  ?marking_certificates:bool ->
  ?comparison_supports:(Reduction.t -> (int list * int) list) ->
  Petri.t -> Config.t -> plan

(** Check the certificate for capacity before reporting a result. *)
val check_capacity : Config.backend -> string -> Z.t -> unit
module Deferred :
  sig
    type 'a state = Pending of (unit -> 'a) | Ready of 'a
    type 'a t = 'a state ref

    (** Allocate a fresh instance of the structure described by this module. *)
    val create : (unit -> 'a) -> 'a state ref

    (** Create an already evaluated deferred value. *)
    val of_value : 'a -> 'a state ref

    (** Test whether a deferred value is already evaluated. *)
    val is_val : 'a state ref -> bool

    (** Evaluate a deferred value at most once after successful completion and retain it for
        subsequent calls. *)
    val force : 'a state ref -> 'a
  end
