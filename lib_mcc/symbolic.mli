module V : Robdds.Intf.IndexedVariable with type t = int

module Deferred : sig
  type 'a t
  val force : 'a t -> 'a
  val is_val : 'a t -> bool
end

type legacy_layout
type marking_constraint =
  | At_most of Z.t * (int * Z.t) list
  | All of marking_constraint list
  | Any of marking_constraint list
  | Not of marking_constraint

type plan =
  | Legacy of legacy_layout
  | Reduced of Reduction.t * Layout.t * (string * float) list

type restart_schema
val restart_checks_preserved : restart_schema -> restart_schema -> bool
val restart_schema : Config.t -> plan -> restart_schema option
val reserve_restart_plan : check:(unit -> unit) -> ?previous:restart_schema -> Config.t -> plan -> plan option
val align_restart_plan : check:(unit -> unit) -> restart_schema -> Config.t -> plan -> plan option
val restart_mapping : restart_schema -> restart_schema -> ((int * int) list * int list) option

type 'a block_checkpoint = {
  transition_ids:string list;
  epoch:int;
  root:'a;
}
val match_block_checkpoints : string list array -> 'a block_checkpoint list -> 'a block_checkpoint option array

val required_variables : plan -> Z.t
val legacy_required : legacy_layout -> Z.t
val legacy_bounds : legacy_layout -> Z.t array
val legacy_groups : legacy_layout -> int array list
val legacy_ordering : legacy_layout -> Transition_order.report option

(** Replace the order of the same legacy groups. *)
val with_legacy_group_order : legacy_layout -> int array list -> legacy_layout

(** Binary layout with explicit per-place bounds and PNML ordering. *)
val bounded_binary : Z.t array -> legacy_layout

val prepare_legacy :
  ?check:(unit -> unit) -> ?floor_bounds:Z.t array ->
  Petri.t -> Config.t -> legacy_layout

(** [progress] runs on the calling domain. [check] can run concurrently when
    the configuration enables several workers. *)
val prepare :
  ?check:(unit -> unit) -> ?progress:(string -> unit) ->
  ?prefer_local_guards:bool ->
  ?floor_bounds:Z.t array -> ?certified_bounds:(string * Z.t) list ->
  ?certified_sums:Marking_facts.sum list ->
  ?marking_certificates:bool ->
  ?comparison_supports:(Reduction.t -> (int list * int) list) ->
  Petri.t -> Config.t -> plan

module Make (B : Robdds.Intf.S with type var = int) : sig
  type field
  type transfer
  type mixed_update
  type event
  type model
  type bfs_profile

  type simple_update = {
    condition : B.t;
    overwritten : int list;
    assigned : B.t;
  }

  type local_update =
    | Simple of simple_update
    | Local_relation of transfer
    | Mixed of mixed_update

  type loop_shortcut = private {
    transitions : string list;
    max_repetitions : int;
    variables : int;
  }

  val current_bits : field -> int array
  val field_pairs : field -> (int * int) list
  val transfer_source : transfer -> B.VarsSet.t
  val fixed_values : mixed_update -> B.t

  val event_id : event -> string
  val event_update : event -> local_update
  val event_relation : event -> B.t Deferred.t
  val event_guard : event -> B.t
  val event_overflow : event -> B.t
  val event_write_set : event -> int list
  val with_event_supports : event -> read_support:int list -> write_set:int list -> event

  val constraint_diagnostics : model -> (string * Yojson.Safe.t) list
  val preparation_timings : model -> (string * float) list
  val event_groups : model -> event array array
  val phase_component_count : model -> int
  val filters_frontier : model -> bool
  val relation_partitions : model -> (transfer * B.t) list option
  val relation_partition_count : model -> int
  val relation_quantification_masks : model -> int list list
  val explore_events : model -> event array
  val image_events : model -> event array
  val required_variables : model -> int
  val net : model -> Petri.t
  val config : model -> Config.t
  val fields : model -> field array
  val reduction : model -> Reduction.t option
  val bounds : model -> Z.t array
  val vars : model -> int list
  val initial : model -> B.t
  val events : model -> event array
  val global : model -> B.t Deferred.t

  val with_fresh_metrics : model -> model
  val images : model -> int
  val rounds : model -> int
  val queue_peak : model -> int
  val merges : model -> int
  val node_seconds : model -> float
  val overflow_predicates : model -> int
  val overflow_static_pruned : model -> int
  val skipped_images : model -> int
  val loop_shortcuts : model -> loop_shortcut list
  val shortcut_images : model -> int
  val block_power_metrics : model -> (string * Yojson.Safe.t) list

  (** [constraints] are marking invariants already proved on the reachable
      states of [net]. Place indices refer to [net]; terms are normalized.
      Reduced layouts may omit constraints that would be expensive to encode. *)
  val compile_prepared :
    ?check:(unit -> unit) -> ?progress:(string -> unit) ->
    ?profile_events:(string -> (string * Yojson.Safe.t) list -> unit) ->
    ?constraints:marking_constraint list -> ?probe_and:(B.t -> B.t -> B.t option) ->
    ?automatic:bool -> ?and_exists_assign:(B.VarsSet.t -> B.t -> B.t -> B.t -> B.t) ->
    ?and_exists_assign_except:(B.VarsSet.t -> B.t -> B.t -> B.t -> B.t -> B.t) ->
    ?defer_event_relations:bool ->
    backend:Config.backend -> plan -> Petri.t -> Config.t -> model

  (** Internal closure of a certified phase. Fixed state bits are removed
      from the initial set, simple updates, and both frames of local relations.
      [restrict_constants] optionally supplies a backend cofactor operation. *)
  val specialize_phase : check:(unit -> unit) -> fixed:(int * bool) list -> known:Z.t option array ->
    ?restrict_constants:((int * bool) list -> B.t -> B.t) -> restrict:(B.t -> B.t) -> keep:(string -> bool) -> seed:B.t -> model -> model

  (** Project certified, reconstructible write-only phase coordinates.
      The caller restores them before evaluating metrics or phase crossings. *)
  val project_phase : drop:int list -> model -> model

  val compile :
    ?check:(unit -> unit) -> ?progress:(string -> unit) ->
    ?profile_events:(string -> (string * Yojson.Safe.t) list -> unit) ->
    ?floor_bounds:Z.t array -> Petri.t -> Config.t -> model

  val block_transition_ids : model -> string list array

  (** [resume_verified] requires a committed reachable root, including the
      initial marking, whose overflow checks remain valid in the new model.
      [on_verified] receives such roots after successful incremental checks
      in the local block-delta strategy. [resume_closed] is indexed by the
      current blocks. Each watermark contains sources whose successors for
      that block are already in the committed root. [on_block_closed] reports
      these sources with their original transition IDs and chronological
      epoch, including progress within a partially completed block. *)
  val explore :
    ?check:(unit -> unit) -> ?on_round:(int -> unit) ->
    ?on_states:(B.t -> unit) -> ?on_frontier:(B.t -> B.t -> unit) ->
    ?on_bound_exceeded:(Bound.witness -> unit) -> ?profile:bfs_profile ->
    ?and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
    ?resume:B.t -> ?resume_verified:bool -> ?resume_closed:(int * B.t) option array ->
    ?on_reached:(B.t -> unit) -> ?on_verified:(B.t -> unit) ->
    ?on_block_closed:(int -> string list -> int -> B.t -> unit) ->
    ?intersects:(B.t -> B.t -> bool) ->
    ?close_below:(level:int -> close:(check:(unit -> unit) -> B.t -> B.t) -> B.t -> (B.t * int * int) option) ->
    ?saturation_budget:((unit -> B.t option) -> B.t option) ->
    ?shortcut_budget:((unit -> B.t option) -> B.t option) ->
    ?shortcut_variable_limit:int ->
    model -> B.t

  type phase_transfer = {
    quotient_root:B.t;
    quotient_key:int list list;
    expand_quotient:B.t -> B.t;
  }

  type phase_closure = {
    compact_root:B.t;
    compact_vars:int list;
    restore:unit -> B.t;
    translate:B.t -> B.t;
    count_states:unit -> Z.t;
    count_where:B.t -> Z.t;
    intersects_where:B.t -> bool;
    transfer_quotient:reads:B.t list -> writes:B.VarsSet.t -> (B.t -> B.t) -> phase_transfer option;
    auxiliary_details:(string * Yojson.Safe.t) list;
  }

  (** Close independent phase components using bounded local reachability
      certificates. Shared read-only coordinates are retained while private
      coordinates can be recoded injectively; [restore] recovers the original
      phase coordinates. Discovery precedes application, and overlapping
      writable projections are revalidated before using a certificate.
      [renew_budget] reports successful discovery, compaction, population
      and transitive application. Gains are measured per second; population
      reports the number of certificates closed, and closure reports
      whether it uses a factored counter representation. [measure_nodes] optionally
      samples the size of the stored roots under a caller-controlled budget.
      [retry_application_budget] can resume a partially applied closure on
      its retained source before retrying other deferred applications.
      [compaction_budget] permits a separate dense recoding of independently
      certified components before closure attempts; their exact local graphs
      close in these coordinates. Overlapping writable components can be
      merged under the existing local proof budget. [phase_symmetries] contains
      certified place permutations for this phase, and [phase_fixed] gives
      the fixed encoded bits. Certificates can be transported between matching
      components by checking their entry projection and one-step images.
      [population_budget] bounds resumable population closure attempts,
      with shared orbit extraction across counter slices and memory-adaptive
      memo capacities. Incomplete populations return to the transitive
      certificate pass; partial images are retained when their measured
      representation is smaller. When [persistent_population] is enabled, beneficial population histograms
      retain integer count coordinates. [count_states], [count_where] and
      [intersects_where] interpret these coordinates exactly; direct counting
      of [compact_root] only counts quotient markings. [transfer_quotient]
      expands distinguished members when necessary and retains the other
      populations for compatible transfers. Remaining components are handled
      by ordinary symbolic closure, and [on_compact_closure] reports their
      successful compact graph closures to the caller's budget controller. *)
  val explore_phase_auxiliary :
    check:(unit -> unit) ->
    budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?application_budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?retry_application_budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?renew_budget:([ `Proof | `Compaction of float | `Population of float * bool * int | `Application of float * bool ] -> unit) ->
    ?materialization_budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?compaction_budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?population_budget:((check:(unit -> unit) -> unit) -> bool) ->
    ?persistent_population:bool ->
    ?and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
    ?on_compact_closure:(float -> unit) ->
    ?on_compaction:(unit -> unit) ->
    ?phase_symmetries:int array list ->
    ?phase_fixed:(int * bool) list ->
    ?measure_nodes:(B.t list -> int option) ->
    ?variable_limit:int ->
    intersects:(B.t -> B.t -> bool) -> on_round:(int -> unit) ->
    ?on_auxiliary:(string -> (string * Yojson.Safe.t) list -> unit) ->
    model -> phase_closure

  val make_loop_shortcuts :
    check:(unit -> unit) ->
    and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
    ?shortcut_budget:((unit -> B.t option) -> B.t option) ->
    ?variable_limit:int ->
    model -> ((B.t -> B.t -> B.t option) * B.t list * bool ref) list

  val overlap_groups :
    check:(unit -> unit) -> variables:int -> limit:int -> event array -> event array array

  val all : B.t list -> B.t
  val any : B.t list -> B.t
  val domain : model -> B.t
  val token_sum_domain :
    check:(unit -> unit) -> conjoin:(B.t -> B.t -> B.t) -> model -> Z.t -> B.t option
  val token_bits : model -> int -> B.t array
  val token_bits_cached : model -> int -> bool
  val token_value : model -> int -> Z.t -> B.t
  val constant_bits : int -> Z.t -> B.t array
  val compare_unsigned : check:(unit -> unit) -> B.t array -> B.t array -> B.t
  val bits_le : B.t array -> Z.t -> B.t
  val add_bits : int -> B.t array -> B.t array -> B.t -> B.t array
  val multiply_bits : int -> B.t array -> Z.t -> B.t array

  val full_relation : model -> event -> B.t
  val full_image : model -> B.t -> B.t -> B.t
  val post_simple : B.t -> simple_update -> B.t
  val pre_simple : B.t -> simple_update -> B.t
  val image : ?guarded:bool -> model -> event -> B.t -> B.t
  val preimage : ?source:B.t -> model -> event -> B.t -> B.t
  val post : ?profile:bfs_profile -> ?group_guards:B.t Deferred.t array -> ?check:(unit -> unit) -> model -> B.t -> B.t
  type preimage_progress
  val preimage_retained_roots : preimage_progress -> int
  val start_preimage : ?source:B.t -> ?events:event array ->
    ?and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
    model -> B.t -> preimage_progress
  val resume_preimage : check:(unit -> unit) -> preimage_progress -> B.t
  val pre : ?source:B.t -> ?and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
    ?check:(unit -> unit) -> model -> B.t -> B.t
  val deadlocks : ?check:(unit -> unit) -> model -> B.t -> B.t
  val decode : model -> (int -> bool) -> Z.t array
  val marking : model -> Z.t array -> B.t

  (** Replace the initial marking with a set of valid seeds. *)
  val with_initial : model -> B.t -> model

  (** With [allow_incomplete], return [None] if the supplied set omits the
      intermediate states needed to reconstruct a path. *)
  val witness :
    ?check:(unit -> unit) -> ?allow_incomplete:bool -> model -> reached:B.t -> target:B.t ->
    (string list * Z.t array list) option

  val check_overflow : ?check:(unit -> unit) -> ?profile:bfs_profile -> ?intersects:(B.t -> B.t -> bool) -> ?on_bound_exceeded:(Bound.witness -> unit) -> model -> B.t -> unit

  val create_bfs_profile : ((string * Yojson.Safe.t) list -> unit) -> bfs_profile
  val sample_bfs_profile_if_due : bfs_profile -> unit
  val sample_bfs_profile : ?active:string -> bfs_profile -> float -> unit
  val rename_calls : bfs_profile -> int
  val assignment_fusion_json : model -> Yojson.Safe.t
  val metrics_json : model -> Yojson.Safe.t
end
