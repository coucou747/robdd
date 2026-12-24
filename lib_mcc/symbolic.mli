(** Symbolic models over a caller-owned ROBDD backend. Model roots and checkpoints remain tied
    to that backend. Timeouts are durations in seconds; deadlines are absolute wall-clock
    times. A supplied [check] remains the caller's cancellation hook. *)

module V : Robdds.Intf.IndexedVariable with type t = int

module Deferred : sig
  type 'a t

  (** Evaluate a deferred value at most once after successful completion and retain it for
      subsequent calls. *)
  val force : 'a t -> 'a

  (** Test whether a deferred value is already evaluated. *)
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

(** Test whether overflow checks already committed under the old schema remain valid. *)
val restart_checks_preserved : restart_schema -> restart_schema -> bool

(** Describe the state coordinate identities needed to translate committed roots. *)
val restart_schema : Config.t -> plan -> restart_schema option

(** Reserve stable coordinates for adaptive extensions without dropping the old schema. *)
val reserve_restart_plan : check:(unit -> unit) -> ?previous:restart_schema -> Config.t -> plan -> plan option

(** Align a new layout with retained coordinates when a compatible reservation exists. *)
val align_restart_plan : check:(unit -> unit) -> restart_schema -> Config.t -> plan -> plan option

(** Return the coordinate translation and zero extensions when the schemas are compatible. *)
val restart_mapping : restart_schema -> restart_schema -> ((int * int) list * int list) option

type 'a block_checkpoint = {
  transition_ids:string list;
  epoch:int;
  root:'a;
}

(** Match committed blocks by original transition identifiers, preserving their epochs. *)
val match_block_checkpoints : string list array -> 'a block_checkpoint list -> 'a block_checkpoint option array

(** Return the coordinate capacity required by this layout or model, including its scratch
    coordinates. *)
val required_variables : plan -> Z.t

(** Return the exact coordinate capacity required by a legacy layout. *)
val legacy_required : legacy_layout -> Z.t

(** Return the legacy layout's per-place encoding bounds. *)
val legacy_bounds : legacy_layout -> Z.t array

(** Return the original place groups of the legacy layout. *)
val legacy_groups : legacy_layout -> int array list

(** Return the ordering report retained by legacy preparation. *)
val legacy_ordering : legacy_layout -> Transition_order.report option

(** Replace the order of the same legacy groups. *)
val with_legacy_group_order : legacy_layout -> int array list -> legacy_layout

(** Binary layout with explicit per-place bounds and PNML ordering. *)
val bounded_binary : Z.t array -> legacy_layout

(** Construct legacy from the supplied checked representation. *)
val prepare_legacy :
  ?check:(unit -> unit) -> ?floor_bounds:Z.t array ->
  Petri.t -> Config.t -> legacy_layout

(** [progress] runs on the calling domain. [check] can run concurrently when the configuration
    enables several workers. *)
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

  type preimage_progress

  module Model : sig

    (** Return the current-frame coordinates of a field; callers must not mutate the array. *)
    val current_bits : field -> int array

    (** Return the current-to-next coordinate pairs for a field. *)
    val field_pairs : field -> (int * int) list

    (** Return the variables quantified from a local relation's source frame. *)
    val transfer_source : transfer -> B.VarsSet.t

    (** Return the constant assignments of a mixed update. *)
    val fixed_values : mixed_update -> B.t

    (** Return the original event identifier. *)
    val event_id : event -> string

    (** Return the direct, relational or mixed local update. *)
    val event_update : event -> local_update

    (** Return the deferred local relation; forcing it may allocate backend nodes. *)
    val event_relation : event -> B.t Deferred.t

    (** Return the event's enabled-state predicate. *)
    val event_guard : event -> B.t

    (** Return the predicate detecting an enabled out-of-bounds firing. *)
    val event_overflow : event -> B.t

    (** Return the state coordinates overwritten by the event. *)
    val event_write_set : event -> int list

    (** Apply with event supports while retaining the surrounding solver context. *)
    val with_event_supports : event -> read_support:int list -> write_set:int list -> event

    (** Return the exploration groups retained by compilation. *)
    val event_groups : model -> event array array

    (** Number of independent components retained for this phase. *)
    val phase_component_count : model -> int

    (** Whether exploration removes already reached states from each frontier. *)
    val filters_frontier : model -> bool

    (** Return compiled relation partitions, forcing deferred relations if required. *)
    val relation_partitions : model -> (transfer * B.t) list option

    (** Number of retained factored relation partitions. *)
    val relation_partition_count : model -> int

    (** Return source-variable masks for the retained relation partitions. *)
    val relation_quantification_masks : model -> int list list

    (** Return the original events used for checked exploration. *)
    val explore_events : model -> event array

    (** Return the event representation used to compute images. *)
    val image_events : model -> event array

    (** Return the coordinate capacity required by this layout or model, including its scratch
        coordinates. *)
    val required_variables : model -> int

    (** Return the original P/T net retained by this model. *)
    val net : model -> Petri.t

    (** Return the configuration retained by this model. *)
    val config : model -> Config.t

    (** Same encoding and groups, with resumable block exploration selected. *)
    val with_block_delta : model -> model

    (** Return the model's encoded fields; arrays remain owned by the model. *)
    val fields : model -> field array

    (** Return the checked structural reduction, when one was used. *)
    val reduction : model -> Reduction.t option

    (** Return per-place limits; certification data distinguishes proved limits from exploration
        bounds. *)
    val bounds : model -> Z.t array

    (** Return current-state variables in the model's counting order. *)
    val vars : model -> int list

    (** Return the initial marking in place-array order. *)
    val initial : model -> B.t

    (** Return the retained events in model order. *)
    val events : model -> event array

    (** Return the shared global relation or aggregate limits. *)
    val global : model -> B.t Deferred.t

    (** Return the valid encoded state domain, forcing its deferred construction if needed. *)
    val domain : model -> B.t

    (** Construct the certified total-token domain when its representation is supported. *)
    val token_sum_domain :
        check:(unit -> unit) -> conjoin:(B.t -> B.t -> B.t) -> model -> Z.t -> B.t option

    (** Return symbolic token bits, forcing reduced-place reconstruction only when needed. *)
    val token_bits : model -> int -> B.t array

    (** Whether this place's reconstructed token bits have already been computed. *)
    val token_bits_cached : model -> int -> bool

    (** Encode equality between an original place token count and an exact value. *)
    val token_value : model -> int -> Z.t -> B.t

    (** Decode an assignment in the model's original Petri coordinates. *)
    val decode : model -> (int -> bool) -> Z.t array

    (** Encode a marking in original Petri coordinates. *)
    val marking : model -> Z.t array -> B.t

    (** Replace the initial marking with a set of valid seeds. *)
      val with_initial : model -> B.t -> model

  end

  module Compile : sig

    (** [constraints] are marking invariants already proved on the reachable states of [net].
        Place indices refer to [net]; terms are normalized. Reduced layouts may omit
        constraints that would be expensive to encode. *)
      val compile_prepared :
        ?check:(unit -> unit) -> ?progress:(string -> unit) ->
        ?profile_events:(string -> (string * Yojson.Safe.t) list -> unit) ->
        ?event_indices:int array ->
        ?constraints:marking_constraint list -> ?probe_and:(B.t -> B.t -> B.t option) ->
        ?automatic:bool -> ?and_exists_many_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        ?and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        ?and_exists_flip_bounded:(work:int -> B.VarsSet.t -> int B.VarsMap.t -> B.t -> B.t -> B.t option) ->
        ?and_exists_assign:(B.VarsSet.t -> B.t -> B.t -> B.t -> B.t) ->
        ?and_exists_assign_except:(B.VarsSet.t -> B.t -> B.t -> B.t -> B.t -> B.t) ->
        ?defer_event_relations:bool ->
        backend:Config.backend -> plan -> Petri.t -> Config.t -> model

    (** Build the corresponding checked representation before solving or evaluating it. *)
    val compile :
        ?check:(unit -> unit) -> ?progress:(string -> unit) ->
        ?profile_events:(string -> (string * Yojson.Safe.t) list -> unit) ->
        ?floor_bounds:Z.t array -> Petri.t -> Config.t -> model

  end

  module Image : sig

    (** Complete an event relation with unchanged field equalities. *)
    val full_relation : model -> event -> B.t

    (** Compute an image using a complete two-frame relation. *)
    val full_image : model -> B.t -> B.t -> B.t

    (** Apply a direct guarded assignment, existentially removing overwritten coordinates. *)
    val post_simple : B.t -> simple_update -> B.t

    (** Compute predecessors of a direct guarded assignment. *)
    val pre_simple : B.t -> simple_update -> B.t

    (** Compute successors using the supplied event or interface representation. *)
    val image : ?guarded:bool -> ?exclude:B.t -> model -> event -> B.t -> B.t

    (** Compute predecessors for one event, optionally restricted to [source]. *)
    val preimage : ?source:B.t -> model -> event -> B.t -> B.t

    (** Compute the union of event successors. *)
    val post : ?exclude:B.t -> ?profile:bfs_profile -> ?group_guards:B.t Deferred.t array -> ?check:(unit -> unit) -> model -> B.t -> B.t

    (** Number of roots currently retained by a resumable predecessor computation. *)
    val preimage_retained_roots : preimage_progress -> int

    (** Create a resumable predecessor computation; its retained roots belong to the same
        backend as the model. *)
    val start_preimage : ?source:B.t -> ?events:event array ->
        ?and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        model -> B.t -> preimage_progress

    (** Continue a predecessor computation without discarding its previously committed work. *)
    val resume_preimage : check:(unit -> unit) -> preimage_progress -> B.t

    (** Compute the union of event predecessors, respecting any source restriction. *)
    val pre : ?source:B.t -> ?and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?check:(unit -> unit) -> model -> B.t -> B.t

    (** Select deadlocked markings from the supplied reachable set. *)
    val deadlocks : ?check:(unit -> unit) -> model -> B.t -> B.t

  end

  module Explore : sig

    (** Return the original transition identifiers belonging to each exploration block. *)
    val block_transition_ids : model -> string list array

    (** [resume_verified] requires a committed reachable root, including the initial marking,
        whose overflow checks remain valid in the new model. [on_verified] receives such
        roots after successful incremental checks in the local block-delta strategy.
        [resume_closed] is indexed by the current blocks. Each watermark contains sources
        whose successors for that block are already in the committed root. [on_block_closed]
        reports these sources with their original transition IDs and chronological epoch,
        including progress within a partially completed block. *)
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

    (** Construct loop shortcuts from the supplied checked representation. *)
    val make_loop_shortcuts :
        check:(unit -> unit) ->
        and_exists_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?shortcut_budget:((unit -> B.t option) -> B.t option) ->
        ?variable_limit:int ->
        model -> ((B.t -> B.t -> B.t option) * B.t list * bool ref) list

    (** Group events by overlapping support under the supplied variable and size limits. *)
    val overlap_groups :
        check:(unit -> unit) -> variables:int -> limit:int -> event array -> event array array

    (** Check enabled outgoing firings against the encoded bounds; an uncertified exceeded bound
        raises [Bound.Overflow]. *)
    val check_overflow : ?check:(unit -> unit) -> ?profile:bfs_profile -> ?intersects:(B.t -> B.t -> bool) -> ?on_bound_exceeded:(Bound.witness -> unit) -> model -> B.t -> unit

  end

  module Phase : sig

    (** Internal closure of a certified phase. Fixed state bits are removed from the initial
        set, simple updates, and both frames of local relations. [restrict_constants]
        optionally supplies a backend cofactor operation. *)
      val specialize_phase : check:(unit -> unit) -> fixed:(int * bool) list -> known:Z.t option array ->
        ?restrict_constants:((int * bool) list -> B.t -> B.t) -> restrict:(B.t -> B.t) -> keep:(string -> bool) -> seed:B.t -> model -> model

    (** Project certified, reconstructible write-only phase coordinates. The caller restores
        them before evaluating metrics or phase crossings. *)
      val project_phase : drop:int list -> model -> model

    (** Close independent phase components using bounded local reachability certificates. Shared
        read-only coordinates are retained while private coordinates can be recoded
        injectively; [restore] recovers the original phase coordinates. Discovery precedes
        application, and overlapping writable projections are revalidated before using a
        certificate. [renew_budget] reports successful discovery, compaction, population and
        transitive application. Gains are measured per second; population reports the number
        of certificates closed, and closure reports whether it uses a factored counter
        representation. [measure_nodes] optionally samples the size of the stored roots
        under a caller-controlled budget. [retry_application_budget] can resume a partially
        applied closure on its retained source before retrying other deferred applications.
        [compaction_budget] permits a separate dense recoding of independently certified
        components before closure attempts; their exact local graphs close in these
        coordinates. Overlapping writable components can be merged under the existing local
        proof budget. [phase_symmetries] contains certified place permutations for this
        phase, and [phase_fixed] gives the fixed encoded bits. Certificates can be
        transported between matching components by checking their entry projection and
        one-step images. [population_budget] bounds resumable population closure attempts,
        with shared orbit extraction across counter slices and memory-adaptive memo
        capacities. Incomplete populations return to the transitive certificate pass;
        partial images are retained when their measured representation is smaller. When
        [persistent_population] is enabled, beneficial population histograms retain integer
        count coordinates. [count_states], [count_where] and [intersects_where] interpret
        these coordinates exactly; direct counting of [compact_root] only counts quotient
        markings. [transfer_quotient] expands distinguished members when necessary and
        retains the other populations for compatible transfers. Remaining components are
        handled by ordinary symbolic closure, and [on_compact_closure] reports their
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

  end

  module Arithmetic : sig

    (** Conjoin all operands; the empty conjunction is true. *)
    val all : B.t list -> B.t

    (** Disjoin all operands; the empty disjunction is false. *)
    val any : B.t list -> B.t

    (** Encode an exact constant in little-endian bit order. *)
    val constant_bits : int -> Z.t -> B.t array

    (** Compare unsigned little-endian symbolic bit vectors. *)
    val compare_unsigned : check:(unit -> unit) -> B.t array -> B.t array -> B.t

    (** Compare unsigned little-endian symbolic bits with an exact integer bound. *)
    val bits_le : B.t array -> Z.t -> B.t

    (** Add little-endian bit vectors at the requested width, including the input carry. *)
    val add_bits : int -> B.t array -> B.t array -> B.t -> B.t array

    (** Multiply a little-endian bit vector by an exact integer coefficient at the requested
        width. *)
    val multiply_bits : int -> B.t array -> Z.t -> B.t array

  end

  module Witness : sig

    (** With [allow_incomplete], return [None] if the supplied set omits the intermediate states
        needed to reconstruct a path. *)
      val witness :
        ?check:(unit -> unit) -> ?allow_incomplete:bool -> model -> reached:B.t -> target:B.t ->
        (string list * Z.t array list) option

  end

  module Diagnostics : sig

    (** Report the marking constraints retained or omitted during compilation. *)
    val constraint_diagnostics : model -> (string * Yojson.Safe.t) list

    (** Return completed compilation-stage timings in seconds. *)
    val preparation_timings : model -> (string * float) list

    (** Share the compiled model and roots while replacing only its mutable metrics. *)
    val with_fresh_metrics : model -> model

    (** Read the number of images already computed. *)
    val images : model -> int

    (** Read the number of exploration rounds already completed. *)
    val rounds : model -> int

    (** Read the maximum observed exploration queue size. *)
    val queue_peak : model -> int

    (** Read the number of queue or frontier merges already performed. *)
    val merges : model -> int

    (** Read accumulated time spent measuring backend nodes. *)
    val node_seconds : model -> float

    (** Read the number of overflow predicates retained by compilation. *)
    val overflow_predicates : model -> int

    (** Read the number of overflow checks eliminated by static certificates. *)
    val overflow_static_pruned : model -> int

    (** Read the number of images skipped by checked exploration conditions. *)
    val skipped_images : model -> int

    (** Return loop shortcuts already accepted by exploration. *)
    val loop_shortcuts : model -> loop_shortcut list

    (** Read the number of accepted shortcut images. *)
    val shortcut_images : model -> int

    (** Return counters for completed and abandoned block-power attempts. *)
    val block_power_metrics : model -> (string * Yojson.Safe.t) list

    (** Create mutable BFS timings and counters with a diagnostic sampling callback. *)
    val create_bfs_profile : ((string * Yojson.Safe.t) list -> unit) -> bfs_profile

    (** Sample the mutable BFS profile only when its next sampling time is due. *)
    val sample_bfs_profile_if_due : bfs_profile -> unit

    (** Publish the current BFS timings, optionally identifying the active operation. *)
    val sample_bfs_profile : ?active:string -> bfs_profile -> float -> unit

    (** Read the number of renaming operations recorded by the profile. *)
    val rename_calls : bfs_profile -> int

    (** Describe fused updates and relation-partition schedules as JSON. *)
    val assignment_fusion_json : model -> Yojson.Safe.t

    (** Serialize the model's existing exploration counters. *)
    val metrics_json : model -> Yojson.Safe.t

  end

end
