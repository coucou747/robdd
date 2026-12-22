(** Shared model types, mutable metrics, legacy compilation and token access. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Create a deferred computation whose successful result is memoized. *)
      val defer :
        (unit -> 'a) -> 'a Symbolic_layout.Deferred.state ref

      (** Conjoin all operands; the empty conjunction is true. *)
      val all : B.t list -> B.t

      (** Disjoin all operands; the empty disjunction is false. *)
      val any : B.t list -> B.t

      (** Construct boolean equivalence of two symbolic predicates. *)
      val eq : B.t -> B.t -> B.t
      type field = {
        current : int array;
        next : int array;
        slot : int option;
      }
      type simple_update = {
        condition : B.t;
        overwritten : int list;
        assigned : B.t;
      }
      type transfer = {
        source : B.VarsSet.t;
        target : B.VarsSet.t;
        enter_source : int B.VarsMap.t;
        leave_source : int B.VarsMap.t;
        enter_target : int B.VarsMap.t;
        leave_target : int B.VarsMap.t;
      }
      type mixed_update = {
        movement : transfer;
        project_source : B.VarsSet.t;
        project_target : B.VarsSet.t;
        fixed_values : B.t;
      }
      type local_update =
          Simple of simple_update
        | Local_relation of transfer
        | Mixed of mixed_update

      (** Construct checked source and target renaming maps. *)
      val renamings :
        (B.var * B.var) list -> B.var B.VarsMap.t * B.var B.VarsMap.t

      (** Construct the source/target coordinate transfer and its renamings. *)
      val transfer :
        ?source_map:(B.var * B.var) list ->
        target_map:(B.var * B.var) list -> (B.var * B.var) list -> transfer

      (** Compute paired transfer using the checked symbolic model representation. *)
      val paired_transfer : (B.var * B.var) list -> transfer

      (** Pair current and next bit arrays in order; their lengths must match. *)
      val pair_bits : 'a array -> 'b array -> ('a * 'b) list

      (** Return the current-to-next coordinate pairs for a field. *)
      val field_pairs : field -> (int * int) list
      type loop_shortcut = {
        transitions : string list;
        max_repetitions : int;
        variables : int;
      }
      type metrics = {
        mutable images : int;
        mutable preimages : int;
        mutable rounds : int;
        mutable queue_peak : int;
        mutable merges : int;
        mutable peak_nodes : int;
        mutable node_seconds : float;
        mutable overflow_predicates : int;
        mutable overflow_static_pruned : int;
        mutable skipped_images : int;
        mutable factored_families : int;
        mutable factored_transitions : int;
        mutable factored_factors : int;
        mutable planning_seconds : float;
        mutable planning_budget_seconds : float;
        mutable planning_budget_exhausted : bool;
        mutable same_write_unions : int;
        mutable same_write_merged : int;
        mutable transform_certificates : Transform_contract.t list;
        mutable loop_shortcuts : loop_shortcut list;
        mutable shortcut_images : int;
        mutable block_power_probes : int;
        mutable block_power_plans : int;
        mutable block_power_images : int;
        mutable block_power_hits : int;
        mutable block_power_max : int;
        mutable suffix_probes : int;
        mutable suffix_successes : int;
        mutable suffix_closures : int;
        mutable suffix_cache_hits : int;
      }

      (** Allocate a fresh set of mutable model counters. *)
      val metrics : unit -> metrics
      type assignment_key =
          Fixed of (int * Layout.assignment) list
        | Fixed_and_moving of (int * Layout.assignment) list *
            (int * Z.t) list
      type event = {
        provenance : string list;
        update : local_update;
        assignment_key : assignment_key option;
        same_write_union : bool;
        read_support : int list;
        write_set : int list;
        relation : B.t Symbolic_layout.Deferred.t;
        guard : B.t;
        overflow : B.t;
        affected : int list;
        level : int;
        id : string;
      }
      type relation_partition = {
        movement : transfer;
        factors :
          (B.t Symbolic_layout.Deferred.t * B.VarsSet.t) array;
        written : B.VarsSet.t;
        relation : B.t Symbolic_layout.Deferred.t;
        schedule : Symbolic_plan.schedule;
        expression : Symbolic_plan.relation;
        state_plan : Symbolic_plan.states;
        cache_key : string;
      }
      type effect_fusion_stats = {
        before : int;
        after : int;
        families : int;
        fused_transitions : int;
      }
      type model = {
        phase_components : (int * int) list option;
        phase_image : (event -> B.t -> B.t) option;
        and_exists_many_bounded : (work:int -> B.VarsSet.t -> B.t -> B.t array -> B.t array) option;
        and_exists_many : (B.VarsSet.t -> B.t -> B.t array -> B.t array) option;
        and_exists_flip_bounded : (work:int -> B.VarsSet.t -> int B.VarsMap.t -> B.t -> B.t -> B.t option) option;
        and_exists_assign_except :
          (B.VarsSet.t -> B.t -> B.t -> B.t -> B.t -> B.t) option;
        and_exists_assign : (B.VarsSet.t -> B.t -> B.t -> B.t -> B.t) option;
        constraint_diagnostics : (string * Yojson.Safe.t) list;
        preparation_timings : (string * float) list;
        event_groups : event array array;
        filter_frontier : bool;
        relation_partitions : relation_partition list option;
        explore_events : event array;
        image_events : event array;
        preimage_events : event array;
        effect_fusion_stats : effect_fusion_stats;
        metrics : metrics;
        required_variables : int;
        net : Petri.t;
        config : Config.t;
        fields : field array;
        place_support : int list array;
        dependency : Dependency.t option;
        tokens : B.t array Symbolic_layout.Deferred.t array option;
        reduction : Reduction.t option;
        bounds : Z.t array;
        certified : bool array;
        vars : int list;
        domain : B.t Symbolic_layout.Deferred.t;
        initial : B.t;
        events : event array;
        global : B.t Symbolic_layout.Deferred.t;
      }

      (** Return the current-frame coordinates of a field; callers must not mutate the array. *)
      val current_bits : field -> int array

      (** Return the variables quantified from a local relation's source frame. *)
      val transfer_source : transfer -> B.VarsSet.t

      (** Return the constant assignments of a mixed update. *)
      val fixed_values : mixed_update -> B.t

      (** Return the original event identifier. *)
      val event_id : event -> string

      (** Return the direct, relational or mixed local update. *)
      val event_update : event -> local_update

      (** Return the deferred local relation; forcing it may allocate backend nodes. *)
      val event_relation : event -> B.t Symbolic_layout.Deferred.t

      (** Return the event's enabled-state predicate. *)
      val event_guard : event -> B.t

      (** Return the predicate detecting an enabled out-of-bounds firing. *)
      val event_overflow : event -> B.t

      (** Return the state coordinates overwritten by the event. *)
      val event_write_set : event -> int list

      (** Apply with event supports while retaining the surrounding solver context. *)
      val with_event_supports :
        event -> read_support:int list -> write_set:int list -> event

      (** Report the marking constraints retained or omitted during compilation. *)
      val constraint_diagnostics : model -> (string * Yojson.Safe.t) list

      (** Return completed compilation-stage timings in seconds. *)
      val preparation_timings : model -> (string * float) list

      (** Return the exploration groups retained by compilation. *)
      val event_groups : model -> event array array

      (** Number of independent components retained for this phase. *)
      val phase_component_count : model -> int

      (** Whether exploration removes already reached states from each frontier. *)
      val filters_frontier : model -> bool

      (** Number of retained factored relation partitions. *)
      val relation_partition_count : model -> int

      (** Return source-variable masks for the retained relation partitions. *)
      val relation_quantification_masks : model -> B.VarsSet.elt list list

      (** Return compiled relation partitions, forcing deferred relations if required. *)
      val relation_partitions : model -> (transfer * B.t) list option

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

      (** Keep the encoding and event groups, selecting resumable block exploration. *)
      val with_block_delta : model -> model

      (** Return the model's encoded fields; arrays remain owned by the model. *)
      val fields : model -> field array

      (** Return the checked structural reduction, when one was used. *)
      val reduction : model -> Reduction.t option

      (** Return per-place limits; certification data distinguishes proved limits from
          exploration bounds. *)
      val bounds : model -> Z.t array

      (** Return current-state variables in the model's counting order. *)
      val vars : model -> int list

      (** Return the initial marking in place-array order. *)
      val initial : model -> B.t

      (** Return the retained events in model order. *)
      val events : model -> event array

      (** Return the shared global relation or aggregate limits. *)
      val global : model -> B.t Symbolic_layout.Deferred.t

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
      val block_power_metrics : model -> (string * [> `Int of int ]) list

      (** Construct the symbolic unsigned upper comparison. *)
      val le : B.var array -> Z.t -> B.t

      (** Encode or intern the supplied value in the selected representation. *)
      val value : Config.t -> B.var array -> Z.t -> B.t

      (** Encode an upper comparison in the configured representation. *)
      val at_most : Config.t -> B.var array -> Z.t -> B.t

      (** Construct legacy from the supplied checked representation. *)
      val compile_legacy :
        backend:Config.backend ->
        Symbolic_layout.legacy_layout ->
        Petri.t -> Config.t -> model

      (** Return the valid encoded state domain, forcing its deferred construction if needed. *)
      val domain : model -> B.t

      (** Whether this place's reconstructed token bits have already been computed. *)
      val token_bits_cached : model -> int -> bool

      (** Return symbolic token bits, forcing reduced-place reconstruction only when needed. *)
      val token_bits : model -> int -> B.t array

      (** Describe fused updates and relation-partition schedules as JSON. *)
      val assignment_fusion_json :
        model ->
        [> `Assoc of
             (string *
              [> `Assoc of (string * [> `Bool of bool | `Int of int ]) list
               | `Bool of bool
               | `Float of float
               | `Int of int
               | `List of [> `Assoc of (string * Yojson.Safe.t) list ] list
               | `Null
               | `String of string ])
             list ]
    end
