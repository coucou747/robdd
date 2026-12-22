(** Forward and backward images, incremental preimages and overflow checks. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Complete an event relation with unchanged field equalities. *)
      val full_relation :
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event -> B.t

      (** Compute an image using a complete two-frame relation. *)
      val full_image :
        Symbolic_model.Make(B).model -> B.t -> B.t -> B.t

      (** Compute a predecessor set using a complete two-frame relation. *)
      val full_preimage :
        quantify:(B.VarsSet.t -> 'a -> B.t -> 'b) ->
        Symbolic_model.Make(B).model -> 'a -> B.t -> 'b

      (** Apply a direct guarded assignment, existentially removing overwritten coordinates. *)
      val post_simple :
        B.t -> Symbolic_model.Make(B).simple_update -> B.t

      (** Compute predecessors of a direct guarded assignment. *)
      val pre_simple :
        B.t -> Symbolic_model.Make(B).simple_update -> B.t

      (** Rename coordinates, returning the original root when the mapping is empty. *)
      val remap : B.var B.VarsMap.t -> B.t -> B.t

      (** Apply a local relation and restore its current-frame coordinates. *)
      val post_relation :
        Symbolic_model.Make(B).transfer ->
        B.t Symbolic_layout.Deferred.state ref -> B.t -> B.t

      (** Apply a mixed relational update and its fixed assignments. *)
      val post_mixed :
        Symbolic_model.Make(B).mixed_update ->
        B.t Symbolic_layout.Deferred.state ref -> B.t -> B.t

      (** Compute successors using the supplied event or interface representation. *)
      val image :
        ?guarded:bool ->
        ?exclude:B.t ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event -> B.t -> B.t

      (** Compute a predecessor using the caller's bounded quantification operations. *)
      val preimage_with :
        quantify:(B.VarsSet.t -> B.t -> B.t -> B.t) ->
        quantify_flip:(B.VarsSet.t -> int B.VarsMap.t -> B.t -> B.t -> B.t) ->
        ?source:B.t ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event -> B.t -> B.t

      (** Compute predecessors for one event, optionally restricted to [source]. *)
      val preimage :
        ?source:B.t ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event -> B.t -> B.t

      (** Transitions with the same exact P/T delta have the same encoded assignment. For local
          relations, factor that assignment once and OR the valid enabling guards. Keep
          original events separately for fireability predicates and witness reconstruction. *)
      val fuse_preimage_effects :
        check:(unit -> unit) ->
        Petri.t ->
        Symbolic_model.Make(B).event array ->
        Symbolic_model.Make(B).event array *
        Symbolic_model.Make(B).effect_fusion_stats
      type bfs_timing = {
        name : string;
        mutable calls : int;
        mutable seconds : float;
      }
      type bfs_profile = {
        and_exists : bfs_timing;
        unions : bfs_timing;
        overflow_checks : bfs_timing;
        local_images : bfs_timing;
        global_images : bfs_timing;
        same_write_images : bfs_timing;
        block_powers : bfs_timing;
        suffix_saturation : bfs_timing;
        rename : bfs_timing;
        domain_filter : bfs_timing;
        frontier_filter : bfs_timing;
        guards : bfs_timing;
        frontier_probe : bfs_timing;
        overflow_intersections : bfs_timing;
        overflow_planning : bfs_timing;
        overflow_witness : bfs_timing;
        mutable active_stack : (string * float) list;
        mutable active_predicate : string option;
        mutable active_image : string option;
        started : float;
        mutable next_sample : float;
        sample : (string * Yojson.Safe.t) list -> unit;
      }

      (** Create mutable BFS timings and counters with a diagnostic sampling callback. *)
      val create_bfs_profile :
        ((string * Yojson.Safe.t) list -> unit) -> bfs_profile

      (** Read the number of renaming operations recorded by the profile. *)
      val rename_calls : bfs_profile -> int

      (** Publish the current BFS timings, optionally identifying the active operation. *)
      val sample_bfs_profile : ?active:string -> bfs_profile -> float -> unit

      (** Sample the mutable BFS profile only when its next sampling time is due. *)
      val sample_bfs_profile_if_due : bfs_profile -> unit

      (** Accumulate time and calls for one BFS operation category. *)
      val measure_bfs :
        bfs_profile option ->
        (bfs_profile -> bfs_timing) -> (unit -> 'a) -> 'a

      (** Combine per-event results according to the configured event grouping. *)
      val grouped :
        ?combine:(B.t list -> B.t) -> int -> ('a -> B.t) -> 'a list -> B.t

      (** Update exploration metrics for a newly observed root. *)
      val observe : Symbolic_model.Make(B).model -> B.t -> unit

      (** Apply existential conjunction using the retained quantification plan and profile
          hooks. *)
      val planned_and_exists :
        ?profile:bfs_profile ->
        (bfs_profile -> bfs_timing) -> B.VarsSet.t -> B.t -> B.t -> B.t

      (** Apply a factored relation forwards with its quantification schedule. *)
      val forward_partition :
        ?flip:bool ->
        ?profile:bfs_profile ->
        B.t -> Symbolic_model.Make(B).relation_partition -> B.t

      (** Apply a factored relation backwards with its quantification schedule. *)
      val backward_partition :
        check:(unit -> unit) ->
        quantify:(B.VarsSet.t -> 'a -> B.t -> 'a) ->
        'a -> Symbolic_model.Make(B).relation_partition -> 'a

      (** Compute successors within the valid state representation. *)
      val post_valid :
        ?exclude:B.t ->
        ?profile:bfs_profile ->
        ?group_guards:B.t Symbolic_layout.Deferred.state ref array ->
        ?check:(unit -> unit) ->
        ?on_image:(Symbolic_model.Make(B).event -> B.t -> unit) ->
        Symbolic_model.Make(B).model -> B.t -> B.t

      (** Compute the union of event successors. *)
      val post :
        ?exclude:B.t ->
        ?profile:bfs_profile ->
        ?group_guards:B.t Symbolic_layout.Deferred.state ref array ->
        ?check:(unit -> unit) ->
        Symbolic_model.Make(B).model -> B.t -> B.t
      type preimage_progress = {
        mutable groups : (((unit -> unit) -> B.t) * (unit -> int)) list;
        mutable partial : B.t;
        finish : B.t -> B.t;
      }

      (** Number of roots currently retained by a resumable predecessor computation. *)
      val preimage_retained_roots : preimage_progress -> int

      (** Create a resumable predecessor computation; its retained roots belong to the same
          backend as the model. *)
      val start_preimage :
        ?source:B.t ->
        ?events:Symbolic_model.Make(B).event array ->
        ?and_exists_bounded:(work:int ->
                             B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        Symbolic_model.Make(B).model -> B.t -> preimage_progress

      (** Continue a predecessor computation without discarding its previously committed work. *)
      val resume_preimage : check:(unit -> unit) -> preimage_progress -> B.t

      (** Compute the union of event predecessors, respecting any source restriction. *)
      val pre :
        ?source:B.t ->
        ?and_exists_bounded:(work:int ->
                             B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?check:(unit -> unit) ->
        Symbolic_model.Make(B).model -> B.t -> B.t

      (** Select deadlocked markings from the supplied reachable set. *)
      val deadlocks :
        ?check:(unit -> unit) ->
        Symbolic_model.Make(B).model -> B.t -> B.t

      (** Decode an assignment in the model's original Petri coordinates. *)
      val decode :
        Symbolic_model.Make(B).model -> (B.var -> bool) -> Z.t array

      (** Test the intersection used by an overflow check, recording profile work if enabled. *)
      val overflow_intersection :
        ?profile:bfs_profile ->
        ?intersects:(B.t -> B.t -> bool) -> string -> B.t -> B.t -> B.t

      (** Check the certificate for event overflow before reporting a result. *)
      val check_event_overflow :
        ?profile:bfs_profile ->
        ?intersects:(B.t -> B.t -> bool) ->
        ?on_bound_exceeded:(Bound.witness -> unit) ->
        Symbolic_model.Make(B).model ->
        B.t -> Symbolic_model.Make(B).event -> unit

      (** Check enabled outgoing firings against the encoded bounds; an uncertified exceeded
          bound raises [Bound.Overflow]. *)
      val check_overflow :
        ?check:(unit -> unit) ->
        ?profile:bfs_profile ->
        ?intersects:(B.t -> B.t -> bool) ->
        ?on_bound_exceeded:(Bound.witness -> unit) ->
        Symbolic_model.Make(B).model -> B.t -> unit

      (** Build the successor-overflow observer used during exploration. *)
      val overflow_after_image :
        check:(unit -> unit) ->
        ?profile:bfs_profile ->
        ?intersects:(B.t -> B.t -> bool) ->
        ?on_bound_exceeded:(Bound.witness -> unit) ->
        Symbolic_model.Make(B).model ->
        ?shortcut:bool -> Symbolic_model.Make(B).event -> B.t -> unit
    end
