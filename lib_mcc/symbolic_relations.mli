(** Group and fuse events and construct factored relation partitions. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Split events into consecutive bounded-size chunks. *)
      val chunks : int -> 'a array -> 'a array array

      (** Group events by overlapping support under the supplied variable and size limits. *)
      val overlap_groups :
        check:(unit -> unit) ->
        variables:int ->
        limit:int ->
        Symbolic_model.Make(B).event array ->
        Symbolic_model.Make(B).event array array
      type transition_family = {
        members : int array;
        place_groups : int array array;
        options : int array array;
        contract : Transform_contract.t;
      }

      (** Compute transition families using the checked symbolic relations representation. *)
      val transition_families :
        check:(unit -> unit) ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event array -> transition_family list

      (** Construct relation partitions from the supplied checked representation. *)
      val build_relation_partitions :
        check:(unit -> unit) ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).event array ->
        Symbolic_model.Make(B).relation_partition list

      (** Projection over the written bits distributes over a union of enabling conditions. Only
          the forward images use these events. Named transitions, reverse images and
          overflow witnesses keep their original events. *)
      val fuse_assignments :
        check:(unit -> unit) ->
        within_components:bool ->
        Symbolic_model.Make(B).event array ->
        Symbolic_model.Make(B).event array

      (** For different fixed outputs with one write mask, preserve the guard-to-output
          association and eliminate the old bits once. The shared scratch bits never occur
          in reached sets or in the original events. *)
      val union_same_write :
        check:(unit -> unit) ->
        first_scratch:int ->
        width:int ->
        Symbolic_model.Make(B).event array ->
        Symbolic_model.Make(B).event array * int

      (** Build exploration groups and image partitions without changing original transition
          identities. *)
      val configure_events :
        ?check:(unit -> unit) ->
        union_width:int ->
        stable_indices:bool ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).model
    end
