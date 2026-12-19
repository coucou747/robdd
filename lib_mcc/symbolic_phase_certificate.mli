(** Private local certificates, cache keys, symmetry transport and recoding. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Build the local phase context from shared supports, counters and projected seeds. *)
      val context :
        active:B.VarsSet.t ->
        additive_mask:B.VarsSet.t ->
        component_counters:(B.VarsSet.t ->
                            Symbolic_phase_types.Make(B).additive_counter
                            list) ->
        independent:(B.VarsSet.t -> bool) ->
        model:Symbolic_model.Make(B).model ->
        project_seed:(check:(unit -> unit) -> B.VarsSet.t -> B.t) ->
        shared_read_only:B.VarsSet.t ->
        transitions:(string, Petri.transition) Hashtbl.t ->
        check:(unit -> unit) ->
        force_dependent:bool ->
        Symbolic_model.Make(B).event list ->
        B.VarsSet.t -> Symbolic_phase_types.Make(B).local_context

      (** Normalize local transition semantics and entry states for safe certificate reuse. *)
      val signature :
        additive_mask:B.VarsSet.t ->
        allocated:B.VarsSet.t ->
        model:Symbolic_model.Make(B).model ->
        variable_limit:int ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).local_context ->
        B.t * Symbolic_phase_types.Make(B).local_signature list

      (** Check same signature for the supplied representation. *)
      val same_signature :
        B.t * Symbolic_phase_types.Make(B).local_signature list ->
        B.t * Symbolic_phase_types.Make(B).local_signature list ->
        bool

      (** Discover candidates and validate the certificates required by this module before
          returning them. *)
      val discover :
        additive_mask:B.VarsSet.t ->
        intersects:(B.t -> B.t -> bool) ->
        model:Symbolic_model.Make(B).model ->
        next_certificate:int ref ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).local_context ->
        Symbolic_phase_types.Make(B).local_certificate

      (** Compute event signature using the checked symbolic phase certificate representation. *)
      val event_signature :
        transitions:(string, Petri.transition) Hashtbl.t ->
        (int -> 'a) ->
        Symbolic_model.Make(B).event list ->
        (('a * Z.t) list * ('a * Z.t) list) list

      (** Retain a checked correspondence between local certificate supports. *)
      val register_symmetry :
        check:(unit -> unit) ->
        links:('a, ('a * int array) list) Hashtbl.t ->
        place_count:int ->
        sources:('a,
                 Symbolic_phase_types.Make(B).local_context * 
                 'b * int array)
                Hashtbl.t ->
        'a ->
        Symbolic_phase_types.Make(B).local_context -> 'b -> unit

      (** Transport a local certificate through a checked place permutation and revalidate its
          semantics. *)
      val transport :
        active:B.VarsSet.t ->
        additive_mask:B.VarsSet.t ->
        fixed:bool B.VarsMap.t ->
        intersects:(B.t -> B.t -> bool) ->
        model:Symbolic_model.Make(B).model ->
        permutation_attempts:int ref ->
        permutation_hits:int ref ->
        place_count:int ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).local_context ->
        Symbolic_phase_types.Make(B).local_certificate ->
        Symbolic_phase_types.Make(B).local_context ->
        int array -> Symbolic_phase_types.Make(B).local_certificate

      (** Attempt the module's certified proof procedure; publish only established conclusions. *)
      val prove :
        cache:('a, ('b * 'c) list) Hashtbl.t ->
        context:(check:(unit -> unit) ->
                 force_dependent:bool -> 'd -> 'e -> 'f) ->
        discover:(check:(unit -> unit) -> 'f -> 'c) ->
        same_signature:('b -> 'b -> bool) ->
        shape:('d -> 'e -> 'a) ->
        shapes:('a, int) Hashtbl.t ->
        signature:(check:(unit -> unit) -> 'f -> 'b) ->
        sources:('g, 'h * 'i * 'j) Hashtbl.t ->
        transport:(check:(unit -> unit) -> 'h -> 'i -> 'f -> 'j -> 'c) ->
        check:(unit -> unit) ->
        force_dependent:bool -> 'g -> 'd -> 'e -> 'f * 'c * bool

      (** Construct encoding from the supplied checked representation. *)
      val make_encoding :
        and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        restore_check:(unit -> unit) ->
        check:(unit -> unit) ->
        Symbolic_phase_types.Make(B).local_context ->
        Symbolic_phase_types.Make(B).local_certificate ->
        Symbolic_phase_types.Make(B).local_encoding
    end
