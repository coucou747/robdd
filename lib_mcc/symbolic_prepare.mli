(** Configure compiled events and specialize certified phases. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Compile a prepared layout in the supplied backend. Constraints must already hold on
          reachable markings; compilation does not compute reachability. *)
      val compile_prepared :
        ?check:(unit -> unit) ->
        ?progress:(string -> unit) ->
        ?profile_events:(string ->
                         (string *
                          [> `Assoc of
                               (string *
                                [> `Assoc of
                                     (string *
                                      [> `Float of float | `Int of int ])
                                     list ])
                               list
                           | `Int of int
                           | `Null
                           | `String of string ])
                         list -> unit) ->
        ?event_indices:int array ->
        ?constraints:Symbolic_layout.marking_constraint list ->
        ?probe_and:(B.t -> B.t -> B.t option) ->
        ?automatic:bool ->
        ?and_exists_many_bounded:(work:int -> B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        ?and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        ?and_exists_flip_bounded:(work:int -> B.VarsSet.t -> int B.VarsMap.t -> B.t -> B.t -> B.t option) ->
        ?and_exists_assign:(B.VarsSet.t -> B.t -> B.t -> B.t -> B.t) ->
        ?and_exists_assign_except:(B.VarsSet.t ->
                                   B.t -> B.t -> B.t -> B.t -> B.t) ->
        ?defer_event_relations:bool ->
        backend:Config.backend ->
        Symbolic_layout.plan ->
        Petri.t ->
        Config.t -> Symbolic_model.Make(B).model

      (** Internal edges of a certified phase preserve its fixed bit values. Local relations are
          cofactors of both their source and target frames; neither the relation nor the
          quantification and renaming maps need coordinates for these constants during a
          firing. *)
      val specialize_phase :
        check:(unit -> unit) ->
        fixed:(B.VarsMap.key * bool) list ->
        known:Z.t option array ->
        ?restrict_constants:((B.var * bool) list -> B.t -> B.t) ->
        restrict:(B.t -> B.t) ->
        keep:(string -> bool) ->
        seed:B.t ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).model

      (** A certified affine reconstruction makes the selected write-only coordinates redundant
          during the local closure. Relational images may use any encoded old value: their
          other outputs are independent of those coordinates, and the real firing is always
          representable. *)
      val project_phase :
        drop:B.var list ->
        Symbolic_model.Make(B).model ->
        Symbolic_model.Make(B).model

      (** Build the corresponding checked representation before solving or evaluating it. *)
      val compile :
        ?check:(unit -> unit) ->
        ?progress:(string -> unit) ->
        ?profile_events:(string ->
                         (string *
                          [> `Assoc of
                               (string *
                                [> `Assoc of
                                     (string *
                                      [> `Float of float | `Int of int ])
                                     list ])
                               list
                           | `Int of int
                           | `Null
                           | `String of string ])
                         list -> unit) ->
        ?floor_bounds:Z.t array ->
        Petri.t ->
        Config.t -> Symbolic_model.Make(B).model
    end
