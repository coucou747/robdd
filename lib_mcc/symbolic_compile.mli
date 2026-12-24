(** Compile reduced Petri guards, updates and reconstruction predicates. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** Construct reduced from the supplied checked representation. *)
      val compile_reduced :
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
        automatic:bool ->
        constraints:Symbolic_layout.marking_constraint list ->
        probe_and:(B.t -> B.t -> B.t option) ->
        backend:Config.backend ->
        defer_relations:bool ->
        Reduction.t ->
        Layout.t ->
        (string * float) list ->
        Petri.t ->
        Config.t -> Symbolic_model.Make(B).model
    end
