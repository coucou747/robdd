(** Compile a model, explore it and evaluate its requested properties with one backend. Timeouts
    are durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

module Make :
  (B : Solver_backend_types.Bdd) ->
    sig

      (** Return the four MCC StateSpace metrics. Diagnostics on complete global
          reachability also count states, deadlocks and nodes separately;
          absent optional counts are [null]. *)
      val run :
        auto_strategy_requested:bool ->
        backend:Config.backend ->
        bound_queries:(string * string list) list Lazy.t ->
        bound_witnesses:(string * (Z.t * 'a)) list ->
        certified_predicates:Property.formula list ->
        check:(unit -> unit) ->
        config:Config.t ->
        coverability_verdicts:(string, [> `Bool of bool ]) Hashtbl.t ->
        early_enabled:bool ->
        early_ltl:(string * Yojson.Safe.t) list ref ->
        generic_formula:Property.formula option ->
        monotone:Monotone_space.plan option ->
        multispace:Multispace.plan option ->
        native:bool ->
        net:Petri.t ->
        parsed:float ->
        persist:(string -> Yojson.Safe.t -> unit) ->
        plan:Symbolic.plan ->
        population:Population.t option ->
        prepare_progress:(string -> unit) ->
        profile_events:(string -> (string * Yojson.Safe.t) list -> unit)
                       option ->
        profile_phase:(string * string option) ref ->
        progress:(?details:(string * Yojson.Safe.t) list ->
                  string -> string option -> unit) ->
        properties:string option ->
        publish_bound:(string -> Z.t -> unit) ->
        report_multispace:([> `Assoc of (string * Yojson.Safe.t) list ] ->
                           unit) ->
        sample_bdd_progress:(unit -> unit) ref ->
        selection:(string * Yojson.Safe.t) list ->
        start:float ->
        state_space_proofs:(string, Z.t) Hashtbl.t ->
        sum_cap:Z.t option ->
        table_checkpoint:(Symbolic.restart_schema * 'b * 'c) option
                         ref ->
        table_details:(unit -> (string * Yojson.Safe.t) list) ->
        verified_fireability:(Property.formula, string list)
                             Hashtbl.t ->
        with_history:(Yojson.Safe.t -> Yojson.Safe.t) ->
        unit -> Yojson.Safe.t
    end
