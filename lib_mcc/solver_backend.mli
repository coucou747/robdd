(** Backend setup and direct proofs before symbolic allocation. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Make :
  (Retry_table : module type of Robdds.Table.Make(Symbolic.V))
    ->
    sig
      val checkpoint_schema : unit -> Symbolic.restart_schema option

      (** Execute this module's solving stage using the supplied model, context and callbacks. *)
      val solve :
        auto_strategy_requested:bool ->
        certified_predicates:Property.formula list ->
        check:(unit -> unit) ->
        coverability_verdicts:(string, [> `Bool of bool ]) Hashtbl.t ->
        early_enabled:bool ->
        early_ltl:(string * Yojson.Safe.t) list ref ->
        generic_formula:Property.formula option ->
        net:Petri.t ->
        parsed:float ->
        persist:(string -> Yojson.Safe.t -> unit) ->
        profile_events:(string -> (string * Yojson.Safe.t) list -> unit)
                       option ->
        properties:string option ->
        report_multispace:([> `Assoc of (string * Yojson.Safe.t) list ] ->
                           unit) ->
        stable_witnesses:string list list option Lazy.t ->
        start:float ->
        state_space_proofs:(string, Z.t) Hashtbl.t ->
        sum_cap:Z.t option ->
        table_checkpoint:(Symbolic.restart_schema *
                          Robdds.Table.Make(Symbolic.V).t *
                          Robdds.Table.Make(Symbolic.V).t
                          Symbolic.block_checkpoint list)
                         option ref ->
        verified_fireability:(Property.formula, string list)
                             Hashtbl.t ->
        with_history:(Yojson.Safe.t -> Yojson.Safe.t) ->
        Config.t ->
        selection:(string * Yojson.Safe.t) list ->
        population:Population.t option ->
        ?multispace:Multispace.plan ->
        ?monotone:Monotone_space.plan ->
        progress:(?details:(string * Yojson.Safe.t) list ->
                  string -> string option -> unit) ->
        Config.backend -> Symbolic.plan -> Yojson.Safe.t
    end
