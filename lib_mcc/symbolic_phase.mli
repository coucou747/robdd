(** Coordinate phase certificates, compaction, populations and exact quotient restoration.
    Timeouts are durations in seconds; deadlines are absolute wall-clock times. A supplied
    [check] remains the caller's cancellation hook. *)

module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig
      type phase_transfer =
        Symbolic_phase_types.Make(B).phase_transfer = {
        quotient_root : B.t;
        quotient_key : int list list;
        expand_quotient : B.t -> B.t;
      }
      type phase_closure =
        Symbolic_phase_types.Make(B).phase_closure = {
        compact_root : B.t;
        compact_vars : int list;
        restore : unit -> B.t;
        translate : B.t -> B.t;
        count_states : unit -> Z.t;
        count_where : B.t -> Z.t;
        intersects_where : B.t -> bool;
        transfer_quotient :
          reads:B.t list ->
          writes:B.VarsSet.t -> (B.t -> B.t) -> phase_transfer option;
        auxiliary_details : (string * Yojson.Safe.t) list;
      }
      type additive_counter =
        Symbolic_phase_types.Make(B).additive_counter = {
        place : int;
        bits : int list;
        cap : Z.t;
        counter : Reduction.counter;
      }
      type local_certificate =
        Symbolic_phase_types.Make(B).local_certificate = {
        class_id : int;
        patterns : bool list array;
        edges : (int * Z.t list) list array;
        closures : ((int * Z.t list) list * int list) list;
        terminal : int;
        pruned : int;
        complexity : int;
        mutable application_cost : float option;
        mutable application_gain : float option;
      }
      type local_signature =
        Symbolic_phase_types.Make(B).local_signature = {
        writes : int list;
        increment : Z.t list;
        predicates : B.t list;
      }
      type local_context =
        Symbolic_phase_types.Make(B).local_context = {
        support : B.VarsSet.t;
        local_vars : int list;
        independent : bool;
        private_support : B.VarsSet.t;
        counters : additive_counter list;
        events : (Symbolic_model.Make(B).event * Z.t list) list;
        seed : B.t;
      }
      type auxiliary_root =
        Symbolic_phase_types.Make(B).auxiliary_root =
          Packed of B.t
        | Factored of (Z.t list * B.t) list
      type local_encoding =
        Symbolic_phase_types.Make(B).local_encoding = {
        original_patterns : B.t array;
        local_patterns : B.t array;
        local_mask : B.VarsSet.t;
        target_vars : int list;
        recoding : ((B.t -> B.t) * (B.t -> B.t)) option;
        encode_seed : (check:(unit -> unit) -> B.t -> B.t) option;
      }
      type population_member =
        Symbolic_phase_types.Make(B).population_member = {
        member_original : B.VarsSet.t;
        member_encoded : B.VarsSet.t;
        member_patterns : B.t array;
      }
      type population_block =
        Symbolic_phase_types.Make(B).population_block = {
        population_id : int;
        histogram : int list array;
        histogram_mask : B.VarsSet.t;
        population_members : population_member list;
      }
      type closure_job =
        Symbolic_phase_types.Make(B).closure_job = {
        advance : check:(unit -> unit) -> unit;
        partial : unit -> auxiliary_root;
        finished : unit -> bool;
        committed : unit -> int;
        increment_cases : int;
      }
      type population_job =
        Symbolic_phase_types.Make(B).population_job = {
        population_advance : check:(unit -> unit) -> unit;
        population_finished : unit -> bool;
        population_result : unit -> auxiliary_root;
        population_encodings : local_encoding array;
        population_block : population_block option;
        population_partial : bool;
        population_cases : unit -> int;
        population_orbits : unit -> int;
        population_progress : unit -> int;
      }
      exception Inconclusive
      exception Population_memory

      (** Close certified phase components under separate discovery, compaction, application and
          population budgets. Interpret retained quotient roots through the returned
          restore, translate and counting operations. *)
      val explore_phase_auxiliary :
        check:(unit -> unit) ->
        budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?application_budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?retry_application_budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?renew_budget:([ `Application of float * bool
                        | `Compaction of float
                        | `Population of float * bool * int
                        | `Proof ] ->
                       unit) ->
        ?materialization_budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?compaction_budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?population_budget:((check:(unit -> unit) -> unit) -> bool) ->
        ?persistent_population:bool ->
        ?and_exists_many:(B.VarsSet.t -> B.t -> B.t array -> B.t array) ->
        ?on_compact_closure:(float -> unit) ->
        ?on_compaction:(unit -> unit) ->
        ?phase_symmetries:int array list ->
        ?phase_fixed:(B.var * bool) list ->
        ?measure_nodes:(B.t list -> int option) ->
        ?variable_limit:int ->
        intersects:(B.t -> B.t -> bool) ->
        on_round:(int -> unit) ->
        ?on_auxiliary:(string ->
                       (string *
                        [> `Bool of bool
                         | `Float of float
                         | `Int of int
                         | `List of [> `String of string ] list ])
                       list -> unit) ->
        Symbolic_model.Make(B).model -> phase_closure
    end
