(** Choose a backend and a strategy from checked structural analyses. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** A guard on a reconstructed place can read the code of many exclusive groups. Interleaving
    their bits makes the ROBDD track partial codes for several groups at once. Keep each
    code contiguous in that case, using the group order already selected from transition
    interactions. *)
val keep_exclusive_codes_together :
  check:(unit -> unit) ->
  Petri.t ->
  Reduction.t -> Layout.t -> Layout.t option

(** Profiles with measured results, before testing any symmetry-guided order. *)
val prepare :
  check:(unit -> unit) ->
  ?progress:(string -> unit) ->
  ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list ->
  ?certified_sums:Marking_facts.sum list ->
  ?pending_properties:int ->
  ?comparison_supports:(Reduction.t -> (int list * int) list) ->
  Petri.t ->
  Config.t -> Config.t * Symbolic.plan * string

(** Check whether the solver must run the selected transition bit-order A/B
    probe. [auto_strategy_requested] is the original request flag; the prepared
    profile intentionally clears [Config.auto_strat] to prevent reselection. *)
val bit_order_probe_eligible :
  auto_strategy_requested:bool -> native:bool -> Config.t ->
  transition_count:int -> required_variables:Z.t -> bool

type bit_order_probe_result = {
  completed_transitions : int;
  all_transitions_completed : bool;
  budget_exhausted : bool;
  total_native_nodes : int option;
  initial_state_nodes : int option;
}
type bit_order_choice = Transition_interleaved | Transition_contiguous

(** Prefer transition throughput, then an unexpired budget. Compare native
    nodes only when both orders completed the full sample. *)
val select_bit_order :
  interleaved:bit_order_probe_result -> contiguous:bit_order_probe_result ->
  bit_order_choice * string

(** Group a small LTL remainder by substantially better comparison-specific
    orders. The bounded preparation probe never allocates a ROBDD. *)
val ltl_context_groups :
  check:(unit -> unit) -> certified_bounds:(string * Z.t) list ->
  Petri.t -> Config.t -> Property.t list -> Property.t list list * Yojson.Safe.t

(** Serialize the selected strategy and its preparation details. *)
val describe :
  ?details:(string *
            ([> `Assoc of
                  (string *
                   [> `Bool of bool
                    | `Float of float
                    | `Int of int
                    | `String of string ])
                  list
              | `Int of int
              | `String of string ]
             as 'a))
           list ->
  Config.t ->
  Symbolic.plan -> string -> [> `Assoc of (string * 'a) list ]
type symmetry = {
  families : Symmetry.family list;
  before : Z.t;
  after : Z.t;
  chosen_order : string;
  order_reason : string;
  aggregate_reason : string;
  detection_method : string;
  detection_status : string;
  baseline_measurement : Symmetry_order.measurement option;
  candidate_measurement : Symmetry_order.measurement option;
}
type selection =
    Symbolic_plan of Config.t * Symbolic.plan * string
  | Symmetric_plan of Config.t * Symbolic.plan * string *
      Petri.t * symmetry * Population.t option
  | Combinatorial of Config.t * Paired_transfer_ring.t
  | Marked_graph of Config.t * Marked_graph_liveness.t

(** Choose a supported strategy and backend from checked preparation results. *)
val select :
  check:(unit -> unit) ->
  ?progress:(string -> unit) ->
  ?floor_bounds:Z.t array ->
  ?certified_bounds:(string * Z.t) list ->
  ?certified_sums:Marking_facts.sum list ->
  ?properties:string ->
  ?generic_formula:Property.formula ->
  ?colored_model_path:string ->
  ?pending_properties:int ->
  ?pending_ids:string list ->
  ?allow_population:bool -> Petri.t -> Config.t -> selection

(** Compute selected plan using the checked auto strategy representation. *)
val selected_plan : selection -> Symbolic.plan option

(** Describe the selected backend, strategy and checked preparation as JSON. *)
val describe_selection :
  ?net:Petri.t -> ?properties:string -> selection -> Yojson.Safe.t
