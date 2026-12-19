(** Explore an interface plan, choose its encoding and count exact markings. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type encoding = Auto | Tuples | Histograms
type image_sample = {
  seconds : float;
  nodes : int;
  work : int;
  bytes : float;
  renaming : float;
}
type encoding_probe = {
  class_ : Interface_plan.block_class;
  mutable last_sample : (int * image_sample) option;
  mutable samples : int;
}
type result = {
  states : Z.t;
  deadlocks : Z.t;
  rounds : int;
  nodes : int;
  peak_interned_nodes : int;
  reused_interface_slices : int;
  canonicalized_interface_outputs : int;
  skipped_symmetric_outputs : int;
  saturation_fallback : string option;
  histogram_classes : int list;
  encoding_trials : Yojson.Safe.t list;
  local_closures : Yojson.Safe.t list;
  action_profiles_built : int;
  action_profiles_reused : int;
}
type checkpoint = {
  round : int;
  phase : string;
  peak_interned_nodes : int;
  nodes_allocated : int;
  frontier_interface_markings : int;
  interned_values : int;
  reused_interface_slices : int;
  canonicalized_interface_outputs : int;
  skipped_symmetric_outputs : int;
  saturation_fallback : string option;
  histogram_classes : int list;
  encoding_trials : Yojson.Safe.t list;
  local_closures : Yojson.Safe.t list;
  action_profiles_built : int;
  action_profiles_reused : int;
}

(** Execute this module's solving stage using the supplied model, context and callbacks. *)
val solve :
  ?saturation_budget:int ->
  ?encoding:encoding ->
  ?probe_round:int ->
  check:(unit -> unit) ->
  memory:int ->
  progress:(checkpoint -> unit) -> Interface_plan.plan -> result
