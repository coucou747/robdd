type plan
type encoding = Auto | Tuples | Histograms

(** Block zero is the shared interface. Every transition may touch at most
    one nonzero block, including places that it only reads. *)
val prepare : check:(unit -> unit) -> Petri.t -> int array -> plan option

(** Propose a partition using the first coordinate of the colored places.
    [prepare] checks the proposal against the original P/T arcs. *)
val from_colored : check:(unit -> unit) -> Petri.t -> string -> plan option

(** Discover a partition from incidence, optionally using colored coordinates
    as a hint. Every applied renaming is checked on guards and effects. *)
val discover : check:(unit -> unit) -> ?colored:string -> ?permutations:int array list -> Petri.t -> plan option
val profitable : plan -> bool
val prefer_histograms : plan -> bool

val diagnostics : plan -> (string * Yojson.Safe.t) list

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

val solve :
  ?saturation_budget:int -> ?encoding:encoding -> ?probe_round:int ->
  check:(unit -> unit) -> memory:int ->
  progress:(checkpoint -> unit) -> plan -> result
