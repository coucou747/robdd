open Interface_plan

type diagram = { id : int; encoding : int; level : int; edges : (int * diagram) list; hash : int }

module Nodes = Weak.Make(struct
  type t = diagram
  let equal a b =
    a.level=b.level && a.encoding=b.encoding &&
    List.equal (fun (x,u) (y,v)->x=y && u.id=v.id) a.edges b.edges
  let hash n = n.hash
end)

type encoding = Auto | Tuples | Histograms

type image_sample = {
  seconds : float;
  nodes : int;
  work : int;
  bytes : float;
  renaming : float;
}

type encoding_probe = {
  class_ : block_class;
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

type closure_cost = { mutable searches : int; mutable markings : int; mutable elapsed : float }

type relation = {
  index : int;
  changes : bool;
  effects : firing list;
  at_slot : firing list Int_map.t;
  unguarded : firing list;
  cache : (int, int list) Hashtbl.t;
}

let enabled firing marking =
  List.for_all (fun (slot,needed)->Z.geq (Petri.Arcs.weight slot marking) needed) firing.guard

let rec update marking delta = match marking,delta with
  | xs,[] | [],xs -> xs
  | (i,n)::tail,(j,d)::rest ->
    if i<j then (i,n)::update tail delta
    else if j<i then (j,d)::update marking rest
    else
      let next = Z.add n d in
      if Z.equal next Z.zero then update tail rest else (i,next)::update tail rest

exception Saturation_budget

(* Cache functions remain polymorphic across diagram and closure keys. *)
type memoization = {
  memo : 'key 'value. ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value;
  temporary : 'key 'value. ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value;
}
