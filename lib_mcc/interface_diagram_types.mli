(** Shared private diagram types and polymorphic cache operations. *)

type diagram = {
  id : int;
  encoding : int;
  level : int;
  edges : (int * diagram) list;
  hash : int;
}
module Nodes :
  sig
    type data = diagram
    type t
    val create : int -> t
    val clear : t -> unit
    val merge : t -> data -> data
    val add : t -> data -> unit
    val remove : t -> data -> unit
    val find : t -> data -> data
    val find_opt : t -> data -> data option
    val find_all : t -> data -> data list
    val mem : t -> data -> bool
    val iter : (data -> unit) -> t -> unit
    val fold : (data -> 'acc -> 'acc) -> t -> 'acc -> 'acc
    val count : t -> int
    val stats : t -> int * int * int * int * int * int
  end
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
type closure_cost = {
  mutable searches : int;
  mutable markings : int;
  mutable elapsed : float;
}
type relation = {
  index : int;
  changes : bool;
  effects : Interface_plan.firing list;
  at_slot :
    Interface_plan.firing list Interface_plan.Int_map.t;
  unguarded : Interface_plan.firing list;
  cache : (int, int list) Hashtbl.t;
}

(** Test the input-arc inequalities against a marking. *)
val enabled : Interface_plan.firing -> (int * Z.t) list -> bool

(** Apply a sparse exact marking delta. *)
val update : ('a * Z.t) list -> ('a * Z.t) list -> ('a * Z.t) list
exception Saturation_budget
type memoization = {
  memo :
    'key 'value.
      ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value;
  temporary :
    'key 'value.
      ('key, 'value) Hashtbl.t -> 'key -> (unit -> 'value) -> 'value;
}
