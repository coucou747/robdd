(** Factored relation expressions and support-driven quantification schedules. *)

module Int_set :
  sig
    type elt = Int.t
    type t = Set.Make(Int).t
    val empty : t
    val add : elt -> t -> t
    val singleton : elt -> t
    val remove : elt -> t -> t

    (** Compute the union of the supplied support sets or diagrams. *)
    val union : t -> t -> t
    val inter : t -> t -> t
    val disjoint : t -> t -> bool
    val diff : t -> t -> t
    val cardinal : t -> int
    val elements : t -> elt list
    val min_elt : t -> elt
    val min_elt_opt : t -> elt option

    val choose : t -> elt
    val choose_opt : t -> elt option
    val find : elt -> t -> elt
    val find_opt : elt -> t -> elt option

    val iter : (elt -> unit) -> t -> unit
    val fold : (elt -> 'acc -> 'acc) -> t -> 'acc -> 'acc
    val map : (elt -> elt) -> t -> t
    val filter : (elt -> bool) -> t -> t
    val filter_map : (elt -> elt option) -> t -> t
    val partition : (elt -> bool) -> t -> t * t
    val split : elt -> t -> t * bool * t
    val is_empty : t -> bool
    val mem : elt -> t -> bool
    val equal : t -> t -> bool
    val compare : t -> t -> int
    val subset : t -> t -> bool
    val for_all : (elt -> bool) -> t -> bool
    val exists : (elt -> bool) -> t -> bool
    val to_list : t -> elt list
    val of_list : elt list -> t
    
    val to_seq : t -> elt Seq.t

    val of_seq : elt Seq.t -> t
  end
type relation =
    Event of string
  | Union of relation list
  | Product of relation list
  | Identity
type states =
    Initial
  | Apply of relation * states
  | Union_states of states list
  | Intersect of states * states
  | Exists of int list * states
  | Rename of (int * int) list * states
type factor = { label : string; support : int list; }
type schedule = {
  order : int array;
  quantify_after : Int_set.t array;
  final_quantify : Int_set.t;
  estimated_peak_support : int;
}

(** Construct the integer support set. *)
val set : Int_set.elt list -> Int_set.t

(** Compute the union of the supplied support sets or diagrams. *)
val union : Int_set.t -> Int_set.t -> Int_set.t

(** Greedy minimum-live-support join order. Quantified source variables leave the active support
    immediately after their final factor. *)
val order_factors : quantify:Int_set.elt list -> factor array -> schedule

(** Describe support lifetimes and quantification scheduling as JSON. *)
val support_stats :
  schedule ->
  factor array ->
  [> `Assoc of
       (string * [> `Int of int | `List of [> `String of string ] list ])
       list ]

(** Serialize the factored relation expression as diagnostic JSON. *)
val relation_to_json :
  relation ->
  ([> `Assoc of (string * [> `List of 'a list | `String of string ]) list
    | `String of string ]
   as 'a)

(** Serialize the symbolic state-plan expression as JSON. *)
val states_to_json :
  states ->
  ([> `Assoc of (string * 'a) list
    | `Int of int
    | `List of 'a list
    | `String of string ]
   as 'a)
