(** Validate partitions and discover checked interface and resident symmetries. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

module Int_map :
  sig
    type key = Int.t
    type 'a t = 'a Map.Make(Int).t
    val empty : 'a t
    val add : key -> 'a -> 'a t -> 'a t
    val add_to_list : key -> 'a -> 'a list t -> 'a list t
    val update : key -> ('a option -> 'a option) -> 'a t -> 'a t
    val singleton : key -> 'a -> 'a t
    val remove : key -> 'a t -> 'a t
    val merge :
      (key -> 'a option -> 'b option -> 'c option) -> 'a t -> 'b t -> 'c t
    val union : (key -> 'a -> 'a -> 'a option) -> 'a t -> 'a t -> 'a t
    val cardinal : 'a t -> int
    val bindings : 'a t -> (key * 'a) list
    val min_binding : 'a t -> key * 'a
    val min_binding_opt : 'a t -> (key * 'a) option
    val max_binding : 'a t -> key * 'a
    val max_binding_opt : 'a t -> (key * 'a) option
    val choose : 'a t -> key * 'a
    val choose_opt : 'a t -> (key * 'a) option
    val find : key -> 'a t -> 'a
    val find_opt : key -> 'a t -> 'a option
    val find_first : (key -> bool) -> 'a t -> key * 'a
    val find_first_opt : (key -> bool) -> 'a t -> (key * 'a) option
    val find_last : (key -> bool) -> 'a t -> key * 'a
    val find_last_opt : (key -> bool) -> 'a t -> (key * 'a) option
    val iter : (key -> 'a -> unit) -> 'a t -> unit
    val fold : (key -> 'a -> 'acc -> 'acc) -> 'a t -> 'acc -> 'acc

    (** Apply the supplied mapping while retaining this representation's structure. *)
    val map : ('a -> 'b) -> 'a t -> 'b t
    val mapi : (key -> 'a -> 'b) -> 'a t -> 'b t
    val filter : (key -> 'a -> bool) -> 'a t -> 'a t
    val filter_map : (key -> 'a -> 'b option) -> 'a t -> 'b t

    (** Compile a checked relation partition for the supplied colored binding support. *)
    val partition : (key -> 'a -> bool) -> 'a t -> 'a t * 'a t

    (** Split a factored root into exact additive-counter slices. *)
    val split : key -> 'a t -> 'a t * 'a option * 'a t
    val is_empty : 'a t -> bool
    val mem : key -> 'a t -> bool
    val equal : ('a -> 'a -> bool) -> 'a t -> 'a t -> bool
    val compare : ('a -> 'a -> int) -> 'a t -> 'a t -> int
    val for_all : (key -> 'a -> bool) -> 'a t -> bool
    val exists : (key -> 'a -> bool) -> 'a t -> bool
    val to_list : 'a t -> (key * 'a) list
    val of_list : (key * 'a) list -> 'a t
    val to_seq : 'a t -> (key * 'a) Seq.t
    val to_rev_seq : 'a t -> (key * 'a) Seq.t
    val to_seq_from : key -> 'a t -> (key * 'a) Seq.t
    val add_seq : (key * 'a) Seq.t -> 'a t -> 'a t
    val of_seq : (key * 'a) Seq.t -> 'a t
  end
type marking = Petri.Arcs.arcs
type firing = { guard : marking; delta : marking; }
type action = { shared : firing; local : firing list; }
type block_class = { first : int; after : int; }
type renaming = { shared_slots : int array; local_slots : int array array; }
type resource_family = { columns : int array array array; }
type plan = {
  widths : int array;
  initial : marking array;
  actions : action list array;
  classes : block_class array;
  renamings : renaming list;
  resources : resource_family list;
}

(** Validate the partition and construct its shared and local coordinate frames. *)
val prepare_frames :
  check:(unit -> unit) ->
  ?roles:int array ->
  Petri.t -> int array -> (plan * (int * int) array) option

(** Compute rename arcs using the checked interface plan representation. *)
val rename_arcs : 'a array -> (int * 'b) list -> ('a * 'b) list

(** Compute rename firing using the checked interface plan representation. *)
val rename_firing : int array -> firing -> firing

(** Compute renamed actions using the checked interface plan representation. *)
val renamed_actions : int array -> int array -> action list -> action list

(** Check verifies renaming for the supplied representation. *)
val verifies_renaming :
  check:(unit -> unit) -> plan -> int array array -> bool

(** Compute project renaming using the checked interface plan representation. *)
val project_renaming :
  check:(unit -> unit) ->
  plan -> (int * int) array -> int array -> renaming option

(** Derive a local place map from the incidence relative to the proposed interface map. Matching
    colors are candidates; the complete action set is compared before any map can be used. *)
val infer_local_slots :
  check:(unit -> unit) -> plan -> int -> int array -> int array option

(** Compute structural renamings using the checked interface plan representation. *)
val structural_renamings : check:(unit -> unit) -> plan -> renaming list

(** Recover resource columns from a chain of certified adjacent swaps. At each level, prove that
    the columns are disjoint and that each generator exchanges whole columns in the same
    orientation. *)
val with_renaming_groups :
  check:(unit -> unit) -> plan -> renaming list list -> plan

(** Compute single swaps using the checked interface plan representation. *)
val single_swaps : check:(unit -> unit) -> plan -> renaming list -> plan

(** Compute swap chains using the checked interface plan representation. *)
val swap_chains : ('a -> 'a -> 'b option) -> int -> 'a list -> 'b list list

(** Compute numeric renaming groups using the checked interface plan representation. *)
val numeric_renaming_groups :
  check:(unit -> unit) ->
  Petri.t -> plan -> (int * int) array -> renaming list list

(** Search for renamings in the supplied representation. *)
val detect_renamings :
  check:(unit -> unit) ->
  Petri.t -> plan -> (int * int) array -> plan

(** Build the module's checked plan from the supplied model and options. *)
val prepare :
  check:(unit -> unit) -> Petri.t -> int array -> plan option

(** Propose colored-coordinate blocks and verify the resulting partition against P/T incidence. *)
val from_colored :
  check:(unit -> unit) -> Petri.t -> string -> plan option

(** Search for residents in the supplied representation. *)
val discover_residents :
  check:(unit -> unit) -> Petri.t -> plan option

(** Discover candidates and validate the certificates required by this module before returning
    them. *)
val discover :
  check:(unit -> unit) ->
  ?colored:string ->
  ?permutations:int array list -> Petri.t -> plan option

(** Compute max local width for the supplied representation. *)
val max_local_width : plan -> int

(** Test whether the partition has the structure needed to favor histogram encoding. *)
val prefer_histograms : plan -> bool

(** Test whether the checked plan meets the representation's profitability criteria. *)
val profitable : plan -> bool

(** Return diagnostic fields describing the supplied plan or result. *)
val diagnostics :
  plan ->
  (string *
   [> `Int of int | `List of [> `Int of int ] list | `String of string ])
  list
