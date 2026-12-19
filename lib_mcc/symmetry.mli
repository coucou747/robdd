(** Discover and verify incidence symmetries and observation-preserving families. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type family = { members : int array array; local : bool; }
type graph = {
  net : Petri.t;
  observed : bool array;
  transition_labels : int array;
  edges : (bool * Z.t * int) list array;
  colors : int array;
}

(** Reuse an existing canonical value or retain a new one. *)
val intern : ('a, int) Hashtbl.t -> 'a -> int

(** Return the retained finite graph. *)
val graph :
  check:(unit -> unit) ->
  ?refine_colors:bool ->
  ?transition_labels:string array ->
  observed:bool array -> Petri.t -> graph

(** Compute incidence using the checked symmetry representation. *)
val incidence :
  (int -> 'a) ->
  Petri.transition -> ('a * Z.t) list * ('a * Z.t) list

(** After removing fixed places, a transition can touch at most one component. Matching
    normalized incidence multisets (including the fixed endpoints) proves every component
    exchange, including parallel transitions. *)
val local_families : check:(unit -> unit) -> graph -> family list
module Incidence_counts :
  sig
    type key = int * Petri.Arcs.arcs * Petri.Arcs.arcs
    type !'a t
    val create : int -> 'a t
    val clear : 'a t -> unit
    val reset : 'a t -> unit
    val copy : 'a t -> 'a t

    (** Add or intern the supplied value in the owning structure. *)
    val add : 'a t -> key -> 'a -> unit
    val remove : 'a t -> key -> unit
    val find : 'a t -> key -> 'a
    val find_opt : 'a t -> key -> 'a option
    
    val replace : 'a t -> key -> 'a -> unit
    val mem : 'a t -> key -> bool
    val iter : (key -> 'a -> unit) -> 'a t -> unit
    
    val fold : (key -> 'a -> 'acc -> 'acc) -> 'a t -> 'acc -> 'acc
    val length : 'a t -> int
    val stats : 'a t -> Hashtbl.statistics
    val to_seq : 'a t -> (key * 'a) Seq.t
    val to_seq_keys : 'a t -> key Seq.t
    val to_seq_values : 'a t -> 'a Seq.t

    val of_seq : (key * 'a) Seq.t -> 'a t
  end

(** Parameterized PNML exporters often expose process indices in identifiers. Use decimal
    columns only to propose generators for coupled processes. Neither matching names nor
    color refinement establishes an automorphism. *)
val identifier_parts : string -> string list * string array

(** Compute coupled families using the checked symmetry representation. *)
val coupled_families :
  check:(unit -> unit) -> ?all_axes:bool -> graph -> family list

(** Recognize the module's structural pattern and validate its required certificates. *)
val detect :
  check:(unit -> unit) ->
  ?transition_labels:string array ->
  observed:bool array -> Petri.t -> family list

(** Numeric process indices give cheap automorphism candidates. For callers whose full
    refinement graph exceeds its budget, validate those candidates directly against initial
    markings and transition incidence. *)
val detect_coupled :
  check:(unit -> unit) ->
  ?transition_labels:string array ->
  observed:bool array -> Petri.t -> family list

(** Search for coupled cycles in the supplied representation. *)
val detect_coupled_cycles :
  check:(unit -> unit) ->
  observed:bool array -> Petri.t -> (int * int array) list

(** Search for coupled swaps in the supplied representation. *)
val detect_coupled_swaps :
  check:(unit -> unit) -> Petri.t -> (family * int array list) list

(** Search for all coupled in the supplied representation. *)
val detect_all_coupled :
  check:(unit -> unit) ->
  ?transition_labels:string array ->
  observed:bool array -> Petri.t -> family list

(** Search for local in the supplied representation. *)
val detect_local : check:(unit -> unit) -> Petri.t -> family list

(** Full verified generators may move places outside the named process families (for instance, a
    message indexed by two processes). Use the actual permutations to build the place
    orbits, without enumerating the group. Local families already certify the exchanges of
    corresponding component roles. *)
val place_orbits :
  check:(unit -> unit) ->
  places:int ->
  generators:int array list -> local_families:family list -> int list array

(** Verify color-derived population candidates without building the global place/transition
    refinement graph. A set of star transpositions generates the full permutation group of
    each family. *)
val verify_population_families :
  check:(unit -> unit) -> Petri.t -> family list -> family list

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  Petri.t ->
  family list ->
  [> `List of
       [> `Assoc of
            (string *
             [> `Bool of bool
              | `Int of int
              | `List of [> `List of [> `String of string ] list ] list ])
            list ]
       list ]
