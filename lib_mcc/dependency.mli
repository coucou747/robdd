(** Transition supports and dependency cones. Returned support arrays must not be mutated.
    Timeouts are durations in seconds; deadlines are absolute wall-clock times. A supplied
    [check] remains the caller's cancellation hook. *)

type transition = {
  id : string;
  pre_places : int list;
  post_places : int list;
  guard_places : int list;
  overflow_places : int list;
  read_places : int list;
  write_places : int list;
  read_support : int list;
  write_support : int list;
  support : int list;
}
type t = private {
  transitions : transition array;
  place_support : int list array;
  version : string;
}
type cone

(** Sort and remove duplicate integer indices. *)
val unique : int list -> int list

(** Compute the union of the supplied support sets or diagrams. *)
val union : int list -> int list -> int list

(** Construct the checked structure from the supplied parameters. *)
val make :
  ?check:(unit -> unit) ->
  net:Petri.t ->
  place_support:int list array -> place_variables:int list array -> unit -> t

(** Read the indexed transition or resolve an original transition identifier. *)
val transition : t -> int -> transition

(** Return the deterministic support-description version used for cache identity. *)
val version : t -> string

(** Close a target support backwards through transitions that can change it. A selected
    transition contributes all places it reads, including overflow checks and affine
    reconstruction supports already present in the IR. *)
val cone_prefix :
  check:(unit -> unit) ->
  layers:int ->
  seed_places:int list -> seed_transitions:int list -> t -> cone

(** Return the original place indices retained by the cone. *)
val cone_places : cone -> int list

(** Return the original transition indices retained by the cone. *)
val cone_transitions : cone -> int list

(** Number of dependency layers included in this cone. *)
val cone_layers : cone -> int

(** Whether support closure completed within its requested layer limit. *)
val cone_complete : cone -> bool

(** Test the read/write support independence of two transitions. *)
val independent : transition -> transition -> bool

(** Static ample-set candidate: close a seed under read/write conflicts. The caller must apply
    cycle/visibility provisos or use this only as a probe. *)
val ample_set : t -> int -> int list
