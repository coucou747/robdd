(** Concrete colored liveness certificates and replayable obstructions. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module M = Colored_pnml.Model
module S = Colored_pnml.Simulation
module IM = M.Int_map
type layout = {
  sort : M.sort;
  size : int;
  unary_places : int array;
  pair_places : int array;
  place_fields : M.sort array array;
}
type orbit = { event : int; pattern : int array; label : string; }
type node = {
  marking : S.marking;
  mutable predecessors : int list;
  predecessor_set : (int, unit) Hashtbl.t;
}
exception Unsupported_shape
exception Exploration_limit

(** Reject inputs that do not satisfy the module's supported structural conditions. *)
val require : bool -> unit

(** Return the model's encoded fields; arrays remain owned by the model. *)
val fields : M.sort -> M.sort array

(** Certify the full symmetric group on one finite color sort. The proof is syntactic: the
    initial bags are invariant and all arcs/guards commute with every color permutation.
    Places may be unary or binary relations over the sort; higher-arity relations are left
    to the ordinary importer. *)
val certify : check:(unit -> unit) -> M.t -> layout option

(** Compute canonical order using the checked colored liveness representation. *)
val canonical_order :
  check:(unit -> unit) -> fixed_count:int -> layout -> S.marking -> int array

(** Canonicalize the supplied value under the checked equivalence. *)
val normalize :
  check:(unit -> unit) ->
  fixed_count:int -> layout -> S.marking -> S.marking * string

(** Verify original-transition liveness on a certified color-permutation quotient.
    Enabled bindings of each transition form one invariant target union; no
    particular color or binding is required to remain live. *)
val solve :
  start:float ->
  parsed:float ->
  check:(unit -> unit) ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  memory_bytes:int ->
  M.t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Assoc of
                   (string * [> `Int of int | `String of string ]) list
               | `Bool of bool
               | `Float of float
               | `Int of int
               | `List of Yojson.Safe.t list
               | `Null
               | `String of string ])
             list
         | `Bool of bool
         | `List of
             [> `Assoc of
                  (string *
                   [> `Assoc of
                        (string * [> `Int of int | `String of string ]) list
                    | `Null
                    | `String of string ])
                  list ]
             list
         | `Null
         | `String of string ])
       list ]
  option
