(** Checked population quotients, property transport and exact multiplicities. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

type group = { size : int; places : int array; }
type t = {
  net : Petri.t;
  groups : group list;
  countable : bool;
  population_places : bool array;
  original : Petri.t;
  place_image : int array;
  fiber_sizes : int array;
  original_events : (string, Petri.transition list) Hashtbl.t;
}

(** Project local symmetric processes to aggregate token counts. Each transition reads and
    writes at most one private place, making enabling and firing exact under the sum
    projection. The one-token case is tracked separately for exact weighted counts of
    original markings. *)
val build :
  check:(unit -> unit) ->
  ?transition_labels:string array ->
  Petri.t -> Symmetry.family list -> t option

(** Transport property observations through a checked quotient, rejecting unsupported
    observations. *)
val map_properties :
  ?check:(unit -> unit) ->
  t -> Property.t list -> Property.t list option

(** Transport named bounds through a checked population quotient. *)
val map_bounds :
  check:(unit -> unit) -> t -> (string * Z.t) list -> (string * Z.t) list

(** Transport marking predicates through a checked population quotient. *)
val map_predicates :
  check:(unit -> unit) ->
  t -> Property.formula list -> Property.formula list

(** A family of local one-token moves gives an exact P/T quotient. Verify the swappable blocks
    on the original incidence and reject any transition that synchronizes two members or
    moves a token between members. *)
val ctl_quotients :
  check:(unit -> unit) ->
  ?transition_labels:string array -> Petri.t -> t list

(** Compute ltl properties preserved using the checked population representation. *)
val ltl_properties_preserved : t -> string -> bool

(** Transport temporal observations through a checked quotient. *)
val map_ltl_automata :
  t ->
  [> `Assoc of
       (string *
        ([> `List of
              [> `Assoc of
                   (string *
                    [> `List of
                         [> `List of
                              [> `List of Yojson.Safe.t list
                               | `String of string ]
                              list ]
                         list ])
                   list ]
              list ]
         as 'a))
       list ] ->
  [> `Assoc of (string * 'a) list ] option

(** Compose two certified quotients while retaining original transition witnesses, so formulas
    and traces still refer to the source net. *)
val compose : t -> t -> t option

(** Construct checked population plans preserving each CTL observation. *)
val ctl_plan :
  check:(unit -> unit) ->
  ?cardinality:bool ->
  Petri.t ->
  Property.t list -> (t * Property.t list) list

(** Restore original coordinates using the checked quotient mapping. *)
val lift :
  check:(unit -> unit) -> t -> string list -> string list * Z.t array list
module Count :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      (** A histogram (n1,...,nk) stands for N!/(n1!...nk!) labelled markings. Initial marking
          invariance makes each reachable orbit reachable in full. Split only on population
          coordinates; the ordinary count at each leaf accounts for all remaining places
          symbolically. *)
      val create :
        check:(unit -> unit) ->
        t ->
        coordinate:(int -> int -> B.t) -> count:(B.t -> Z.t) -> B.t -> Z.t
    end
