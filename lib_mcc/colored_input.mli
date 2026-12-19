(** Load colored models and select a checked direct representation. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Parser :
  sig
    val only : Xml.t -> Xml.t
    
    val named : string -> Xml.t -> Xml.t list
    val id : Xml.t -> string
    
    val insert : (string, 'a) Hashtbl.t -> string -> 'a -> unit

    (** Resolve an identifier in the retained index. *)
    val lookup : (string, 'a) Hashtbl.t -> string -> 'a

    (** Parse an integer-expression syntax node into the property AST. *)
    val integer : string -> Xml.t -> Z.t
    val range : string -> Xml.t -> Colored_pnml.Model.sort
    val same : Colored_pnml.Model.sort -> Colored_pnml.Model.sort -> bool
    
    val parse : check:(unit -> unit) -> Xml.t -> Colored_pnml.Model.t
  end
module Model = Colored_pnml.Model
module Simulation = Colored_pnml.Simulation
module Packed = Colored_pnml.Packed

(** Read and parse the supplied input file; I/O and validation failures propagate. *)
val load : check:(unit -> unit) -> string -> Colored_pnml.Model.t

(** Find an initial marking coordinate exceeding one token. *)
val initial_unsafe_place :
  check:(unit -> unit) -> string -> (string * Z.t) option
exception Probe_expired

(** Construct the aggregate P/T marking or net used by the colored analysis. *)
val aggregate :
  check:(unit -> unit) ->
  Model.t -> Simulation.marking -> Petri.Arcs.t

(** Build a checked lookup from original place identifiers to indices. *)
val place_lookup : Model.t -> string -> int

(** Compute state space maxima using the checked colored input representation. *)
val state_space_maxima :
  check:(unit -> unit) ->
  deadline:float ->
  publish:(string -> Z.t -> unit) ->
  Config.t -> Colored_pnml.Model.t -> unit

(** Compute property result using the checked colored input representation. *)
val property_result :
  start:float ->
  'a ->
  (string * ([> `Float of float | `String of 'a ] as 'b)) list ->
  [> `Assoc of
       (string *
        [> `Assoc of (string * 'b) list
         | `Bool of bool
         | `Int of int
         | `Null
         | `String of 'a ])
       list ]

(** Compute cardinality using the checked colored input representation. *)
val cardinality :
  on_answer:(string -> [> `Bool of bool ] -> unit) ->
  on_absence:(Property.formula -> unit) ->
  on_witness:(Simulation.marking -> unit) ->
  start:float ->
  check:(unit -> unit) ->
  queries:Property.t list ->
  Model.t ->
  Config.t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Bool of bool | `Float of float | `String of string ])
             list
         | `Bool of bool
         | `Int of int
         | `Null
         | `String of string ])
       list ]
  option

(** Compute fireability using the checked colored input representation. *)
val fireability :
  on_answer:(string -> [> `Bool of bool ] -> unit) ->
  on_witness:(Simulation.marking -> unit) ->
  start:float ->
  check:(unit -> unit) ->
  queries:Property.t list ->
  Colored_pnml.Model.t ->
  Config.t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Bool of bool | `Float of float | `String of string ])
             list
         | `Bool of bool
         | `Int of int
         | `Null
         | `String of string ])
       list ]
  option

(** Return the retained certified upper bounds. *)
val upper_bounds :
  ?on_answer:(string -> Z.t -> unit) ->
  start:float ->
  check:(unit -> unit) ->
  properties:string ->
  string ->
  Config.t ->
  [> `Assoc of
       (string *
        [> `Assoc of (string * [> `Float of float | `String of string ]) list
         | `Bool of bool
         | `Int of int
         | `Null
         | `String of string ])
       list ]
  option
type direct =
    Functional of Model.t * (int * int) list
  | Stable of string * Z.t
  | Packed of Model.t * Packed.layout

(** Attempt a supported checked direct colored solution. *)
val direct :
  check:(unit -> unit) -> string -> Config.t -> direct option

(** Return the selected strategy choice. *)
val choice :
  Config.t ->
  direct ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Bool of bool
               | `Float of float
               | `Int of int
               | `String of string ])
             list
         | `Int of int
         | `Null
         | `String of string ])
       list ]

(** Return the retained certificate or its diagnostic description. *)
val proof :
  direct ->
  [> `Assoc of
       (string *
        [> `Int of int
         | `List of
             [> `Assoc of
                  (string *
                   [> `Int of int
                    | `List of
                        [> `Assoc of
                             (string *
                              [> `Int of Model.Int_map.key
                               | `Null
                               | `String of string ])
                             list ]
                        list
                    | `String of string ])
                  list
              | `String of string ]
             list
         | `String of string ])
       list ]

(** Compute run direct using the checked colored input representation. *)
val run_direct :
  start:float ->
  check:(unit -> unit) ->
  Config.t -> direct -> [> `Assoc of (string * Yojson.Safe.t) list ]
