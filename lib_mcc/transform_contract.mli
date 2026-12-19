(** Certificates describing checked model transformations. *)

type guarantee =
    Exact_bisimulation
  | Exact_transition_relation
  | Exact_reachable_markings
  | Stuttering_equivalence
  | Reachability_equivalence of string list
  | Over_approximation
  | Under_approximation
  | Formula_specific of string list
type t = {
  name : string;
  guarantee : guarantee;
  reconstruction : Yojson.Safe.t;
  provenance : string list;
  before : (string * int) list;
  after : (string * int) list;
}

(** Construct the checked structure from the supplied parameters. *)
val make :
  name:string ->
  guarantee:guarantee ->
  ?reconstruction:Yojson.Safe.t ->
  ?provenance:string list ->
  ?before:(string * int) list -> ?after:(string * int) list -> unit -> t

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json : t -> [> `Assoc of (string * Yojson.Safe.t) list ]
