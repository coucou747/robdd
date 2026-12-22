(** Solver configuration and validation. Record fields are part of the caller contract. *)

type t = {
  auto_strat : bool;
  colored_engine : string;
  multispace : string;
  requests_ast : bool;
  seed_repeated_bounds : bool option;
  effect_fusion : bool;
  representation : string;
  temporaries : string;
  event_order : string;
  event_groups : string;
  fixed_event_groups : bool;
  batch_limit : int;
  diagnostics : bool;
  profile_robdd_ops : bool;
  bounds : string;
  reduction : string;
  exam : string;
  strategy : string;
  relation : string;
  relation_group_divisor : int;
  encoding : string;
  order : string;
  comparison_order : string;
  focus_property : string option;
  group : int;
  bound : Z.t;
  workers : int;
  timeout : float;
  memory : string;
}

(** Default solver configuration before command-line or YAML overrides. *)
val defaults : t
type backend = C68mt | Table

(** Stable command-line name of a backend. *)
val backend_name : backend -> string

(** Maximum variable-index capacity supported by a backend. *)
val variable_capacity : backend -> int

(** Test whether the supplied requirement fits the available capacity. *)
val fits : backend -> Z.t -> bool

(** Resolve the configured backend choice. *)
val backend : Z.t -> backend

(** Check the required coordinate count against the supported symbolic limit. *)
val symbolic_variable_limit : Z.t

(** Check the certificate for symbolic variables before reporting a result. *)
val check_symbolic_variables : Z.t -> unit

(** Compute greedy groups using the checked config representation. *)
val greedy_groups : t -> bool

(** Construct the grouped relation representation. *)
val groups_relation : t -> bool

(** Compute compact same write using the checked config representation. *)
val compact_same_write : t -> bool

(** Whether this configuration uses local rather than complete transition relations. *)
val local_relation : t -> bool

(** Apply one configuration option, rejecting unknown names or invalid values. *)
val apply : t -> string -> string -> t

(** Compute scalar using the checked config representation. *)
val scalar :
  [> `Bool of bool | `Float of float | `String of string ] -> string

(** Read and parse the supplied input file; I/O and validation failures propagate. *)
val load : ?model:string -> ?properties:string -> string -> string -> t -> t

(** Parse a memory-size string into a byte count. *)
val memory_bytes : string -> int

(** Reject unsupported or inconsistent configuration values with [Status.Error]. *)
val validate : t -> unit

(** Serialize the supplied value as diagnostic JSON without writing a file. *)
val to_json :
  t ->
  [> `Assoc of
       (string *
        [> `Bool of bool | `Float of float | `Int of int | `String of string
        ])
       list ]

(** Serialize yaml json as diagnostic JSON. *)
val yaml_json :
  string ->
  ([> `Assoc of (string * 'a) list
    | `Bool of bool
    | `Float of float
    | `List of 'a list
    | `Null
    | `String of string ]
   as 'a)
