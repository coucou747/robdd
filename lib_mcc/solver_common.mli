(** Restart planning, direct initial proofs and solver result utilities. Timeouts are durations
    in seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Replace the catalogue P/T variant component with its colored counterpart, if present. *)
val replace_pt_variant : string -> string option

(** Read a catalogue equivalence marker; missing or unreadable markers are not certificates. *)
val equivalence_marker : string -> string -> bool

(** Resolve a paired colored model only when the catalogue equivalence marker permits it. *)
val paired_colored_model : string -> string option

(** Check the catalogue certificates before substituting a paired colored model. *)
val catalogue_equivalence :
  string ->
  string -> [> `Assoc of (string * [> `String of string ]) list ] option

(** Stream a file and return its hexadecimal SHA-256 digest. File I/O exceptions propagate. *)
val sha : string -> string
exception Adaptive_error of Status.t * string * Yojson.Safe.t

(** Compute per-place exploration floors including the original initial marking. *)
val initial_floors : Petri.t -> Config.t -> Z.t array

(** Whether the selected profile supports a verified adaptive restart. *)
val restartable_profile : Config.t -> Symbolic.plan -> bool

(** Return the restart schema associated with an automatic selection. *)
val selection_restart_schema :
  Auto_strategy.selection -> Symbolic.restart_schema option

(** Reserve restart coordinates in the selected automatic strategy. *)
val reserve_restart_selection :
  check:(unit -> unit) ->
  ?previous:Symbolic.restart_schema ->
  Auto_strategy.selection -> Auto_strategy.selection

(** Align an automatic selection with the retained restart schema. *)
val align_restart_selection :
  check:(unit -> unit) ->
  Symbolic.restart_schema ->
  Auto_strategy.selection -> Auto_strategy.selection * bool

(** Serialize original transition identifiers and marking sequences. *)
val deadlock_trace :
  'a list ->
  Z.t array list ->
  [> `Assoc of
       (string *
        [> `List of
             [> `List of [> `String of string ] list | `String of 'a ] list ])
       list ]

(** Test whether the configuration permits a direct initial OneSafe proof. *)
val initial_onesafe_eligible : Config.t -> bool

(** Find an initially non-one-safe P/T place. *)
val pt_initial_unsafe_place :
  check:(unit -> unit) -> Petri.t -> (string * Z.t) option

(** Compute transfer stable marking using the checked solver common representation. *)
val transfer_stable_marking :
  check:(unit -> unit) ->
  Petri.t ->
  (bool *
   [> `Assoc of
        (string *
         [> `List of
              [> `Assoc of (string * [> `String of string ]) list ] list
          | `String of string ])
        list ])
  option

(** Compute stable marking proof result using the checked solver common representation. *)
val stable_marking_proof_result :
  start:float ->
  parsed:float ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  string * bool * Yojson.Safe.t ->
  [> `Assoc of (string * Yojson.Safe.t) list ]

(** Stable proof-kind identifier for an initially unsafe place. *)
val initial_unsafe_kind : string

(** Construct the initial unsafe proof used by the checked solver pipeline. *)
val initial_unsafe_proof :
  string * Z.t -> [> `Assoc of (string * [> `String of string ]) list ]

(** Construct the initial unsafe choice used by the checked solver pipeline. *)
val initial_unsafe_choice :
  Config.t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Bool of bool
               | `Float of float
               | `Int of int
               | `String of string ])
             list
         | `Null
         | `String of string ])
       list ]

(** Construct the initial unsafe result used by the checked solver pipeline. *)
val initial_unsafe_result :
  start:float ->
  parsed:float ->
  check:(unit -> unit) ->
  progress:(?details:(string * Yojson.Safe.t) list ->
            string -> string option -> unit) ->
  Config.t ->
  string * Z.t ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string *
              [> `Assoc of
                   (string *
                    [> `Bool of bool
                     | `Float of float
                     | `Int of int
                     | `String of string ])
                   list
               | `Bool of bool
               | `Float of float
               | `Null
               | `String of string ])
             list
         | `Bool of bool
         | `List of
             [> `Assoc of
                  (string *
                   [> `Assoc of
                        (string *
                         [> `Bool of bool
                          | `Float of float
                          | `Int of int
                          | `String of string ])
                        list
                    | `Null
                    | `String of string ])
                  list ]
             list
         | `Null
         | `String of string ])
       list ]

(** Compute native backend statistics for the interval between two snapshots. *)
val native_phase :
  Robdds.C68MT.statistics ->
  Robdds.C68MT.statistics ->
  [> `Assoc of
       (string *
        [> `Assoc of
             (string * [> `Assoc of (string * [> `Intlit of string ]) list ])
             list
         | `Bool of bool
         | `Intlit of string
         | `Null ])
       list ]

(** Publish reachability answers witnessed by initial or short concrete paths. *)
val initial_reachability_witnesses :
  check:(unit -> unit) ->
  timeout:float ->
  on_result:(string -> 'a -> string option -> unit) ->
  Petri.t ->
  (Property.formula -> (Property.formula * 'a) option) ->
  Property.t list -> unit
