(** Solve properties directly on checked colored slot encodings. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

(** Test whether the input belongs to the supported checked structural class. *)
val eligible : Config.t -> bool

(** Return the checked symmetry information retained by preparation. *)
val symmetry :
  Config.t ->
  Colored_slots.plan -> Colored_slots.Symmetry.t option

(** Compute cardinality witnesses using the checked colored solve representation. *)
val cardinality_witnesses :
  Config.t ->
  Property.t list ->
  (string * Property.formula * bool) list option

(** Return the selected strategy choice. *)
val choice :
  witnesses:bool ->
  Config.t ->
  Colored_slots.plan ->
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

(** Return the checked transformation certificate. *)
val certificate :
  Colored_slots.plan ->
  [> `Assoc of (string * [> `Int of int | `String of string ]) list ]

(** Restrict the analysis to the supplied property support. *)
val focus :
  check:(unit -> unit) ->
  deadline:float ->
  memory:int ->
  ?symmetry:Colored_slots.Symmetry.t ->
  observe:(string -> int -> Colored_slots.marking -> 'a) ->
  on_target:('b -> int -> unit) ->
  ('b * Property.formula * (unit -> bool)) list ->
  Colored_slots.plan -> int

(** Return established named verdicts. *)
val verdicts :
  check:(unit -> unit) ->
  ?on_answer:(string -> bool -> unit) ->
  properties:Property.t list ->
  Colored_slots.plan ->
  Colored_slots.graph -> (string * Yojson.Safe.t) list

(** Execute the stage or subprocess described by this module. *)
val run :
  start:float ->
  parsed:float ->
  check:(unit -> unit) ->
  ?properties:string ->
  ?inputs:Property.t list ->
  ?on_answer:(string -> bool -> unit) ->
  ?sample_ctl:bool ->
  ?on_prefix:(Colored_slots.plan ->
              Colored_slots.graph -> unit) ->
  ?dead:(string -> bool) ->
  Config.t ->
  Colored_slots.plan ->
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
               | `Int of int
               | `List of Yojson.Safe.t list
               | `Null
               | `String of string ])
             list
         | `Bool of bool
         | `Int of int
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

(** Compute unfolded ctl queries using the checked colored solve representation. *)
val unfolded_ctl_queries :
  check:(unit -> unit) ->
  Colored_slots.plan ->
  Colored_slots.unfolding ->
  Property.t list ->
  (Property.t * (string * Colored_slots.ground_binding) list)
  list option

(** Compute run unfolded ctl using the checked colored solve representation. *)
val run_unfolded_ctl :
  start:float ->
  check:(unit -> unit) ->
  Config.t ->
  Colored_slots.plan ->
  (Property.t *
   (String.t * Colored_slots.ground_binding) list)
  list ->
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
