(** Compile temporal queries and evaluate them on symbolic reachable states. Timeouts are
    durations in seconds; deadlines are absolute wall-clock times. A supplied [check]
    remains the caller's cancellation hook. *)

(** Parse an integer-expression syntax node into the property AST. *)
val integer : Yojson.Safe.t -> Property.integer

(** Evaluate a property atom against an original marking. *)
val atom : [> `List of Yojson.Safe.t list ] -> Property.formula
type projected_graph = {
  index : int array;
  markings : Z.t array array;
  edges : int list array;
}

(** Build the checked explicit projection used by temporal proofs. *)
val projection :
  check:(unit -> unit) ->
  bounds:Z.t option array ->
  ?sums:(int array * Z.t) list ->
  ?size:int ->
  Petri.t ->
  Property.formula list -> bool array array * int list array * int

(** Check the projected automaton acceptance condition. *)
val projection_accepts :
  ?size:int ->
  check:(unit -> unit) ->
  bool array array -> int list array -> Yojson.Safe.t -> bool

(** Check the certificate for symmetry before reporting a result. *)
val prove_symmetry :
  check:(unit -> unit) ->
  deadline:float ->
  progress:(string -> string option -> unit) ->
  skip:string list ->
  Petri.t ->
  Config.t -> string -> (string -> bool -> int -> unit) -> unit

(** Check the certificate for projections before reporting a result. *)
val prove_projections :
  check:(unit -> unit) ->
  deadline:float ->
  progress:(string -> string option -> unit) ->
  skip:string list ->
  structure:Ltl_structure.t ->
  Petri.t ->
  Config.t -> string -> (string -> int -> unit) -> unit

type measurement = {
  name : string;
  mutable calls : int;
  mutable seconds : float;
}
module Make :
  (B : Robdds.Intf.S with type var = int)
    ->
    sig

      type layers = { seen : B.t array; frontier : B.t array; }
      type buchi_checkpoint =
          Winning of B.t array * layers option
        | Terminal_approach of B.t array * layers
        | Accepting_sink of layers

      (** Compute backward layers using the checked ltl representation. *)
      val backward_layers :
        check:(unit -> unit) ->
        empty:(B.t array -> bool) ->
        extend:(B.t array -> unit) ->
        stop:(B.t array -> bool) ->
        predecessor:(B.t array -> int -> B.t) ->
        save:(layers -> unit) -> B.t array -> layers -> B.t array

      (** Execute this module's solving stage using the supplied model, context and callbacks. *)
      val solve :
        ?on_counterexample:(string -> Yojson.Safe.t -> unit) ->
        check:(unit -> unit) ->
        progress:(string -> unit) ->
        deadline:float ->
        reclaim:(unit -> unit) ->
        ?profile:((string *
                   [> `Assoc of
                        (string *
                         ([> `Assoc of
                               (string * [> `Float of float | `Int of int ])
                               list
                           | `Bool of bool
                           | `Float of float
                           | `Int of int
                           | `Null
                           | `String of string ]
                          as 'a))
                        list
                    | `List of [> `Assoc of (string * 'a) list ] list
                    | `Null ])
                  list -> unit) ->
        ?population:Population.t ->
        ?memory_status:(unit -> (string * 'a) list) ->
        ?with_operation_check:(check:(unit -> unit) -> (unit -> B.t) -> B.t) ->
        ?and_exists_bounded:(work:int ->
                             B.VarsSet.t -> B.t -> B.t -> B.t option) ->
        ?automatic:bool ->
        ?on_the_fly:bool ->
        ?skip:string list ->
        Symbolic.Make(B).model ->
        B.t ->
        string ->
        (string * [> `Bool of bool ]) list *
        [> `Assoc of (string * Yojson.Safe.t) list ]
    end
