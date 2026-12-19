(** Exact symbolic counting for supported functional colored patterns. Timeouts are durations in
    seconds; deadlines are absolute wall-clock times. A supplied [check] remains the
    caller's cancellation hook. *)

module Color = Colored_pnml.Model
module B : module type of Robdds.Table.Make(Symbolic.V)
type layout = {
  places : int;
  width : int;
  current : int array array;
  next : int array array;
  state_vars : int list;
}
type pattern = Copy_ring | Increment_gate

(** Return current-state variables in the model's counting order. *)
val vars : int -> int -> bool -> int array array

(** Recognize the supported structural pattern and return its parameters. *)
val classify : Color.t -> (int * int) list -> (int * int * int * int) option

(** Test whether the input belongs to the supported checked structural class. *)
val eligible : Color.t -> (int * int) list -> bool

(** Conjoin all operands; the empty conjunction is true. *)
val all : B.t list -> B.t

(** Disjoin all operands; the empty disjunction is false. *)
val any : B.t list -> B.t

(** Encode an exact constant in little-endian bit order. *)
val constant_bits : B.var array -> int -> B.t

(** Construct the symbolic unsigned upper comparison. *)
val le : B.var array -> int -> B.t

(** Compute successors using the supplied event or interface representation. *)
val image : check:(unit -> unit) -> layout -> B.t -> B.t -> int list -> B.t

(** Read the Table backend's current allocation and operation diagnostics. *)
val table_details :
  unit ->
  (string *
   [> `Assoc of
        (string *
         [> `Assoc of
              (string *
               [> `Assoc of (string * [> `Int of int ]) list | `Int of int ])
              list ])
        list ])
  list

(** Compute or certify the requested state-space information, reporting only exact attained
    maxima or exact completed counts. *)
val state_space :
  check:(unit -> unit) ->
  memory:int ->
  progress:(int -> unit) ->
  Color.t -> (int * int) list -> (Z.t * int * int) option
