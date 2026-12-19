(** A typed request DAG. [t] owns interning tables; [add] preserves typed dependencies. *)

type problem_id = Problem_graph.problem_id
type comparison = Eq | Ne | Lt | Le | Gt | Ge
type linear_expr =
    Constant_int of Z.t
  | Tokens of string list
  | Add of linear_expr list
  | Scale of Z.t * linear_expr
type _ request =
    State_count : problem_id -> Z.t request
  | Deadlock_count : problem_id -> Z.t request
  | Transition_count : problem_id -> Z.t request
  | Maximum : problem_id * linear_expr -> Z.t request
  | Minimum : problem_id * linear_expr -> Z.t request
  | EF : problem_id * Property.formula -> bool request
  | AG : problem_id * Property.formula -> bool request
  | CTL : problem_id * Property.formula -> bool request
  | LTL : problem_id * string -> bool request
  | Product : Z.t request list -> Z.t request
  | Sum : Z.t request list -> Z.t request
  | All : bool request list -> bool request
  | Any : bool request list -> bool request
  | Compare : comparison * Z.t request * Z.t request -> bool request
  | Constant_int_request : Z.t -> Z.t request
  | Constant_bool_request : bool -> bool request
type packed = Pack : int * 'a request * int list -> packed
type t

(** Allocate a fresh instance of the structure described by this module. *)
val create : unit -> t

(** Intern a typed request and return its identifier, retaining the identifiers of its
    dependencies. *)
val add : t -> 'a request -> int

(** Return the retained request nodes and their dependency identifiers. *)
val nodes : t -> packed list

(** Return the number of retained entries. *)
val size : t -> int

(** Return the stable serialization key used to intern this value. *)
val fingerprint : 'a -> string
