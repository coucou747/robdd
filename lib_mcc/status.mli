(** Stable solver statuses and structured failures. *)

type t =
    Solved
  | Unsupported
  | Variable_limit
  | Timeout
  | Out_of_memory
  | Bound_exceeded
  | Invalid_input
  | Internal_error

(** Return the stable textual form of the supplied value. *)
val to_string : t -> string
exception Error of t * string

(** Raise [Error] with the supplied status and message. *)
val fail : t -> string -> 'a
