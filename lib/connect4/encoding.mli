(** A physical cell is [None] (empty), [Some true] (first player), or
    [Some false] (second player). Rows run from bottom to top. *)
type board = bool option array array

module type S = sig
  module Variable : Robdds.Intf.Variable with type t = Case.t
  module Indexed_with_copies
    (Size : sig val width : int val height : int end)
    (Copies : sig val copies : int end) : Robdds.Intf.IndexedVariable with type t = Case.t
  val requires_gravity : bool

  (** [variables width height copy], in a stable order shared by all copies.
      Böck uses only [Case.make copy false x y], with [0 <= y <= height].
      The color tag is constant; it does not introduce another variable. *)
  val variables : int -> int -> int -> Case.t list
  val renaming : int -> int -> int -> int -> (Case.t * Case.t) list
  val empty_assignment : Case.t -> bool

  (** [assignment cells copy] requires a physical board (with gravity for Böck). *)
  val assignment : board -> int -> Case.t -> bool
  val decode : int -> int -> int -> (Case.t -> bool) -> board option
  module Make (B : Robdds.Intf.S with type var = Case.t) : sig
    val domain : int -> int -> int -> B.t
    val empty : int -> int -> int -> B.t
    val occupied : int -> int -> int -> int -> int -> B.t
    val piece : int -> int -> int -> bool -> int -> int -> B.t
    (* Bit updates only; playability and gravity belong to Rules. *)
    val place : int -> int -> int -> int -> bool -> int -> int -> B.t
  end
end

module Classic : S
module Bock : S

(** Böck with variables ordered by column, then bottom-to-top height
    (including the sentinel), then copy. Uses the same bits as [Bock]. *)
module Bock_columns : S
