type t = int * int
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

(** Numérotation dense des cases d'un échiquier de taille fixée. *)
module Indexed (Size : sig val size : int end) :
  Robdds.Intf.IndexedVariable with type t = t
