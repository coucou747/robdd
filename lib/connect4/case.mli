(** Variable d'une case : code Morton, colonne, ligne, couleur et numéro de plateau. *)
type t = int * int * int * bool * int
val make : int -> bool -> int -> int -> t
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

(** Numérotation dense des variables de deux états d'un plateau fixé. *)
module Indexed (Size : sig val width : int val height : int end) :
  Robdds.Intf.IndexedVariable with type t = t

val default_copies : int
module Indexed_with_copies(Size:sig val width:int val height:int end)(Copies:sig val copies:int end)
  : Robdds.Intf.IndexedVariable with type t=t
