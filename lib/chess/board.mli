(** Chaque variable indique si une case contient une pièce. *)
module Make (B : Robdds.Intf.S with type var = Square.t) : sig
  val squares : int -> Square.t list
 
  (** Une pièce par ligne et colonne ; [queens] interdit aussi les diagonales. *)
  val position : queens:bool -> int -> B.t

  (** Exactement [n] cavaliers sur [n] × [n], sans attaque mutuelle. *)
  val knights : int -> B.t
end
