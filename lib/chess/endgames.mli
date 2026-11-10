type color = White | Black
type piece = King | Queen | Rook | Bishop | Knight | Pawn
type board = Current | Next

(** Les cases sont des couples (colonne, rangée), d'origine a1 = (0, 0).
    [variables Current] et [variables Next] énumèrent les mêmes bits dans le
    même ordre ; le renommage doit respecter l'ordre du ROBDD. L'appelant doit
    restreindre les deux états aux positions cohérentes, comportant notamment
    exactement un roi de chaque couleur.

    Les callbacks de transition décrivent intégralement l'état suivant et
    valident les droits nécessaires aux coups spéciaux. [en_passant] vérifie
    notamment l'historique et retire le pion capturé ; [castle] vérifie la
    présence de la tour, les droits et toutes les cases entre roi et tour. *)
module type Encoding = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
  val pawn_start_rank : color -> int
  val promotion_rank : color -> int
end

module Make (B : Robdds.Intf.S) (E : Encoding with type bdd = B.t and type var = B.var) : sig
  val attacks : board -> color -> piece -> Square.t -> Square.t -> B.t
  val attacked : board -> color -> Square.t -> B.t
  val safe : board -> color -> B.t
  val before : B.t -> B.t -> B.t
  val transition : color -> B.t
end
