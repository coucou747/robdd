type color = White | Black
type piece = King | Queen | Rook | Bishop | Knight | Pawn
type board = Current | Next
type castle_side = King_side | Queen_side

(** Les cases sont des couples (colonne, rangée), d'origine a1 = (0, 0).
    [variables Current] et [variables Next] énumèrent les mêmes bits dans le
    même ordre ; le renommage doit respecter l'ordre du ROBDD. L'appelant doit
    restreindre les deux états aux positions cohérentes, comportant notamment
    exactement un roi de chaque couleur. [occupied] doit être vrai exactement
    lorsque [at] indique une pièce sur la case.

    [frame] encode les contraintes communes à tous les déplacements d'une
    pièce ; [move] complète la mise à jour selon le départ, la destination et
    la promotion. Leur conjonction décrit intégralement l'état suivant. Le
    cadre d'un pion s'applique également à sa prise en passant, dont le callback
    complète la mise à jour ; [castle] décrit à lui seul la mise à jour du
    roque. [en_passant_right color destination] indique que le dernier coup
    adverse autorise cette case de prise ; [castle_right] indique le droit au
    roque du côté donné. Les autres conditions des coups spéciaux sont
    vérifiées par le foncteur. *)
module type Encoding = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val frame : color -> piece -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant_right : color -> Square.t -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle_right : color -> castle_side -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
  val pawn_start_rank : color -> int
  val promotion_rank : color -> int
end

module Make (B : Robdds.Intf.S) (E : Encoding with type bdd = B.t and type var = B.var) : sig
  val attacks : board -> color -> piece -> Square.t -> Square.t -> B.t
  val attacked : board -> color -> Square.t -> B.t
  val safe : board -> color -> B.t
  val before : B.t -> B.t -> B.t
  (* [source] et [target] restreignent les états ; [pieces] permet de
     partitionner la relation selon le type de pièce déplacée. *)
  val transition : ?source:B.t -> ?target:B.t -> ?pieces:piece list -> color -> B.t
end
