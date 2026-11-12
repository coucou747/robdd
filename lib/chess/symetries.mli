(** Symétries géométriques sans échange des couleurs ni du trait. *)
open Endgames
type transform = Identity | Rotate90 | Rotate180 | Rotate270 | MirrorFiles | MirrorRanks | Diagonal | AntiDiagonal
val transforms : transform list
val apply : transform -> Square.t -> Square.t
val inverse : transform -> transform
val default_strategy : Robdds.Quotient.strategy
module Make (B:Robdds.Intf.S) (E:Encoding with type bdd=B.t and type var=B.var) : sig
  module Q : module type of Robdds.Quotient.Make(B)
  (* [domain] porte sur la copie 0, avec un encodage injectif de l'état physique.
      [E.Current] désigne la copie 0. Les listes de [variables] ont le même ordre
      logique pour les copies 0,1,2 ; les renommages entre copies sont ordonnés. *)
  val create : variables:(int -> B.var list) -> domain:B.t -> transform list * Q.t
end
