module Make (B : Robdds.Intf.S with type var = Case.t) : sig
  type layer = B.t * B.t * B.t * B.t * B.t

  (** [won gravity width height aligned] calcule les positions accessibles et
      leur classement. La recherche part du plateau vide, avec le premier
      joueur aux traits. Le résultat contient une fonction d'affichage, les
      variables du plateau, les couches dans l'ordre inverse de leur découverte
      (du pli le plus profond au pli 0) et les ensembles classés par négamax.
      Chaque couche est (transition à jouer depuis ce pli, positions non
      terminales, victoires du joueur qui vient de jouer, victoires de son
      adversaire, nulles). Les trois ensembles terminaux sont ceux découverts
      à ce pli ; les positions non terminales sont classées par négamax. La
      dernière couche de la liste décrit le pli 0, le plateau vide. *)
  val won : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t)
end
