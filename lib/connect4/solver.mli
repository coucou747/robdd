module Make (B : Robdds.Intf.S with type var = Case.t) : sig
  type layer = B.t * B.t * B.t * B.t * B.t

  (** [won gravity width height aligned] calcule les positions accessibles et
      leur classement. Le résultat contient une fonction d'affichage, les
      variables du plateau, les couches dans l'ordre inverse de leur découverte
      et les ensembles (gagnantes, perdantes, nulles) obtenus par négamax.
      Chaque couche est (transition suivante, positions en cours, gagnantes,
      perdantes, nulles). *)
  val won : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t)
end
