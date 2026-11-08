(** Les variables sont ordonnées : [compare] et [equal] doivent définir la
    même égalité. [compare] peut renvoyer tout entier négatif ou positif. *)
module type Variable = sig
  type t
  val compare : t -> t -> int
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

(** Opérations sur des ROBDD canoniques pour un même ordre de variables. *)
module type S = sig
  type t
  type var
  val not' : t -> t
  val t : t
  val f : t
  val asserttrue : var -> t
  val assertfalse : var -> t
  val assertvar : var -> bool -> t

  (** Les listes passées à [conj] et [disj] doivent être non vides. *)
  val conj : t list -> t
  val disj : t list -> t
  val (&&&) : t -> t -> t
  val (|||) : t -> t -> t
  val equal_var : var -> var -> t
  val equals : t -> t -> bool
  val fetch : (var -> bool) -> t -> bool
  val pp : Format.formatter -> t -> unit

  (** [count] et [iter] prennent la liste, sans doublons, de toutes les
      variables du diagramme et éventuellement de variables supplémentaires. *)
  val count : var list -> t -> int
  val iter : ((var * bool) list -> unit) -> var list -> t -> unit
  module VarsSet : sig
    include Set.S with type elt = var
    val from_list : var list -> t
  end
  module VarsMap : sig
    include Map.S with type key = var
    val from_list : (var * 'a) list -> 'a t
  end

  (** Le renommage doit préserver strictement l'ordre des variables présentes
      et ne pas fusionner deux variables. Les variables absentes de la table
      restent inchangées. *)
  val rename_variables : var VarsMap.t -> t -> t

  (** Quantification existentielle des variables indiquées. *)
  val remove_variables : VarsSet.t -> t -> t
  val count_nodes : t -> int
end

module type Implementation = functor (Var : Variable) -> S with type var = Var.t
