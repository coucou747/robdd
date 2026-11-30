(** Les variables sont ordonnées : [compare] et [equal] doivent définir la
    même égalité. [compare] peut renvoyer tout entier négatif ou positif. *)
module type Variable = sig
  type t
  val compare : t -> t -> int
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

(** Une variable munie d'un indice utilisable par les représentations C.
    L'indice est stable, non négatif et représentable par un [int] C. Deux
    variables ont le même indice exactement lorsqu'elles sont égales.
    L'ordre est inversé : si [compare a b < 0], alors [index a > index b],
    car les indices des nœuds C décroissent le long des branches. *)
module type IndexedVariable = sig
  include Variable
  val index : t -> int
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

  (** [count] et [iter] prennent la liste, sans doublons, de toutes les
      variables du diagramme et éventuellement de variables supplémentaires. *)
  val count : var list -> t -> int

  (** Exact decimal cardinality; rejects duplicate or missing variables. *)
  val count_exact : var list -> t -> string

  (** Distinct reachable physical decision nodes, excluding terminals and
      compact truth-table leaves. Sharing and complemented edges count once.
      Uses a cache local to the call, released before returning. *)
  val count_nodes : t -> int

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

  (** Simultaneous exchange of adjacent variable pairs. The explicit map must
      cover the diagram and be reciprocal; C68MT requires index xor 1. *)
  val swap_adjacent : var VarsMap.t -> t -> t

  (** [polarity_flip vars bdd] remplace simultanément chaque variable de [vars]
      par sa négation : le résultat en [get] vaut [fetch get' bdd], où [get']
      inverse les variables indiquées. Les doublons sont ignorés, les variables
      absentes sont sans effet. Le parcours utilise un cache. *)
  val polarity_flip : var list -> t -> t

  (** Quantification existentielle des variables indiquées. *)
  val remove_variables : VarsSet.t -> t -> t

  (** [and_exists vars a b] vaut [remove_variables vars (a &&& b)].
      Les variables absentes sont sans effet ; l'ensemble vide donne AND. *)
  val and_exists : VarsSet.t -> t -> t -> t

  (** [and_exists_flip vars map a b] vaut
      [rename_variables map (and_exists vars a b)]. Le renommage doit
      préserver strictement l'ordre du support après quantification. *)
  val and_exists_flip : VarsSet.t -> var VarsMap.t -> t -> t -> t
end

module type Implementation = functor (Var : Variable) -> S with type var = Var.t
module type IndexedImplementation = functor (Var : IndexedVariable) -> S with type var = Var.t
