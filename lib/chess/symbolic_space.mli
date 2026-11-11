(** Projection d'une relation entre des espaces de tailles éventuellement
    différentes. Le module ne dépend ni des pièces ni des règles des échecs. *)
module Make (B : Robdds.Intf.S) : sig
  type t

  (** [target] et [target_next] décrivent les mêmes bits, dans un ordre
      compatible avec le renommage ROBDD. [source] et [target_next] sont
      disjoints. Les trois listes sont sans doublons. *)
  val create : source:B.var list -> target:B.var list -> target_next:B.var list -> t
  val singleton : B.var list -> (B.var -> bool) -> B.t

  (** Les ensembles d'entrée et de sortie utilisent les variables courantes. *)
  val before : t -> B.t -> B.t -> B.t
  val before_any : t -> B.t list -> B.t -> B.t
  val after : ?target:B.t -> t -> B.t -> B.t -> B.t
  val after_any : ?target:B.t -> t -> B.t list -> B.t -> B.t
end
