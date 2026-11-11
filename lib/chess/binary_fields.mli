(** Champs binaires indépendants de leur disposition dans l'ordre ROBDD.
    Les variables d'un champ sont données du bit de poids faible au plus fort. *)
module Make (B : Robdds.Intf.S) : sig
  val bit : int -> int -> bool

  (** Teste les bits de poids faible de la valeur, sur la largeur du champ. *)
  val value : B.var list -> int -> B.t
  val equal : B.var list -> B.var list -> B.t
  val less : B.var list -> B.var list -> B.t
  val decode : (B.var -> bool) -> B.var list -> int

  (** Les variables absentes des bindings valent faux. *)
  val bindings : (B.var * bool) list -> B.var -> bool
end
