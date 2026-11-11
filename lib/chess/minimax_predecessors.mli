(** Prédécesseurs minimax partagés par W/L/D et les horizons de distance. *)
module Make (B : Robdds.Intf.S) : sig
  type evidence = { winning_move : B.t; escaping_move : B.t }
  type values = { winning : B.t; losing : B.t }

  (** Au moins un coup vers un état légal qui n'est pas encore gagnant pour
      l'adversaire. Le complément reste relatif au domaine cible. *)
  val escaping : before:(B.t -> B.t) -> valid:B.t -> winning:B.t -> B.t
  val of_target : before:(B.t -> B.t) -> valid:B.t -> winning:B.t -> losing:B.t -> evidence
  val union : evidence list -> evidence

  (** Extension monotone des ensembles précédents. [losing_domain] doit
      exclure les positions sans coup non perdantes : W/L/D utilise les états
      actifs avec au moins un coup ; la passe de distance utilise les pertes
      déjà prouvées, en initialisant séparément le mat à zéro. *)
  val advance : winning_domain:B.t -> losing_domain:B.t -> values -> evidence -> values
end
