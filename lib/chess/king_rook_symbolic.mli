(* Dix-neuf bits par état, entrelacés avec ceux de l'état suivant. *)
module Var : Robdds.Intf.IndexedVariable with type t = int * int

module Make (B : Robdds.Intf.S with type var = Var.t) : sig
  type result_counts = { winning : int; drawn : int }
  type counts = { white : result_counts; black : result_counts }
  type table
  (* L'ensemble des positions cohérentes et les échecs au roi noir. *)
  val valid : int -> King_rook.turn -> B.t * B.t
  (* Relation entre état courant (0) et état suivant (1). *)
  val transition : King_rook.turn -> B.t
  (* Préimage existentielle : quantifie l'état suivant. *)
  val before : B.t -> B.t -> B.t
  (* Construit les ensembles cumulatifs de mat forcé par point fixe. *)
  val build : unit -> table
  (* Chaque trait constitue un état distinct ; la tour capturée est incluse. *)
  val counts : table -> counts
  (* Classe les états sans conserver les couches de distance. *)
  val count_only : unit -> counts
  val is_valid : King_rook.position -> bool
  val outcome : table -> King_rook.position -> King_rook.outcome
  (* Les successeurs sont extraits de la relation de transitions symbolique. *)
  val moves : table -> King_rook.position -> King_rook.move list
  val best_moves : table -> King_rook.position -> King_rook.move list
  val principal_variation : table -> King_rook.position -> King_rook.move list * bool
end
