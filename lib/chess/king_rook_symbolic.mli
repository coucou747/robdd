val default_strategy : Robdds.Quotient.strategy
(* Dix-neuf bits par état, entrelacés avec ceux de l'état suivant. *)
module Var_with_copies(Copies:sig val copies:int end):Robdds.Intf.IndexedVariable with type t=int*int
module Var : Robdds.Intf.IndexedVariable with type t = int * int

module Make_with_options (B : Robdds.Intf.S with type var = int*int)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) : sig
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
  val canonical_counts : table -> counts
  (* Classe les états sans conserver les couches de distance. *)
  val count_only : unit -> counts
  val is_valid : King_rook.position -> bool
  val outcome : table -> King_rook.position -> King_rook.outcome
  (* Les successeurs sont extraits de la relation de transitions symbolique. *)
  val moves : table -> King_rook.position -> King_rook.move list
  val best_moves : table -> King_rook.position -> King_rook.move list
  val principal_variation : table -> King_rook.position -> King_rook.move list * bool
end

module Make(B:Robdds.Intf.S with type var=Var.t): module type of Make_with_options(B)(struct
  let strategy=default_strategy let copies=Robdds.Quotient.copies strategy end)
