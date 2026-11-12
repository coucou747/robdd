val default_strategy : Robdds.Quotient.strategy
(* Finale roi, fou et cavalier blancs contre roi noir. Une pièce capturée est
    représentée par [None], avec une case canonique dans l'encodage. *)
type turn = White | Black
type position = { white_king : int; black_king : int; knight : int option; bishop : int option; turn : turn }
type outcome = Mate_in of int | Draw | Unknown
type move = { piece : string; from_square : int; to_square : int; capture : string option; position : position }
module Var_with_copies(Copies:sig val copies:int end):Robdds.Intf.IndexedVariable with type t=int*int
module Var : Robdds.Intf.IndexedVariable with type t = int * int
module Make_with_options (B : Robdds.Intf.S with type var = int*int)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) : sig
  type report
  type layer_count = { turn : turn; plies : int; positions : int }
  val valid : int -> turn -> B.t * B.t
  (* Positions légales avec les deux pièces encore présentes, par trait. *)
  val material_positions : unit -> int * int
  val transition_piece : turn -> Endgames.piece -> B.t
  val transitions : turn -> B.t list
  val transition : turn -> B.t
  val before : B.t -> B.t -> B.t
  val is_valid : position -> bool
  (* Si [max_plies] est donné, les positions non classées sont [Unknown], sauf
      les nulles terminales prouvées. Sans limite, calcul jusqu'au point fixe. *)
  val build : ?max_plies:int -> ?on_layer:(layer_count -> unit) -> unit -> report
  val complete : report -> bool
  val outcome : report -> position -> outcome
  val moves : report -> position -> move list
  (* [None] signifie qu'un résultat optimal n'est pas encore connu. *)
  val best_moves : report -> position -> move list option
  val principal_variation : report -> position -> (move list * bool) option
  (* Comptes exacts, distingués par trait et nombre de demi-coups. *)
  val layer_counts : report -> layer_count list
  (* [None] signifie que la distance demandée n'a pas encore été calculée. *)
  val exact_mates : report -> turn -> int -> B.t option
  val canonical_exact_mates : report -> turn -> int -> B.t option
  (* Les nulles ne sont entièrement connues qu'une fois le point fixe atteint. *)
  val draws : report -> turn -> B.t option
  (* Même avant convergence : sous-ensemble des nulles déjà démontrées. *)
  val known_draws : report -> turn -> B.t
  val iter_positions : turn -> (position -> unit) -> B.t -> unit
  (* Avec [present_only], limite les comptes aux positions où les deux pièces
     sont encore présentes, comme dans les tables de finales KBNK. *)
  val totals : ?present_only:bool -> report -> int * int option * int * int option
end

module Make(B:Robdds.Intf.S with type var=Var.t): module type of Make_with_options(B)(struct
  let strategy=default_strategy let copies=Robdds.Quotient.copies strategy end)
