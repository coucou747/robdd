type color = White | Black
type piece = King | Queen | Rook | Bishop | Knight | Pawn
type board = Current | Next
type castle_side = King_side | Queen_side

(** Les cases sont des couples (colonne, rangée), d'origine a1 = (0, 0).
    [variables Current] et [variables Next] énumèrent les mêmes bits dans le
    même ordre ; le renommage doit respecter l'ordre du ROBDD. L'appelant doit
    restreindre les deux états aux positions cohérentes, comportant notamment
    exactement un roi de chaque couleur. [occupied] doit être vrai exactement
    lorsque [at] indique une pièce sur la case.

    [frame] encode les contraintes communes à tous les déplacements d'une
    pièce ; [move] complète la mise à jour selon le départ, la destination et
    la promotion. Leur conjonction décrit intégralement l'état suivant. Le
    cadre d'un pion s'applique également à sa prise en passant, dont le callback
    complète la mise à jour ; [castle] décrit à lui seul la mise à jour du
    roque. [en_passant_right color destination] indique que le dernier coup
    adverse autorise cette case de prise ; [castle_right] indique le droit au
    roque du côté donné. Les autres conditions des coups spéciaux sont
    vérifiées par le foncteur. *)
module type Encoding = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val frame : color -> piece -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant_right : color -> Square.t -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle_right : color -> castle_side -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
  val pawn_start_rank : color -> int
  val promotion_rank : color -> int
end

module Make (B : Robdds.Intf.S) (E : Encoding with type bdd = B.t and type var = B.var) : sig
  val attacks : board -> color -> piece -> Square.t -> Square.t -> B.t
  val attacked : board -> color -> Square.t -> B.t
  val safe : board -> color -> B.t
  val before : B.t -> B.t -> B.t
  (* [source] et [target] restreignent les états ; [pieces] permet de
     partitionner la relation selon le type de pièce déplacée. *)
  val transition : ?source:B.t -> ?target:B.t -> ?pieces:piece list -> color -> B.t
end

(** Résultat vu du côté des Blancs ; une recherche bornée peut être inconnue. *)
type outcome = Mate_in of int | Draw | Unknown
type layer_count = { turn : color; plies : int; positions : int }

(** Les listes [variables Current] et [variables Next] doivent décrire les
    mêmes bits dans le même ordre, compatible avec le renommage ROBDD.
    [valid], [black_in_check] et [active] portent sur l'état courant ;
    [assignment] et [decode] convertissent les positions de cette copie.

    Les relations vont de [Current] vers [Next]. Elles peuvent inclure des
    états invalides, que le solveur filtre aux deux extrémités, mais tout coup
    entre deux états valides doit être légal. [active] est faux pour les états
    terminaux nuls par matériel insuffisant ; les relations ne doivent pas
    autoriser de coup depuis ces états. *)
module type Game = sig
  type bdd
  type var
  type position
  type move
  val variables : board -> var list
  val valid : color -> bdd
  val black_in_check : bdd
  val active : bdd
  val relations : color -> bdd list
  val is_valid : position -> bool
  val turn : position -> color
  val assignment : position -> var -> bool
  val decode : color -> (var * bool) list -> position
  val move : position -> position -> move
  val destination : move -> position
  val compare_moves : move -> move -> int
  val equal_positions : position -> position -> bool
end

(** Point fixe minimax partagé pour les finales où seuls les Blancs peuvent
    mater : ils cherchent le mat le plus rapide, les Noirs choisissent la
    nulle ou retardent le mat. Les victoires noires et les règles de répétition
    et des 50/75 coups ne sont pas modélisées. *)
module Solver (B : Robdds.Intf.S)
    (G : Game with type bdd = B.t and type var = B.var) : sig
  type quotient = {domain:B.t;expand:B.t->B.t;preimage:color->B.t->B.t}
  type report
  val before : B.t -> B.t -> B.t
  val build : ?quotient:quotient -> ?max_plies:int -> ?on_layer:(layer_count -> unit) -> unit -> report
  val complete : report -> bool
  val totals : ?active_only:bool -> report -> int * int option * int * int option
  val count_only : ?quotient:quotient -> unit -> int * int option * int * int option
  val outcome : report -> G.position -> outcome
  val layer_counts : report -> layer_count list
  val exact_mates : report -> color -> int -> B.t option
  val canonical_exact_mates : report -> color -> int -> B.t option
  val canonical_totals : ?active_only:bool -> report -> int * int option * int * int option
  val draws : report -> color -> B.t option
  val known_draws : report -> color -> B.t
  val iter_positions : color -> (G.position -> unit) -> B.t -> unit
  val moves : report -> G.position -> G.move list
  (* [None] : le résultat est inconnu à la profondeur calculée. *)
  val best_moves : report -> G.position -> G.move list option
  val principal_variation : report -> G.position -> (G.move list * bool) option
end

(** Un espace matériel. Les copies Current/Next peuvent avoir un nombre de
    variables différent de celui d'un autre espace. *)
module type Space = sig
  type bdd
  type var
  val variables : board -> var list
  val squares : Square.t list
  val at : board -> color -> piece -> Square.t -> bdd
  val occupied : board -> Square.t -> bdd
  val valid : board -> color -> bdd
  val en_passant_right : color -> Square.t -> bdd
  val castle_right : color -> castle_side -> bdd
end

(** Extract one legal Current-state witness. Raises [Invalid_argument] if
    the input depends on variables outside Current. Counters are conventional. *)
module Fen (B : Robdds.Intf.S)
    (S : Space with type bdd = B.t and type var = B.var) : sig
  val of_bdd : turn:color -> B.t -> string option
end

module type Updates = sig
  type bdd
  val frame : color -> piece -> bdd
  val move : color -> piece -> Square.t -> Square.t -> piece option -> bdd
  val en_passant : color -> Square.t -> Square.t -> bdd
  val castle : color -> Square.t -> Square.t -> bdd
end
module Between (B : Robdds.Intf.S)
    (Source : Space with type bdd = B.t and type var = B.var)
    (Target : Space with type bdd = B.t and type var = B.var)
    (Update : Updates with type bdd = B.t) : sig
  val before : B.t -> B.t -> B.t
  val transition : ?pieces:piece list -> color -> B.t
end

type 'a classification = {
  valid : 'a; mate : 'a; stalemate : 'a; dead : 'a;
  win : 'a; lose : 'a; draw : 'a;
}

(** Point fixe à deux joueurs, y compris les victoires noires et les cycles.
    Les classifications des arcs externes doivent être complètes. *)
module Retrograde (B : Robdds.Intf.S) : sig
  type arc = { target : color -> B.t classification; preimage : color -> B.t -> B.t }
  type report = { white : B.t classification; black : B.t classification;
                  complete : bool; iterations : int }
  val solve : ?max_iterations:int ->
    ?on_iteration:(int -> B.t classification -> B.t classification -> unit) ->
    valid:(color -> B.t) -> in_check:(color -> B.t) -> dead:(color -> B.t) ->
    internal:(color -> B.t -> B.t) -> exits:arc list -> unit -> report
  val values : report -> color -> B.t classification

  type distance_layer = { winning : B.t; losing : B.t }
  type distances
  type distance_arc = { game : arc; layers : color -> int -> distance_layer }

  (** Deuxième passe optionnelle : distances minimax en demi-coups, y compris
      après un changement d'espace. Les distances externes doivent être
      complètes. Le mat vaut zéro ; les nulles n'ont pas de distance. *)
  val distances : ?expand:(B.t -> B.t) -> report:report -> internal:(color -> B.t -> B.t) ->
    exits:distance_arc list -> unit -> distances
  val at_most : distances -> color -> int -> distance_layer
  val canonical_at_most : distances -> color -> int -> distance_layer
  (* Convertit les couches d'une table vers un autre codage d'états.
      [map] transforme un ensemble physique source en ensemble physique cible;
      [canonicalize] restreint ensuite cet ensemble aux représentants cibles. *)
  val transform_distances : distances -> map:(B.t -> B.t) -> canonicalize:(B.t -> B.t) ->
    expand:(B.t -> B.t) -> distances
  val distance : distances -> color -> (B.var -> bool) -> int option
end
