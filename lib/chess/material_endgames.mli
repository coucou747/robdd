(** Finales à matériel fixé, deux couleurs, sans droits de roque. Le trait est
    représenté par deux ensembles distincts. Les captures et promotions changent
    de matériel ; aucune variable « pièce capturée » n'est conservée. *)
open Endgames

type material = (color * piece) list
type position = { material : material; placement : int list; turn : color; en_passant : int option }
type value = Win | Lose | Draw | Unknown
type move = { color : color; piece : piece; from_square : int; to_square : int;
              promotion : piece option; capture : (color * piece * int) option; position : position }
val move : position -> position -> move
val normalize : material -> material
val material : ?color:color -> ?bishops:int -> ?knights:int -> ?rooks:int ->
  ?queens:int -> ?pawns:int -> unit -> material
val position : ?en_passant:int -> white_king:int -> black_king:int ->
  pieces:(color * piece * int) list -> turn:color -> unit -> position
val rank : material -> int * int
val dependencies : material -> material list
val closure : material list -> material list
val enumerate_materials : ?colors:color list -> max_pieces:int -> unit -> material list

(** [max_pieces] inclut les deux rois. Les six bits homologues des pièces sont
    entrelacés, puis les copies de chaque bit. Quatre bits supplémentaires
    d'éligibilité EP sont utilisés seulement si chaque couleur a un pion.
    Pour C68, [copies * (6 * max_pieces + 4) <= 256] est nécessaire. Les cases peuvent
    décrire un sous-plateau fermé pour les tests ; les rangées restent celles
    de l'échiquier 8 × 8. *)
module type Config = sig val max_pieces : int val squares : Square.t list end
type variable_order = Interleaved | Boards_separated | Coordinates_interleaved
(** Choisit l'ordre des copies sans changer l'identité (bit,copie).
    [Interleaved] alterne courant/suivant pour chaque bit ; [Boards_separated]
    place tous les bits courants avant tous les bits suivants ;
    [Coordinates_interleaved] entrelace x et y à poids égal, puis les copies. *)
module Variables_with_copies(C:Config)(O:sig val order:variable_order val copies:int end)
  : Robdds.Intf.IndexedVariable with type t=int*int
module Variables_with_order (C : Config) (O : sig val order : variable_order end)
  : Robdds.Intf.IndexedVariable with type t = int * int
(* Ordre historique : [Interleaved]. *)
module Variables (C : Config) : Robdds.Intf.IndexedVariable with type t = int * int
module Make_with_options (B : Robdds.Intf.S with type var = int * int) (C : Config)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) : sig
  module type Assignment = sig
    include Endgames.Space with type bdd = B.t and type var = B.var
    val material : material
    val slots : (color * piece) array
    val has_ep : bool
    val on : board -> int -> int -> B.t
    val ep : board -> int -> B.t
    val in_check : board -> color -> B.t
    val dead : color -> B.t
    val assignment : position -> B.var -> bool
    val decode : color -> (B.var * bool) list -> position
  end
  module Space (M : sig val material : material end) : Assignment
  val space : material -> (module Assignment)
  type transition = {
    target_material : material;
    relation : color -> B.t;
    before : color -> B.t -> B.t;
  }
  val transition : material -> material -> transition
  (* Préimage entre ensembles canoniques en copie 0 ; identité de convention
      avec [transition.before] lorsque la canonisation est désactivée. *)
  val canonical_before : material -> material -> color -> B.t -> B.t
  module Solver : module type of Endgames.Retrograde(B)
  type table = { material : material; states : (module Assignment); report : Solver.report; canonical_report : Solver.report;
                 mutable distances : Solver.distances option }
  val values : table -> color -> B.t classification
  val canonical_values : table -> color -> B.t classification
  val canonical_at_most : table -> color -> int -> Solver.distance_layer
  val at_most : table -> color -> int -> Solver.distance_layer
  val context : material -> Symetries.transform list * Robdds.Quotient.Make(B).t

  (** Résout d'abord récursivement toutes les dépendances, puis ce matériel.
      Les matériels échangés par rotation de 180° et permutation des couleurs
      partagent le calcul : l'autre table est obtenue par conversion ROBDD.
      Les tables complètes sont mises en cache dans l'instance du foncteur.
      [distances] vaut faux par défaut : l'activer ajoute les couches minimax
      en demi-coups à ce matériel et à toutes ses dépendances. *)
  val solve : ?distances:bool -> ?on_material:(table -> unit) -> material -> table

  (** Ajoute les cinq matériels blancs de base (KR, KQ, KN, KB, KP), puis
      traite la fermeture des racines par rang croissant. KP vient après ses
      quatre espaces de promotion. *)
  val solve_family : ?distances:bool -> ?on_material:(table -> unit) -> material list -> table list

  (** Résout toutes les combinaisons obtenues par captures/promotions à partir
      des effectifs blancs demandés, ainsi que les cinq matériels de base. *)
  val solve_counts : ?distances:bool -> ?on_material:(table -> unit) -> ?bishops:int -> ?knights:int ->
    ?rooks:int -> ?queens:int -> ?pawns:int -> unit -> table list

  val solve_up_to : ?distances:bool -> ?on_material:(table -> unit) -> ?colors:color list ->
    max_pieces:int -> unit -> table list

  val lookup : material -> table option
  val is_valid : position -> bool
  val outcome : table -> position -> value

  (** Distance minimax en demi-coups ; [None] pour une nulle. Nécessite
      [solve ~distances:true]. Une table W/L/D en cache peut être enrichie. *)
  val distance : table -> position -> int option
  val successors : position -> position list

  (** Destinations optimales selon W/L/D, puis selon la distance si calculée. *)
  val best_moves : table -> position -> position list

  (** Destinations successives et indicateur de répétition. Une position
      décisive exige les distances pour garantir la progression vers le mat. *)
  val principal_variation : table -> position -> position list * bool
end

module Make(B:Robdds.Intf.S with type var=int*int)(C:Config) :
  module type of Make_with_options(B)(C)(struct let strategy=Symetries.default_strategy let copies=Robdds.Quotient.copies strategy end)
