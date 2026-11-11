(** Finales à matériel fixé, deux couleurs, sans droits de roque. Le trait est
    représenté par deux ensembles distincts. Les captures et promotions changent
    de matériel ; aucune variable « pièce capturée » n'est conservée. *)
open Endgames

type material = (color * piece) list
type position = { material : material; placement : int list; turn : color; en_passant : int option }
type value = Win | Lose | Draw | Unknown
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
    entrelacés, puis les deux copies de chaque bit. Quatre bits supplémentaires
    d'éligibilité EP sont utilisés seulement si chaque couleur a un pion.
    Pour C68, [2 * (6 * max_pieces + 4) <= 256] est nécessaire. Les cases peuvent
    décrire un sous-plateau fermé pour les tests ; les rangées restent celles
    de l'échiquier 8 × 8. *)
module type Config = sig val max_pieces : int val squares : Square.t list end
module Variables (C : Config) : Robdds.Intf.IndexedVariable with type t = int * int
module Make (B : Robdds.Intf.S with type var = int * int) (C : Config) : sig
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
  module Solver : module type of Endgames.Retrograde(B)
  type table = { material : material; states : (module Assignment); report : Solver.report }
  val values : table -> color -> B.t classification

  (** Résout d'abord récursivement toutes les dépendances, puis ce matériel.
      Les tables complètes sont mises en cache dans l'instance du foncteur. *)
  val solve : ?on_material:(table -> unit) -> material -> table

  (** Ajoute les cinq matériels blancs de base (KR, KQ, KN, KB, KP), puis
      traite la fermeture des racines par rang croissant. KP vient après ses
      quatre espaces de promotion. *)
  val solve_family : ?on_material:(table -> unit) -> material list -> table list

  (** Résout toutes les combinaisons obtenues par captures/promotions à partir
      des effectifs blancs demandés, ainsi que les cinq matériels de base. *)
  val solve_counts : ?on_material:(table -> unit) -> ?bishops:int -> ?knights:int ->
    ?rooks:int -> ?queens:int -> ?pawns:int -> unit -> table list

  val solve_up_to : ?on_material:(table -> unit) -> ?colors:color list ->
    max_pieces:int -> unit -> table list

  val lookup : material -> table option
  val is_valid : position -> bool
  val outcome : table -> position -> value
  val successors : position -> position list

  (** Destinations optimales selon W/L/D ; aucune distance au mat n'est calculée. *)
  val best_moves : table -> position -> position list
end
