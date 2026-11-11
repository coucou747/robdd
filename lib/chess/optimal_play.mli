(** Politique de jeu commune, indépendante des règles et du stockage ROBDD.
    Le résultat est relatif au joueur au trait ; la distance est en demi-coups. *)
type result = Win | Lose | Draw | Unknown
type assessment = { result : result; distance : int option; terminal : bool }

(** Préserve l'ordre des coups. Avec une distance, le gagnant comme le perdant
    sélectionne les successeurs de distance d-1 ; sans elle, seule W/L/D compte.
    Une position inconnue renvoie [None], un terminal connu [Some []]. *)
val best_moves : evaluate:('p -> assessment) -> moves:('p -> 'm list) ->
  destination:('m -> 'p) -> 'p -> 'm list option

type 'a visited

(** Variante pour une égalité personnalisée sans fonction de hachage. *)
val list_visited : equal:('p -> 'p -> bool) -> unit -> 'p visited

(** Utilise l'égalité et le hachage structurels OCaml. *)
val hashed_visited : unit -> 'p visited

(** Créer un nouveau [visited] pour chaque ligne. Le booléen signale une
    répétition ; [None] signale une position inconnue rencontrée en chemin. *)
val principal_variation : visited:'p visited -> best_moves:('p -> 'm list option) ->
  destination:('m -> 'p) -> 'p -> ('m list * bool) option
