(** [col_tables=true] keeps one transition ROBDD per column and player.
    Images and preimages quantify each partition before merging their results.
    Without partitioning, the transition list contains exactly one ROBDD. *)
module Make_with_symbolic_method (Encoding:Encoding.S) (B : Robdds.Intf.S with type var = Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int val col_tables:bool val symbolic_method:string end) : sig
  type layer = B.t list * B.t * B.t * B.t * B.t
  type perft_layer = { ply : int; positions : int; nodes : int; expansion_seconds : float }
  type perft_report = { setup_seconds : float; expansion_seconds : float; layers : perft_layer list }
  type primitive_stat = { primitive : string; calls : int64; seconds : float }
  type profile_phase = { phase : string; wall_seconds : float; primitives : primitive_stat list }
  type profile_report = { phases : profile_phase list }
  type canonical_stats={relation_seconds:float;raw_transition_seconds:float;transition_seconds:float;
                        expansion_seconds:float;canonical_domain_positions:int;canonical_domain_nodes:int;group_size:int}

  (** [won gravity width height aligned] calcule les positions accessibles et
      leur classement. La recherche part du plateau vide, avec le premier
      joueur aux traits. Le résultat contient une fonction d'affichage, les
      variables du plateau, les couches dans l'ordre inverse de leur découverte
      (du pli le plus profond au pli 0) et les ensembles classés par négamax.
      Chaque couche est (liste de transitions à jouer depuis ce pli, positions non
      terminales, victoires du joueur qui vient de jouer, victoires de son
      adversaire, nulles). Les trois ensembles terminaux sont ceux découverts
      à ce pli ; les positions non terminales sont classées par négamax.
      Les trois ensembles finaux sont relatifs au premier joueur : victoire
      du premier joueur, victoire du second, puis nul. La
      dernière couche de la liste décrit le pli 0, le plateau vide. *)
  val benchmark : ?on_phase:(profile_phase -> unit) -> bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t) * profile_report

  val won : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t)

  (** [perft gravity width height aligned] explore les positions accessibles
      avec ce ROBDD sans exécuter le négamax. Les positions identiques à un
      même pli sont fusionnées par le ROBDD : [positions] compte donc des
      plateaux distincts, pas des séquences de coups. Les durées mesurent la
      génération des transitions, par pli, séparément de la construction du
      modèle de jeu. *)
  val won_with_stats : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t) * canonical_stats option
  val perft : bool -> int -> int -> int -> perft_report

  (** [profile gravity width height aligned] exécute le solveur complet et
      sépare construction, exploration avant négamax et négamax. Pour chaque
      phase, le temps mural total est donné avec les durées inclusives mesurées
      dans les primitives du backend C68. *)
  val profile : bool -> int -> int -> int -> profile_report
end

(** [col_tables=true] keeps one transition ROBDD per column and player.
    Images and preimages quantify each partition before merging their results.
    Without partitioning, the transition list contains exactly one ROBDD. *)
module Make_with_transition_tables (Encoding:Encoding.S) (B : Robdds.Intf.S with type var = Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int val col_tables:bool end) : sig
  type layer = B.t list * B.t * B.t * B.t * B.t
  type perft_layer = { ply : int; positions : int; nodes : int; expansion_seconds : float }
  type perft_report = { setup_seconds : float; expansion_seconds : float; layers : perft_layer list }
  type primitive_stat = { primitive : string; calls : int64; seconds : float }
  type profile_phase = { phase : string; wall_seconds : float; primitives : primitive_stat list }
  type profile_report = { phases : profile_phase list }
  type canonical_stats={relation_seconds:float;raw_transition_seconds:float;transition_seconds:float;
                        expansion_seconds:float;canonical_domain_positions:int;canonical_domain_nodes:int;group_size:int}

  (** [won gravity width height aligned] calcule les positions accessibles et
      leur classement. La recherche part du plateau vide, avec le premier
      joueur aux traits. Le résultat contient une fonction d'affichage, les
      variables du plateau, les couches dans l'ordre inverse de leur découverte
      (du pli le plus profond au pli 0) et les ensembles classés par négamax.
      Chaque couche est (liste de transitions à jouer depuis ce pli, positions non
      terminales, victoires du joueur qui vient de jouer, victoires de son
      adversaire, nulles). Les trois ensembles terminaux sont ceux découverts
      à ce pli ; les positions non terminales sont classées par négamax.
      Les trois ensembles finaux sont relatifs au premier joueur : victoire
      du premier joueur, victoire du second, puis nul. La
      dernière couche de la liste décrit le pli 0, le plateau vide. *)
  val won : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t)

  (** [perft gravity width height aligned] explore les positions accessibles
      avec ce ROBDD sans exécuter le négamax. Les positions identiques à un
      même pli sont fusionnées par le ROBDD : [positions] compte donc des
      plateaux distincts, pas des séquences de coups. Les durées mesurent la
      génération des transitions, par pli, séparément de la construction du
      modèle de jeu. *)
  val won_with_stats : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t) * canonical_stats option
  val perft : bool -> int -> int -> int -> perft_report

  (** [profile gravity width height aligned] exécute le solveur complet et
      sépare construction, exploration avant négamax et négamax. Pour chaque
      phase, le temps mural total est donné avec les durées inclusives mesurées
      dans les primitives du backend C68. *)
  val profile : bool -> int -> int -> int -> profile_report
end


module Make_with_encoding (Encoding:Encoding.S) (B : Robdds.Intf.S with type var = Case.t)
  (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) : sig
  type layer = B.t * B.t * B.t * B.t * B.t
  type perft_layer = { ply : int; positions : int; nodes : int; expansion_seconds : float }
  type perft_report = { setup_seconds : float; expansion_seconds : float; layers : perft_layer list }
  type primitive_stat = { primitive : string; calls : int64; seconds : float }
  type profile_phase = { phase : string; wall_seconds : float; primitives : primitive_stat list }
  type profile_report = { phases : profile_phase list }
  type canonical_stats={relation_seconds:float;raw_transition_seconds:float;transition_seconds:float;
                        expansion_seconds:float;canonical_domain_positions:int;canonical_domain_nodes:int;group_size:int}

  (** [won gravity width height aligned] calcule les positions accessibles et
      leur classement. La recherche part du plateau vide, avec le premier
      joueur aux traits. Le résultat contient une fonction d'affichage, les
      variables du plateau, les couches dans l'ordre inverse de leur découverte
      (du pli le plus profond au pli 0) et les ensembles classés par négamax.
      Chaque couche est (transition à jouer depuis ce pli, positions non
      terminales, victoires du joueur qui vient de jouer, victoires de son
      adversaire, nulles). Les trois ensembles terminaux sont ceux découverts
      à ce pli ; les positions non terminales sont classées par négamax.
      Les trois ensembles finaux sont relatifs au premier joueur : victoire
      du premier joueur, victoire du second, puis nul. La
      dernière couche de la liste décrit le pli 0, le plateau vide. *)
  val won : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t)

  (** [perft gravity width height aligned] explore les positions accessibles
      avec ce ROBDD sans exécuter le négamax. Les positions identiques à un
      même pli sont fusionnées par le ROBDD : [positions] compte donc des
      plateaux distincts, pas des séquences de coups. Les durées mesurent la
      génération des transitions, par pli, séparément de la construction du
      modèle de jeu. *)
  val won_with_stats : bool -> int -> int -> int ->
    (B.t -> unit) * Case.t list * layer list * (B.t * B.t * B.t) * canonical_stats option
  val perft : bool -> int -> int -> int -> perft_report

  (** [profile gravity width height aligned] exécute le solveur complet et
      sépare construction, exploration avant négamax et négamax. Pour chaque
      phase, le temps mural total est donné avec les durées inclusives mesurées
      dans les primitives du backend C68. *)
  val profile : bool -> int -> int -> int -> profile_report
end

module Make_with_options (B:Robdds.Intf.S with type var=Case.t)
 (O:sig val strategy:Robdds.Quotient.strategy val copies:int end) :
 module type of Make_with_encoding(Encoding.Classic)(B)(O)

module Make(B:Robdds.Intf.S with type var=Case.t) : module type of Make_with_options(B)(struct
  let strategy=Canonical.default_strategy let copies=Robdds.Quotient.copies strategy end)
