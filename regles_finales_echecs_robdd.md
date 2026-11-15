# Catalogue de règles exactes pour la vérification symbolique des finales d’échecs

**Objet :** transformer des théorèmes classiques de finales en prédicats et relations ROBDD, vérifier leur conclusion sur des tables de finales exhaustives, puis produire des contre-exemples si une hypothèse est insuffisante.

**Périmètre :** échiquier standard 8 × 8 ; priorité aux finales `KPvK` (3 pièces), puis aux théorèmes exploitables avec au plus **4 pièces**. Les pions blancs montent vers la rangée 8. Les versions noires s'obtiennent par échange des couleurs et inversion haut/bas. Les affirmations portent sur des positions légales, avec camp au trait explicite.

**Convention :** `K` = roi, `P` = pion, `Q` = dame, `R` = tour, `B` = fou, `N` = cavalier. `KPvK` signifie roi blanc + pion blanc contre roi noir. `W_B`, `W_N`, `D` sont les ensembles de positions où les Blancs gagnent, les Noirs gagnent, et où la partie est nulle, respectivement, *indépendamment du joueur au trait*. Un théorème de gain blanc signifie `Rule ∧ Legal ⊆ W_B` ; **perdant pour les Noirs** est la même conclusion dans cette orientation.

> **État des règles :** « théorème » signifie qu'un résultat classique est attesté, pas que sa transcription booléenne ci-dessous a déjà été prouvée par `c68`. « Domaine à préciser » signifie que l'énoncé pédagogique seul n'est pas assez précis pour constituer un théorème et qu'il faudra verrouiller ses préconditions avant de revendiquer une preuve universelle.

## 1. Typologie des conclusions

| Étiquette | Sens | Vérification ROBDD |
|---|---|---|
| **GAGNANT** | Le camp nommé force le gain | `Rule ∧ Legal ∧ ¬Win(camp) = 0` |
| **PERDANT** | Le camp nommé perd sous jeu parfait | `Rule ∧ Legal ∧ ¬Win(adversaire) = 0` |
| **NUL** | Aucun camp ne peut forcer le gain | `Rule ∧ Legal ∧ ¬Draw = 0` |
| **AMÉLIORATION** | Un coup prescrit préserve le gain, optimise le DTM, sauve la nulle ou retarde le mat, selon une propriété explicitement choisie | Inclusion d'une relation `RuleMove(x,y)` dans une relation d'amélioration, ou existence d'au moins un bon successeur |

Pour les règles d'amélioration, distinguer systématiquement **tous les coups prescrits sont bons** (`∀y`) et **au moins un coup prescrit est bon depuis chaque position** (`∃y`). Une « règle de méthode » ne doit pas être déclarée prouvée simplement parce qu'elle possède un coup utile dans quelques positions.

## 2. Catalogue principal — `KPvK` (roi + pion contre roi)

### 2.1 Règles de résultat

| ID | Nom de la règle | Plateaux / matériel | Domaine exact à encoder | Conclusion | Nature |
|---|---|---|---|---|---|
| **KPK-01** | **Carré du pion : roi hors du carré** | `KPvK`, toutes colonnes `a–h`, pion blanc rangées `2–7` | Pion pouvant avancer immédiatement sur une colonne libre, sans obstacle du roi blanc ; calcul du carré avec tempo et double pas éventuel ; roi noir incapable d'intercepter la course | **GAGNANT Blancs / PERDANT Noirs** : promotion non rattrapable | Théorème sous conditions de course libre |
| **KPK-02** | **Carré du pion : trait au défenseur** | Idem | Même situation que KPK-01, mais Noirs au trait ; vérifier s'ils peuvent **entrer dans le carré dès leur prochain coup** | **GAGNANT Blancs** si même cette avance défensive ne permet pas le rattrapage | Théorème sous conditions de course libre |
| **KPK-03** | **Cases clés, pion non-tour peu avancé** | `KPvK`, pion blanc `b–g`, rangées `2–4` | Roi blanc sur une case clé effective, pion non immédiatement prenable ; voir les exceptions de la rangée 2 | **GAGNANT Blancs** | Théorème avec précondition de sécurité ; détail des cases ci-dessous |
| **KPK-04** | **Cases clés, pion non-tour avancé** | `KPvK`, pion blanc `b–g`, rangées `5–7` | Roi blanc sur une case clé effective, pion en sécurité ; traitement spécifique des positions de pat des pions `b/g` | **GAGNANT Blancs** | Théorème avec exceptions explicites |
| **KPK-05** | **Roi devant le pion à la sixième rangée** | `KPvK`, pion blanc `c–f` sur rangée 5 | Roi blanc juste devant le pion sur la rangée 6, position légale, pion préservé ; camps au trait séparés | **GAGNANT Blancs**, quel que soit le trait | Cas classique sûr à généraliser après contrôle |
| **KPK-06** | **Opposition directe dans la configuration classique** | `KPvK`, par exemple `K_B=e5`, `P_B=e4`, `K_N=e7` | Rois en opposition sur une colonne, pion derrière le roi attaquant, géométrie et rangée fixées ; ne pas étendre arbitrairement à tous les pions | **Noirs au trait : GAGNANT Blancs** ; **Blancs au trait : NUL** | Théorème illustré par une famille précise de configurations |
| **KPK-07** | **Pion-tour : roi défenseur au coin de promotion** | `KPvK`, pion `a` ou `h` | Pion blanc pas encore promu, roi noir sur `a8` pour pion `a` ou `h8` pour pion `h`, position légale | **NUL** | Théorème de forteresse défensive |
| **KPK-08** | **Cases clés du pion-tour avancé** | `KPvK`, pion `a/h`, essentiellement rangées `5–7` | Pour pion blanc `a` : roi blanc `b7` ou `b8`, pion conservé, sans contre-jeu immédiat du roi noir ; symétrique pour `h` | **GAGNANT Blancs** sous les hypothèses précisées | Théorème spécialisé ; ne pas employer les cases clés ordinaires |
| **KPK-09** | **La réciproque du carré n'est pas une règle de nulle** | `KPvK`, toutes colonnes | Roi noir dans le carré **mais** roi blanc susceptible d'escorter le pion | **AUCUNE conclusion WDL universelle** | Garde-fou formel : contre-exemples attendus pour `dans_carre ⇒ NUL` |
| **KPK-10** | **L'opposition seule ne suffit pas** | `KPvK`, toutes colonnes | Deux rois en opposition directe, sans autre restriction | **AUCUNE conclusion WDL universelle** | Garde-fou : vérifier les préconditions de KPK-06 plutôt que `opposition ⇒ gain` |

**Précisions nécessaires à l'implémentation :**

- **Carré du pion (KPK-01/02)** : utiliser la distance de Chebyshev, le trait, et le double pas lorsque le pion n'a pas bougé. Le « carré » exprime la possibilité de rattrapage d'un pion courant **sans aide ni obstacle** ; le roi blanc peut changer le résultat. Ce théorème **n'exclut pas les pions `a/h`**. Les prédicats `corridor_libre`, `promotion_sure` et `interception_impossible` doivent être fixés explicitement ; ne pas assimiler aveuglément `distance(roi_noir, case_promotion)` à la capture du pion sur son trajet.
- **Cases clés (KPK-03/04)** : présentation classique pour un pion `e4` : `d6/e6/f6` ; pour `e5` : `d6/e6/f6/d7/e7/f7`. Les règles usuelles de la rangée 2 comportent des subtilités liées au double pas. Pour un pion `b` sur la sixième, certaines cases à droite de sa colonne ne garantissent pas le gain lorsque le défenseur est déjà pat ; le symétrique vaut pour `g`. Il est incorrect de coder les cases clés sans le test `pawn_safe` et les exclusions de pat.
- **Roi en sixième (KPK-05)** : le choix `c–f` laisse volontairement les pions-cavaliers `b/g` hors du premier théorème pour isoler leurs exceptions. Après preuve, étendre le domaine par essais et contre-exemples.
- **Opposition (KPK-06)** : les deux côtés du trait doivent être testés sur **le même placement de pièces**. Exemple de FEN : `8/4k3/8/4K3/4P3/8/8/8 w - - 0 1` (nulle), et la même position avec `b` (gain blanc). L'extension par translation n'est pas automatique lorsque le bord de l'échiquier intervient.
- **Pion-tour (KPK-07/08)** : le roi défenseur occupant le coin est un invariant de nulle plus robuste que les slogans vagues « le pion-tour est nul » ou « le roi défenseur peut atteindre le coin ». Ces derniers nécessitent une analyse de l'accès et du trait.

### 2.2 Règles de stratégie à prouver, pas de simples slogans

Ces règles utilisent les théorèmes de résultat comme *objectifs intermédiaires*. Leur conclusion est **AMÉLIORATION**, au sens formalisé dans la colonne centrale.

| ID | Stratégie | Plateaux | Propriété vérifiable | Statut |
|---|---|---|---|---|
| **KPK-M01** | **Course du pion hors du carré** | `KPvK` dans le domaine de KPK-01 | Depuis chaque position où l'attaquant est au trait, il **existe** un coup de pion légal qui maintient le gain et conserve la condition « course non rattrapable » jusqu'à promotion | Stratégie constructive à certifier |
| **KPK-M02** | **Atteindre une case clé** | `KPvK`, pion `b–g` en sécurité | Si un coup légal du roi atteint une case clé effective sans perdre le pion, alors le successeur est dans `W_B` | Conséquence du théorème des cases clés |
| **KPK-M03** | **Répondre à l'opposition** | `KPvK`, sous-domaine de KPK-06 | Si les Noirs sont au trait dans la position gagnante, **toutes** leurs réponses doivent laisser aux Blancs au moins une continuation gagnante ; possibilité de tester l'accès ultérieur à une case clé | Stratégie défensive/attaquante issue du minimax |
| **KPK-M04** | **Tenir le coin du pion-tour** | `KPvK`, domaine KPK-07 | Depuis toute position nulle du domaine où le défenseur doit jouer, il existe un coup légal conservant `D` (s'il ne s'agit pas déjà d'un pat) | Certificat de défense par invariant |
| **KPK-M05** | **Ne pas confondre coup gagnant et coup DTM-optimal** | Toute finale gagnante de 3 ou 4 pièces | Distinguer `Win(y)` et `DTM(y) = DTM(x)-1` ; mesurer les coups qui préservent le gain mais ne sont pas optimaux en DTM | Théorème de classification des coups / vérification de méthode |

> `KPK-M01` demande une formulation précise de la course : « pousser systématiquement le pion » n'est pas une stratégie gagnante universelle hors du domaine de la règle du carré. `KPK-M02` n'affirme pas que la case clé sera toujours atteignable depuis n'importe quelle position.

## 3. Catalogue complémentaire — finales jusqu'à quatre pièces

Ce tableau rassemble des **résultats exacts connus**, utiles pour généraliser le vérificateur. Il ne faut pas les confondre avec les recommandations heuristiques « centraliser le roi », « pousser le roi au bord », etc.

| ID | Règle | Matériel / type de plateau | Conditions | Caractéristique | Vérification proposée |
|---|---|---|---|---|---|
| **MIN-01** | Roi et fou seul ne peuvent pas mater un roi nu | `KBvK` | Aucun autre matériel | **NUL** ; position morte | `Legal ⊆ D` et, si désiré, absence de toute position mate atteignable |
| **MIN-02** | Roi et cavalier seul ne peuvent pas mater un roi nu | `KNvK` | Aucun autre matériel | **NUL** ; position morte | Même preuve |
| **MIN-03** | Deux fous **du même camp et de la même couleur de cases** n'ont pas la force de mat contre un roi nu | `KBBvK` | Les deux fous opèrent sur la même couleur de cases ; pas d'autres pièces | **NUL** ; position morte | `SameColorBishops ∧ Legal ⊆ D` |
| **BKP-01** | **Mauvais fou + pion-tour**, roi défenseur sur le coin | `KBPvK` | Pion blanc `a`/`h`, fou blanc ne contrôlant pas la case de promotion, roi noir sur cette case | **NUL** | Inclusion dans `D` ; invariant « coin non expulsable » |
| **KQK-01** | Borne du mat dame + roi contre roi | `KQvK` | Positions **déjà gagnantes**, sans règle des 50 coups | **GAGNANT** ; DTM maximal classique **10 coups du gagnant** | `W_B ⊆ DTM_≤20_plis` et `DTM_max = 20_plis`, sous convention DTM à confirmer |
| **KRK-01** | Borne du mat tour + roi contre roi | `KRvK` | Positions gagnantes, pas de règle des 50 coups | **GAGNANT** ; **16 coups** | Borne DTM et existence du maximum |
| **KBBK-01** | Borne du mat avec deux fous de couleurs opposées | `KBBvK` | Positions gagnantes, fous sur couleurs différentes | **GAGNANT** ; **19 coups** | Borne DTM et existence du maximum |
| **KBNK-01** | Borne du mat fou + cavalier | `KBNvK` | Positions gagnantes, pas de règle des 50 coups | **GAGNANT** ; **33 coups** | Borne DTM **66 demi-coups** et témoin du maximum |
| **KRRK-01** | Borne du mat avec deux tours | `KRRvK` | Positions gagnantes | **GAGNANT** ; **7 coups** | Même méthode |
| **KQKR-01** | Borne maximale de victoire dame contre tour | `KQvKR` | Positions gagnantes, sous conventions classiques de tablebase | **GAGNANT** ; mat en **35 coups** au plus | Vérifier la table DTM complète et les transitions après captures |
| **KQKB-01** | Borne maximale dame contre fou | `KQvKB` | Positions gagnantes | **GAGNANT** ; **17 coups** | Idem |
| **KQKN-01** | Borne maximale dame contre cavalier | `KQvKN` | Positions gagnantes | **GAGNANT** ; **21 coups** | Idem |
| **KRKN-01** | Borne maximale tour contre cavalier | `KRvKN` | Positions gagnantes (la finale n'est **pas** universellement gagnante) | **GAGNANT** ; maximum publié **40 coups** | Idem, n'affirmer le résultat que sur `W_B` |
| **KRKB-01** | Borne maximale tour contre fou | `KRvKB` | Positions gagnantes (la finale n'est **pas** universellement gagnante) | **GAGNANT** ; maximum publié **29 coups** | Idem |

**Attention aux bornes DTM.** Les sources présentent souvent le « mat en N coups » comme un nombre de *coups du camp gagnant*, tandis que ton solveur peut compter les **demi-coups** et peut commencer à une position où l'un ou l'autre camp a le trait. Un `DTM_max = 2N` n'est une équivalence correcte que si les conventions d'indexation le permettent. Toujours contrôler la définition de la couche de mat initiale, du joueur au trait et des positions atteignant effectivement le maximum.

### Méthodes exactes transversales pour les tables DTM

| ID | Plateaux | Caractéristique | Propriété |
|---|---|---|---|
| **DTM-01** | Toutes finales avec DTM fini, camp **gagnant** au trait | **AMÉLIORATION / gain** | Au moins un coup légal optimal conduit à une position de DTM inférieur d'un demi-coup ; aucun coup ne peut garantir une distance plus faible que l'optimum minimax |
| **DTM-02** | Toutes finales avec DTM fini, camp **perdant** au trait | **DÉFENSE / retardement** | Au moins une réponse légale atteint le plus grand DTM parmi les réponses et retarde ainsi le mat autant que possible |
| **WDL-01** | Toutes finales gagnantes, camp gagnant au trait | **GAGNANT / maintien** | Il existe au moins un coup légal qui conserve la victoire du même camp |
| **WDL-02** | Toutes finales nulles, défenseur au trait | **NUL / défense** | Il existe au moins un coup légal qui conserve la nulle (sauf position déjà terminale) |

Les règles `DTM-*` et `WDL-*` sont des **invariants mathématiques du minimax et de la table**, plutôt que des techniques pédagogiques nommées. Elles servent de spécifications de référence pour évaluer un algorithme de progression ou de défense.

## 4. Spécification pour la preuve ROBDD

### 4.1 Prédicats

Pour chaque règle, construire :

- `Legal(x)` : configurations réalisables et légales, trait compris ;
- `Domain_R(x)` : hypothèses exactes de la règle (matériel, colonnes/rangées, sécurité du pion, couleur du fou, etc.) ;
- `T(x,y)` : transitions légales ;
- `T_R(x,y)` : coups prescrits par la règle, avec `T_R ⊆ T` vérifié ;
- `WinWhite(x)`, `WinBlack(x)`, `Draw(x)` : résultat WDL indépendant du joueur au trait ;
- `MateIn[d](x)` : couches DTM avec convention de mesure fixée.

Pour les énoncés de résultat :

```text
BadWin  = Legal ∧ Domain_R ∧ ¬WinWhite
BadDraw = Legal ∧ Domain_R ∧ ¬Draw

Théorème vrai ⇔ Bad = false
Contre-exemple = sat_one(Bad)
```

Pour une stratégie dont les coups prescrits doivent **tous** préserver le gain :

```text
BadMoves(x,y) = Domain_R(x) ∧ T_R(x,y) ∧ ¬WinWhite(y)
Correct ⇔ BadMoves = false
```

Pour une stratégie qui doit fournir **au moins un** coup préservant le gain dans toute position concernée :

```text
BadPositions(x) = Domain_R(x) ∧ ¬ ∃y [T_R(x,y) ∧ WinWhite(y)]
Correct ⇔ BadPositions = false
```

Pour les règles de défense, remplacer `WinWhite` par `Draw` (sauver la nulle) ou par la propriété de **DTM maximal** (retarder le mat), suivant le contrat. Les propriétés de transition doivent identifier le **même camp gagnant** avant et après le coup ; ne pas confondre `won/lost` relatifs au trait avec un WDL absolu.

### 4.2 Un résultat à exporter par règle

```yaml
id: KPK-07
material: KPvK
board: 8x8
pawn_color: white
applies_when:
  pawn_file: [a, h]
  defender_king: promotion_square
  legal_position: true
outcome: DRAW
proof_kind: inclusion
proof_goal: "Legal ∧ Domain ⊆ Draw"
verification_status: not_run
counterexample_fen: null
```

Champs recommandés : `id`, `nom`, `material`, `domain`, `side_to_move`, `outcome`, `proof_kind`, `verified`, `number_of_positions`, `counterexample_fen`, `counterexample_move`, `dtm_before`, `dtm_after`.

### 4.3 Portée et limites de la certification

1. **Matériel et transitions entre finales :** capture et promotion nécessitent des tables dépendantes correctement chaînées. Une promotion vers `KQvK`, par exemple, doit être classée par sa propre table.
2. **Règle des 50 coups :** les bornes DTM et les gains WDL présentés ici supposent un modèle sans compteur des 50 coups, sauf indication contraire. Un certificat avec cette règle doit intégrer l'historique approprié ou le DTZ.
3. **États illégaux :** toujours intersecter avec `Legal`, notamment pour éviter les deux rois adjacents, le mauvais joueur au trait et les configurations de pat non prises en compte.
4. **Contre-exemples :** un contre-exemple indique soit une règle réellement fausse, soit une hypothèse oubliée, soit une divergence de conventions WDL/DTM ou un défaut du solveur ; il faut distinguer ces possibilités.
5. **Preuve formelle autonome :** une inclusion calculée à l'aide de la table est un certificat *relatif à cette table*. Pour indépendance vis-à-vis du générateur, ajouter une vérification séparée de la table ou produire des invariants/stratégies témoins contrôlables par un petit vérificateur.

## 5. Ordre de réalisation conseillé pour `c68`

| Priorité | Règles | Motif |
|---|---|---|
| 1 | KPK-07, MIN-01, MIN-02, BKP-01 | Conclusions de nulle faciles à formuler en invariants |
| 2 | KPK-01/02, KPK-03/04, KPK-08 | Théorèmes paramétriques géométriques ; contre-exemples utiles pour préciser les hypothèses |
| 3 | KPK-06 | Test explicite du trait, du zugzwang et de la géométrie |
| 4 | KPK-M01 à M05 | Vérification de stratégies et de transitions |
| 5 | Bornes DTM (KQK, KRK, KBBK, KBNK, etc.) | Tests quantitatifs du calcul rétrograde |

## 6. Sources

- [Chess Programming Wiki — Rule of the Square](https://www.chessprogramming.org/Rule_of_the_Square) — définition du carré, distance de Chebyshev et rôle du trait.
- [F. K. Jensen — Key Squares](https://www.fkj.dk/chess/endings/documents_eng/pawn_endings/kp_k/kp_k_002.html) — étude détaillée des cases clés, pion-tour, rangée 2, sécurité du pion et exceptions liées au pat.
- [Kapilash Chess Academy — King and Pawn against King](https://kapilashchess.in/academy/endgame/endgame-essentials/king-and-pawn-vs-king/) — opposition, sixième rangée, carré, défense des pions-tours.
- [Joe Hurd — Chess Endgames](https://www.gilith.com/chess/endgames/) — bornes DTM publiées pour les finales sans pions ; liens vers travaux de vérification formelle.
- [Chess Stack Exchange — Two bishops of the same colour](https://chess.stackexchange.com/questions/42486/checkmate-with-two-bishops-of-same-colour) — justification de l’impossibilité de mater un roi nu avec deux fous de même couleur.
- [Joe Hurd — Formal Verification of Chess Endgame Databases](https://www.gilith.com/papers/chess.pdf) — architecture des certificats et preuves formelles sur les tables de finales.

**Aucune preuve n'est affirmée comme exécutée ici.** Ce fichier est un cahier de théorèmes et de tests, prêt à être traduit en ROBDD et validé sur les tables `c68`.
