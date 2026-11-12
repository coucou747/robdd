# Résolution symbolique des finales d'échecs par modules ROBDD

## 1. Objectif et périmètre

Calculer, pour chaque configuration matérielle contenant au plus `N` pièces (rois compris), les ensembles de positions **gagnantes**, **perdantes** et **nulles**, du point de vue du joueur au trait, à l'aide de ROBDD.

Hypothèses :

- Règles de déplacement, échec, mat, pat, promotion et prise en passant prises en compte.
- **Règle des 50/75 coups et répétitions historiques ignorées**. Les cycles sans gain forcé seront des nulles théoriques.
- Les positions mortes sont nulles ; un détecteur exact peut être ajouté ultérieurement. Les cas simples (rois seuls, etc.) peuvent être initialisés directement.
- Chaque module représente un **matériel fixé**, y compris la couleur et le type de chaque pièce ; les coordonnées et le trait varient.
- Le résultat est une **résolution forte** : toutes les positions légales du domaine, pas seulement celles atteignables depuis une position initiale.

## 2. Modules matériels et graphe de dépendances

Un module `E_m` est identifié par un multiensemble de pièces, avec deux rois obligatoires. Exemple : `KQkR` (roi et dame blancs, roi et tour noirs). Deux tours blanches sont indistinguables : il faut éliminer les permutations redondantes de pièces identiques.

Un module contient :

- `V_m(X)` : positions légales du module ;
- `Mate_m(X)` : échec et mat du joueur au trait ;
- `Stalemate_m(X)` : pat ;
- `Dead_m(X)` : positions mortes, si détectées ;
- `W_m(X), L_m(X), D_m(X)` : valeurs finales, du point de vue du joueur au trait ;
- des relations de transition `T_{m,n}(X,Y)` vers lui-même ou vers d'autres modules.

On sépare :

1. **Transitions internes** `T_{m,m}` : mouvements ne modifiant pas le matériel, notamment déplacements ordinaires de pions.
2. **Transitions externes** `T_{m,n}` : captures et promotions, y compris promotion avec capture.

Une capture diminue le nombre de pièces ; une promotion sans capture conserve ce nombre mais diminue le nombre de pions. Par conséquent, l'ordre lexicographique

`rang(m) = (nombre_de_pièces(m), nombre_de_pions(m))`

est **strictement décroissant** sur toute transition externe. Le graphe des modules, en excluant les boucles internes, est donc acyclique. Résoudre les modules par rang croissant (dépendances inférieures d'abord).

Les promotions peuvent conduire à quatre modules distincts (`Q`, `R`, `B`, `N`). Une capture du dernier pion ou de la dernière pièce d'une couleur n'élimine jamais les rois : capturer un roi est illégal.

## 3. Encodage des positions

Pour `k` pièces, codage simple : six bits par case (`0..63`) et un bit de trait, soit `6k + 1` variables. Le matériel est fixé dans l'identifiant du module, pas dans le ROBDD.

### Pièces identiques

Les pièces de même type et de même couleur sont interchangeables. Fixer un ordre canonique, par exemple `case(tour_1) < case(tour_2)`, et appliquer ce même ordre aux positions résultantes des coups. Sinon, une même position physique apparaît plusieurs fois, et les transitions peuvent manquer des positions canoniques.

### Positions légales

Construire `V_m(X)` avec les contraintes :

- toutes les cases occupées sont distinctes ;
- les rois ne sont pas adjacents ;
- aucun pion sur la première ou huitième rangée ;
- le roi du camp **qui vient de jouer** n'est pas en échec (une position légale ne peut pas laisser ce roi attaqué) ;
- les autres contraintes d'atteignabilité nécessaires au domaine choisi.

Le roi au trait peut être en échec. Les positions non atteignables mais localement cohérentes peuvent être exclues ou conservées selon la définition retenue ; l'important est que les transitions restent fermées sur `V`.

**État supplémentaire obligatoire selon le matériel :**

- **Prise en passant** : l'éligibilité ne se déduit pas toujours des seules coordonnées et du trait. Ajouter un état `ep` (par exemple aucune case ou fichier admissible) pour les modules avec pions ; l'état doit être cohérent avec le dernier double pas et doit disparaître après un coup qui n'en crée pas un nouveau.
- **Roque** : si l'on inclut des positions où le roque est encore possible, ajouter les droits de roque pertinents (jusqu'à quatre bits). On peut aussi définir explicitement une famille de finales *sans droits de roque*, ce qui simplifie le calcul, mais ne couvre pas toutes les positions légales du matériel considéré.

Le simple total `6k+1` n'est donc exact que pour un domaine où ces droits sont absents ou encodés séparément.

## 4. Relations ROBDD de transition

Pour chaque arc `m -> n`, définir :

`T_{m,n}(X,Y) = V_m(X) ∧ LegalMove_{m,n}(X,Y) ∧ V_n(Y)`

avec `X` l'état avant le coup et `Y` l'état après le coup, y compris inversion du trait, droits de roque et prise en passant.

Construire `LegalMove` comme une disjonction de relations spécialisées :

- mouvement d'une pièce vers une case compatible avec sa géométrie ;
- absence d'obstacle pour les pièces glissantes ;
- déplacement ou capture de pion, double pas, prise en passant ;
- roque si les droits existent ;
- promotion en dame, tour, fou ou cavalier ;
- capture éventuelle d'une pièce adverse ;
- immobilité des pièces non déplacées, sous réserve de la renumérotation canonique des pièces identiques ;
- interdiction de laisser son roi en échec.

Ne jamais générer un coup qui capture un roi.

### Préimage symbolique

Pour un ensemble de destinations `S_n(Y)` :

`Pre_{m,n}(S_n)(X) = ∃Y. (T_{m,n}(X,Y) ∧ S_n(Y))`

Le résultat est un ROBDD sur les variables de `E_m`.

Pour éviter de matérialiser des relations volumineuses, implémenter si nécessaire `relprod(T,S)` : conjonction + quantification existentielle anticipée. Une opération `rename(X -> Y)` permet de placer le ROBDD de destination dans l'espace des variables `Y` avant la conjonction.

**Attention à l'ordre des variables :** une relation d'égalité entre coordonnées source/destination peut exploser si tous les bits `X` précèdent tous les bits `Y`. Tester l'entrelacement `x0,y0,x1,y1,...` et mesurer le nombre de nœuds intermédiaires.

## 5. Valeurs et opérateurs par module

La valeur est toujours relative **au joueur au trait** :

- `W` : le joueur au trait peut forcer le gain ;
- `L` : le joueur au trait perd malgré un jeu optimal ;
- `D` : aucun joueur ne peut forcer le gain.

Pour un module `m`, définir les préimages sur **tous** les arcs sortants :

`Pre_m(S) = OR_{n : m -> n} Pre_{m,n}(S_n)`

Pour les valeurs adverses, une transition inverse le trait ; atteindre `L_n` donne un gain à la source, et atteindre `W_n` donne une perte si **tous** les coups mènent à `W`.

Les modules de rang inférieur sont déjà résolus. Les valeurs du module courant sont calculées par point fixe.

### États terminaux

- `L0 = Mate_m` ;
- `D0 = Stalemate_m ∪ Dead_m` ;
- `W0 = ∅` (un état terminal où le joueur au trait a déjà gagné n'est normalement pas représenté : le mat est une défaite du joueur au trait).

Les trois ensembles doivent être disjoints et inclus dans `V_m`.

### Équations du point fixe

Noter :

- `EWin = OR_{n != m} Pre_{m,n}(L_n)` : au moins un coup externe gagne ;
- `EBad = OR_{n != m} Pre_{m,n}(V_n \ W_n)` : au moins un coup externe ne conduit **pas** à un gain adverse ;
- `IWin(L) = Pre_{m,m}(L)` ;
- `IBad(W) = Pre_{m,m}(V_m \ W)` ;
- `HasMove = Pre_{m,m}(V_m) ∪ OR_{n != m} Pre_{m,n}(V_n)` ;
- `Active = V_m \ (Mate_m ∪ Stalemate_m ∪ Dead_m)`.

Alors, en initialisant `W = ∅`, `L = Mate_m`, et en répétant jusqu'à stabilisation :

```
newW = W ∪ (Active ∩ (EWin ∪ IWin(L)))
newL = L ∪ (Active ∩ HasMove ∩ ¬EBad ∩ ¬IBad(W))
W = newW
L = newL
```

Les compléments doivent être **relatifs aux domaines légaux**. En particulier, `IBad(W)` teste l'existence d'un coup interne menant vers un état légal qui n'est pas encore connu gagnant. `EBad` fait la même chose pour les arcs externes.

On peut utiliser les valeurs de l'itération précédente pour les deux mises à jour (Jacobi), ou une mise à jour monotone contrôlée. Les ensembles croissent et, sur un espace fini, le point fixe converge.

Finalement :

`D_m = V_m \ (W_m ∪ L_m)`

Vérifier `W_m ∩ L_m = ∅` et que les états terminaux n'ont pas été réétiquetés.

**Important :** le complément contient les positions nulles théoriques, notamment celles appartenant à des cycles où chaque camp peut éviter de perdre. Ce n'est pas une détection historique de triple répétition.

## 6. Ordonnancement global

```text
modules = enumerate_materials(max_pieces=N)
modules = sort_by_rank_ascending(modules)

for m in modules:
    m.valid = build_valid_positions(m)
    m.mate = build_checkmate(m)
    m.stalemate = build_stalemate(m)
    m.dead = build_dead_positions(m)  # éventuellement partiel

    build_internal_transition(m)
    build_external_transitions_to_already_solved_modules(m)

    # Préimages externes constantes pour ce module
    external_winning = FALSE
    external_not_losing = FALSE
    external_has_move = FALSE
    for (m, n, T) in external_transitions(m):
        external_winning |= preimage(T, n.lose)
        external_not_losing |= preimage(T, n.valid & ~n.win)
        external_has_move |= preimage(T, n.valid)

    has_move = preimage(T_internal, m.valid) | external_has_move
    active = m.valid & ~(m.mate | m.stalemate | m.dead)
    W = FALSE
    L = m.mate

    repeat:
        oldW, oldL = W, L
        W = oldW | (active & (external_winning |
                              preimage(T_internal, oldL)))
        L = oldL | (active & has_move &
                    ~external_not_losing &
                    ~preimage(T_internal, m.valid & ~oldW))
    until W == oldW && L == oldL

    m.win = W
    m.lose = L
    m.draw = m.valid & ~(W | L)
    persist(m.win, m.lose, m.draw)
    release_temporary_transitions_if_possible(m)
```

**Note de correction importante :** les modules contenant uniquement deux rois n'ont aucun mat possible ; ils sont nuls. Plus généralement, les modules ne doivent être traités qu'une fois leurs dépendances externes résolues. Les modules de même rang ne possèdent pas d'arcs externes entre eux selon l'ordre défini.

## 7. Structure C indicative

```c
typedef struct endgame endgame_t;

typedef struct {
    endgame_t *destination;
    robdd_t relation_xy;
} endgame_arc_t;

struct endgame {
    material_t material;
    robdd_t valid;
    robdd_t mate;
    robdd_t stalemate;
    robdd_t dead;
    robdd_t win;
    robdd_t lose;
    robdd_t draw;
    robdd_t internal_xy;
    endgame_arc_t *external;
    size_t nexternal;
};
```

Dans une implémentation performante, `relation_xy` peut être remplacée par un générateur d'opérateur `preimage` spécialisé. Les modules peuvent partager un même gestionnaire ROBDD et une unique table de nœuds canoniques, à condition de définir un schéma global cohérent de variables.

## 8. Invariants et tests

1. **Canonicalisation :** deux représentations d'une même position physique (permutation de pièces identiques) donnent la même affectation canonique.
2. **Validité :** `T_{m,n}(X,Y) => V_m(X) ∧ V_n(Y)`.
3. **Fidélité des coups :** pour des positions échantillonnées, comparer les successeurs ROBDD à un générateur de coups légal indépendant.
4. **Terminaison :** `Mate`, `Stalemate` et `Dead` sont disjoints ; `Mate` et `Stalemate` ont zéro coup légal.
5. **Partition :** `W ∩ L = W ∩ D = L ∩ D = ∅` et `W ∪ L ∪ D = V`.
6. **Équations :** toute position gagnante non terminale a un successeur perdant ; toute position perdante non terminale n'a que des successeurs gagnants ; toute position nulle non terminale a au moins un successeur nul et aucun successeur perdant.
7. **Petits modules :** `KvK` entièrement nul ; `KQvK` et `KRvK` comparés à des tables de finales de référence ; `K PvK` vérifié avec promotions et pat.
8. **Mesures :** nombre de nœuds vivants, pics intermédiaires, temps de `relprod`, itérations du point fixe, cardinalités exactes (comptage non signé / grands entiers).

## 9. Difficultés structurelles à anticiper

- **Légalité rétrograde :** certaines positions localement cohérentes ne sont pas atteignables dans une partie réelle. Définir précisément le domaine visé.
- **En passant et roque :** droits historiques indispensables pour représenter toutes les positions possibles ; ils ne peuvent pas être inférés de la seule disposition des pièces.
- **Pièces identiques :** la renumérotation après déplacement/capture doit être cohérente dans les deux espaces.
- **Mouvement de pion :** c'est une transition interne au module tant qu'il n'y a ni capture ni promotion.
- **Promotion :** peut créer un deuxième exemplaire d'une pièce déjà présente ; canonicaliser le module destination.
- **Rois et pat :** ne pas assimiler absence de coups à une perte sans tester l'échec.
- **Évaluation des nulles :** les états `D` ne sont pas des échecs de convergence ; ils sont le complément après convergence du plus petit point fixe des gains et pertes.
- **Performance :** ne pas assimiler nombre de variables à complexité ROBDD ; mesurer ordre des variables, partage des nœuds et taille des relations.

## 10. Plan d'implémentation

1. Implémenter `KvK` avec `V`, `Mate`, `Stalemate`, `W/L/D` et tests de partition.
2. Implémenter `KQvK`, puis `KRvK`, avec transitions internes et point fixe.
3. Ajouter les captures entre modules (`KQvKR -> KQvK`, etc.).
4. Ajouter les pions, les mouvements de pion internes et les promotions externes (`KPvK -> KQvK/KRvK/KBvK/KNvK`).
5. Ajouter la prise en passant et, si nécessaire, les droits de roque.
6. Étendre à `N` pièces, en mesurant séparément le coût de construction des transitions et le coût des itérations.

Le cœur de l'architecture est la composition de deux opérations :

`Pre_{m,n}(S) = ∃Y (T_{m,n}(X,Y) ∧ S(Y))`

et

`(W_m, L_m) = μ F_m(W_m,L_m ; résultats des modules descendants)`.

Le graphe de dépendances inter-modules est acyclique ; les cycles du jeu sont traités exclusivement par les points fixes locaux.
