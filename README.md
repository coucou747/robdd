# ROBDD et puissance 4

Démonstration de divers optimisations sur les ROBDD, ainsi que de leur utilité pour savoir qui gagne au puissance 4.

On peut utiliser un arbre binaire pour représenter un plateau de jeu qui respecte certaines propriétés : on met un certain nombre de variables booléennes pour représenter le tableau, et l'arbre de décision binaire permet de dire si la propriété est respectée.
à partir de ça, on encode des propriétés : le premier joueur gagne, le second joueur gagne, la partie est terminée et c'est match nul.
Mais on peut aussi encoder la propriété d'une transition : avec les variables qui représentent deux plateaux, on peut encoder ce qu'est un mouvement valide.

Ainsi on peut partir des positions finales, puis appliquer la transition pour savoir quels plateaux peuvent mener à une position finale donnée : quels plateaux permettent de gagner en 1 coup, perdre en 1 coup ou faire null en 1 coup. En effectuant en boucle cette opération, on peut calculer ce qui permet de gagner et perdre en X coups, jusqu'à ne plus avoir de plateaux à manipuler.

En effectuant des && avec le plateau de départ, on peut déterminer si le premier joueur a une solution gagnante, ou si c'est le second joueur, ou si le jeu est équilibré.


Le projet est organisé en bibliothèques OCaml construites avec Dune :

- `lib/robdd/intf.mli` définit les interfaces des variables et des ROBDD.
- `lib/robdd/plain.ml` implémente les ROBDD à deux terminaux ;
  `complemented.ml` utilise des liens complémentés ; `table.ml` ajoute une
  représentation par table de vérité `int64` pour les fonctions d'au plus six
  variables et utilise des graphes pour les autres.
- `lib/connect4/case.ml` définit les variables d'un plateau ;
  `solver.ml` fournit un foncteur paramétré par une implémentation ROBDD.
- `test/` contient des foncteurs de test appliqués aux implémentations OCaml
  et C, ainsi que des tests du calcul des plateaux avec et sans gravité. Le
  foncteur `test_chess.ml` vérifie les problèmes des n tours et des n reines
  sur des échiquiers de taille 0 à 6, avec un oracle indépendant.
- `bin/main.ml` instancie le solveur et affiche les résultats.

Construire et tester :

```sh
dune build
dune runtest
```

Exécuter par exemple un petit plateau :

```sh
dune exec bin/main.exe -- --width 2 --height 2 --align 2 --implementation table
```

Comparer les implémentations sur un plateau 4 × 3 avec gravité (C65 est
exclue) :

```sh
FOURINAROW_BENCH=1 dune build @benchmark-connect4 --force
```

Le benchmark lance `bin/main.exe` une fois par implémentation dans un processus
isolé et enregistre temps, pic RSS, appels OCaml↔C et gagnant dans
`bench/connect4.json`, avec le graphique correspondant dans `bench/connect4.svg`.

![Benchmark Puissance 4x4x3](bench/connect4.svg)

Un second benchmark plus long utilise un plateau 5 × 4, un alignement de 4,
une limite de 10 minutes par exécution et une limite d'espace virtuel de 10 Gio.
Il compare les trois implémentations OCaml, C simple, C68 et C68 avec le pool
`NOMALLOC` :

```sh
FOURINAROW_BENCH=1 dune build @benchmark-connect4-serious --force
```

Ses mesures sont enregistrées dans `bench/connect4_serious.json` et son SVG
dans `bench/connect4_serious.svg`.

![Benchmark Puissance 4 5 × 4 : C68 avec et sans pool NOMALLOC](bench/connect4_serious.svg)

Sur cette mesure unique, le pool réduit le pic RSS de C68 de 483,3 à 412,7 Mio,
avec le même nombre d'appels C (14 984). Le temps reste similaire : 131,94 s
contre 131,08 s ; le gain observé porte donc surtout sur la mémoire.

Pour mesurer séparément l'exploration avant négamax, le mode perft de C68 donne
le nombre de positions distinctes et le temps de génération à chaque pli :

```sh
dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity --implementation c68 --perft --c-stats
```

Ce perft fusionne les transpositions dans le ROBDD ; il compte des plateaux
distincts par pli, pas les séquences de coups.

Pour chronométrer aussi le négamax et chaque primitive appelée dans C68 :

```sh
dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity --implementation c68 --profile-c68 --c-stats
```

Le cache AND est maintenant conservé pendant chaque opération native
`remove_variables`, puis nettoyé à sa fin. Cela permet aux OR internes de
réutiliser les résultats du cache et évite un balayage complet de ses
compartiments après chaque AND. Sur une mesure du plateau 5 × 4, le nombre de
nettoyages est passé d'environ 890 000 à 4 927 sur l'ensemble du solveur, et le
temps total mesuré dans `and_remove_caches` de 21,6 s à 7,0 s. Pendant le
négamax, `remove_variables` est passé de 48,2 s à 28,9 s ; le temps mural du
négamax était de 119,5 s puis 101,3 s. Ces durées proviennent de deux
exécutions distinctes et varient d'un run à l'autre ; elles montrent surtout
l'effet du changement de portée du cache, pas un benchmark contrôlé.

Le profil distingue aussi `and_internal_inclusive`, `and_internal_exclusive`
et `findInCacheAnd`. La durée inclusive additionne chaque appel récursif et
peut donc dépasser le temps mural. La durée exclusive retire les appels
`and_` imbriqués et les recherches de cache directes ; `findInCacheAnd` est
affiché séparément. Sur des profils instrumentés 5 × 4, le négamax a compté
37,2 millions d'appels récursifs à `and_` en C et 38,9 millions d'appels à
`op` en OCaml. Le cache C a reçu 19,8 millions de recherches, avec 132,6
millions de sondes au total (6,7 en moyenne), une chaîne maximale observée de
29 et 15,8 millions d'échecs. Ces mesures ne montrent pas de longues chaînes
catastrophiques pour `LENCACHEAND=10000`, mais le coût des recherches reste
notable : 16,3 s mesurées dans `findInCacheAnd` pendant le négamax. Le temps
exclusif de `and_` est de 46,1 s. Ces minutages par appel ajoutent du coût au
benchmark ; ils servent à localiser le travail, pas à comparer les temps
muraux.

Le parcours `remove_variables` OCaml utilise maintenant un seul cache pour
tous les OR de quantification d'un appel, comme le cache AND partagé pendant
le parcours natif C68. Avant ce changement, le négamax créait 2 079 236 tables
de hachage pour ces OR, pour environ 19,1 s de créations mesurées. Avec le
cache partagé, le profil OCaml mesure 14,8 s dans `remove_variables` au lieu de
34,3 s, et 61,3 s pour tout le négamax au lieu de 79,6 s. Le profil compte aussi
33,7 millions d'appels récursifs à `op` contre 38,9 millions auparavant.

Sur une exécution normale du solveur complet 5 × 4, la version OCaml à liens
complémentés a pris 73,3 s et atteint 1 757 104 Kio de RSS; C68 a pris 113,0 s
et atteint 419 600 Kio. Les deux annoncent une victoire forcée du premier
joueur depuis le plateau vide. Ce sont des échantillons uniques, comparés aux
exécutions précédentes plutôt qu'une série contrôlée; les durées profilées
incluent le coût des compteurs et ne sont pas directement comparables aux
durées normales.

Les options `--width`, `--height`, `--align`, `--gravity` et
`--implementation` permettent de choisir le plateau et la représentation
(`plain`, `complemented`, `table` ou les variantes C ci-dessous). Par défaut, le programme calcule le
plateau 4 × 4 sans gravité comme la version d'origine. Le coût en temps et en
mémoire augmente rapidement avec les dimensions.

## Implémentations C

Chaque fichier C possède un foncteur qui satisfait la même interface OCaml :

| Fichier | Foncteur | Option de l'exécutable |
| --- | --- | --- |
| `robdd.c` | `Robdds.C_simple.Make` | `c` |
| `robdd_64.c` | `Robdds.C64.Make` | `c64` |
| `robdd_65.c` | `Robdds.C65.Make` | `c65` |
| `robdd_66.c` | `Robdds.C66.Make` | `c66` |
| `robdd_67.c` | `Robdds.C67.Make` | `c67` |
| `robdd_68.c` | `Robdds.C68.Make` | `c68` |
| `robdd_68.c` avec `NOMALLOC` | `Robdds.C68_noalloc.Make` | `c68-noalloc` |

`robdd.c`, auparavant inachevé, est maintenant une implémentation binaire à
comptage de références et table unique. Les autres versions conservent leur
stockage hybride, avec des tables de vérité pour les six indices inférieurs.

Les foncteurs C prennent une `Robdds.Intf.IndexedVariable` : chaque variable
fournit un indice C stable, unique et compatible avec l'ordre des variables.
Les indices diminuent en descendant dans le graphe. Les opérations `ET`, `OU`
et `NON` utilisent directement ces indices et sont exécutées côté C, sans
reconstruire leurs opérandes. L'adaptateur conserve une correspondance entre
indices et variables OCaml pour les opérations telles que `fetch` et `iter`.

`Chess.Square.Indexed` et `Connect4.Case.Indexed` créent une numérotation dense
pour un échiquier ou un plateau de dimensions fixées. Pour un type de variable
personnalisé, son module doit fournir `index` et respecter les contraintes
décrites dans `lib/robdd/intf.mli`. Un renommage qui change les indices des
variables présentes reconstruit le graphe ; un renommage sans effet le réutilise.
Le comptage et l'itération restent également côté OCaml.

Chaque valeur native est détenue par un bloc personnalisé OCaml. Son finaliseur
relâche une référence C ; les branches empruntées sont retenues avant d'être
exposées à OCaml. Un verrou protège les caches et compteurs globaux des versions
C, y compris pendant les finalisations et les accès depuis plusieurs domaines.
Les tests incluent des collections forcées, la libération des poignées et des
appels concurrents ; ils nécessitent OCaml 5 pour les domaines.

## Benchmarks : huit tours, reines et cavaliers

![Temps et pic de mémoire résidente pour les huit tours](bench/rooks.svg)

![Temps et pic de mémoire résidente pour les huit reines](bench/queens.svg)

![Temps et pic de mémoire résidente pour les huit cavaliers](bench/knights.svg)

Ces graphiques sont des instantanés obtenus sur la machine et à la date indiquées
dans les données détaillées : [tours](bench/rooks.json), [reines](bench/queens.json)
et [cavaliers](bench/knights.json). Sur un échiquier 8 × 8, chaque version
construit le même ROBDD à partir du modèle partagé avec les tests, puis compte
les placements de huit pièces qui ne s'attaquent pas. Les résultats attendus
sont respectivement **40 320**, **92** et **379 978 716** ; un autre résultat
est signalé comme une erreur. Le temps indiqué est
le temps mural d'un processus, lancement compris. Chaque version est exécutée
séquentiellement, une seule fois, avec une limite de 60 secondes et de 2 Gio
d'espace d'adressage virtuel ; une barre hachurée indique un dépassement de
temps, une barre orange une mémoire insuffisante et une barre rouge une autre
erreur. Pour une exécution interrompue, le temps affiché est celui écoulé avant
l'arrêt ; ce n'est pas un temps de résolution.
La version C65 est exclue de ces benchmarks : elle dépasse la limite de
60 secondes sur les trois problèmes.

La mémoire indiquée est le **pic de mémoire résidente (RSS)** du processus de
calcul, mesuré par le système avec `wait4`, en Mio. Elle comprend les pages
résidentes du runtime OCaml et des allocations C, ainsi que celles des
bibliothèques chargées ; elle ne comprend pas la mémoire virtuelle non
résidente. Cette mesure ne repose pas sur les statistiques du ramasse-miettes
OCaml. Chaque version est mesurée dans un nouveau processus ; un superviseur
léger évite d'inclure le pic mémoire du programme Python qui dessine le
graphique. Pour une exécution interrompue, la valeur marquée d'un astérisque
est le pic observé jusqu'à l'arrêt. La limite de 2 Gio porte sur l'espace
d'adressage virtuel, et non sur le RSS.
Le troisième panneau compte les appels des stubs OCaml vers C, relevés par
`C_stats` dans le processus mesuré. La lecture du compteur et les callbacks de
hachage, comparaison et finalisation sont exclus ; les trois implémentations
OCaml affichent zéro. Un astérisque indique un compte partiel relevé après la
construction, lorsque le processus est ensuite interrompu pendant le comptage ;
« n.d. » indique une interruption avant la lecture du compteur.
Il s'agit d'une comparaison indicative : une mesure unique, la charge de la
machine et l'ordre des variables influencent les résultats.

Pour régénérer le graphique et le fichier JSON sous Linux ou macOS :

```sh
FOURINAROW_BENCH=1 dune build @benchmark-chess --force
```

La variable `FOURINAROW_BENCH` active cette règle coûteuse, qui reste ainsi
inactive pendant une compilation ou des tests ordinaires. Dune copie les deux
résultats SVG et JSON dans `bench/`. Les alias `@benchmark-rooks`,
`@benchmark-queens` et `@benchmark-knights` permettent aussi de mesurer un seul
problème. Les benchmarks sont exécutés séquentiellement pour éviter qu'ils se
perturbent. Le script de tracé n'utilise que la bibliothèque standard de Python 3.

Pour régénérer tous les benchmarks — Puissance 4 standard et sérieux, huit
tours, huit reines et huit cavaliers — en une seule commande :

```sh
FOURINAROW_BENCH=1 dune build \
  @benchmark-connect4 @benchmark-connect4-serious @benchmark-chess --force
```

Les trois lignes OCaml correspondent à trois façons de stocker un ROBDD :

- **Graphe classique** (`plain`) : chaque nœud teste une variable et pointe vers
  deux branches, avec deux terminaux distincts pour vrai et faux. Les nœuds
  identiques sont partagés ; pour nier une fonction, cette version parcourt le
  graphe et construit son complément.
- **Liens complémentés** (`complemented`) : un indicateur sur une référence
  signifie que la fonction pointée est inversée. Une fonction et sa négation
  peuvent ainsi partager le même graphe, et nier une fonction consiste à changer
  cet indicateur. Les nœuds et les opérations récursives sont mémorisés.
- **Tables 64 bits** (`table`) : une fonction qui dépend d'au plus six variables
  peut être stockée directement comme une table de vérité dans un entier 64 bits.
  Certaines opérations deviennent alors des opérations sur les bits. Si la
  fonction entière dépend de plus de six variables, cette implémentation utilise
  le graphe à liens complémentés ; elle ne remplace pas automatiquement les
  feuilles de ce grand graphe par des tables.

Ces trois lignes exécutent le même problème. Les temps incluent toutes les
opérations nécessaires à la construction et au comptage ; ils ne mesurent pas
isolément une seule optimisation. Les valeurs peuvent varier d'un essai à l'autre.

Les versions C utilisent d'autres représentations :

- **c** stocke des nœuds binaires partagés par une table unique et libérés par
  comptage de références. **c65** utilise des feuilles en tables de vérité
  allouées et partage les nœuds binaires par une table unique. **c66** stocke
  les tables directement dans la valeur ROBDD et utilise en plus un cache
  temporaire pour `NAND`. **c67** ajoute des liens complémentés ; **c68**
  normalise davantage leur représentation. **c64** est une autre variante avec
  liens complémentés, dont les nœuds forment directement les chaînes de sa
  table de hachage. **c68-noalloc** utilise le même algorithme que **c68**, mais
  réutilise les nœuds binaires libérés via une réserve `NOMALLOC` par blocs de
  100 000. Le benchmark Puissance 4 compare ces deux modes côte à côte.

C68 conserve les tables de vérité en ligne. Une valeur `robdd_i` fait donc
toujours 16 octets ; ses tags sont regroupés dans un octet. L'en-tête compact
ramène chaque nœud binaire `robdd_s` de 48 à 40 octets en encodant l'indice sur
8 bits et le compteur de références sur 24 bits. C68 et C68-noalloc acceptent
donc des indices de variable de 0 à 255 ; un dépassement du compteur de
références est traité comme une erreur fatale plutôt que de boucler.

Sur le benchmark 5 × 4, le pic RSS C68 est passé de 494 960 Kio à 418 744 Kio
(−15,4 %). Le temps mesuré dans deux essais isolés était de 110,0 s puis 114,2 s ;
cette différence ne permet pas de conclure à une régression de temps.

Les hachages des variantes C mélangent séparément les composantes des clés :
une branche nulle ou deux opérandes identiques ne regroupent ainsi plus
systématiquement les recherches dans un même compartiment. La table des nœuds
de `66` utilise 100 003 compartiments. Le cache de nœuds de `65` partage les
résultats construits, mais ne mémorise pas les appels récursifs à `NAND`.

C68 et C68-noalloc utilisent désormais khash 0.2.8 et un cache AND persistant
à deux générations adaptatives. `ROBDD_C68_MEMORY_LIMIT` fixe leur budget
natif global (par exemple `50Go`) ; par défaut, il vaut la moitié de la mémoire
effective disponible, limite du conteneur comprise. Les diagnostics et le vidage
explicite sont exposés par `C_stats.c68_cache_stats` et `C_stats.c68_cache_clear` ;
voir les [détails de gestion mémoire et des références](lib/robdd/c/README.md) et
la [comparaison avant/après](bench/c68_comparison.md).

L'interface BDD propose aussi `and_exists vars a b`, équivalent à
`remove_variables vars (a &&& b)`. C68 et C68-noalloc fusionnent les deux
opérations dans un seul parcours ; les autres backends les enchaînent.
Les projections des finales d'échecs et les images/préimages de Puissance 4
utilisent cet opérateur. Son cache persistant possède deux générations
indépendantes du cache AND et partage son budget mémoire. Les diagnostics sont
disponibles via `C_stats.c68_and_exists_cache_stats`. Les anciens réglages
`ROBDD_C68_AND_CACHE_LIMIT` et `ROBDD_C68_ANDEXISTS_CACHE_LIMIT` sont ignorés.

`polarity_flip vars bdd` inverse simultanément la polarité de la liste de
variables, sans changer l'ordre du diagramme : `polarity_flip [x] (asserttrue x)`
donne `assertfalse x`. Les doublons sont ignorés et les variables absentes sont
sans effet. Toutes les versions utilisent un cache de parcours. C68 et
C68-noalloc disposent d'un parcours natif avec permutation des tables 64 bits et
cache persistant, partagé entre racines complémentaires. Ce cache participe au
budget mémoire global ; `c68_cache_clear` vide les trois caches natifs.

La comparaison [AndExists avant/après](bench/and_exists_comparison.md) vérifie
les mêmes classements et mesure temps et pic mémoire sur trois processus
neufs par configuration.

![AndExists avant/après](bench/and_exists_comparison.svg)

Le détail actualisé des onze matériels à trois pièces est disponible dans
[and_exists_material.json](bench/and_exists_material.json) et
[and_exists_material.svg](bench/and_exists_material.svg). Le graphique matériel
principal conserve la génération existante à quatre pièces.

Les résultats C incluent les passages par la couche OCaml, notamment la gestion
des variables. Les opérations `ET`, `OU`, `NON` et le parcours de comptage sont
calculés côté C ; OCaml prépare la liste des indices pour ce dernier.
Le benchmark mesure donc l'implémentation utilisable depuis OCaml, pas uniquement
les opérateurs C isolés. Il ne permet pas d'attribuer à lui seul un écart à une
seule optimisation.

Les implémentations ne combinent pas toutes les listes de contraintes de la
même manière : les versions OCaml classique et à liens complémentés les trient
et partagent un cache pendant la conjonction ; la version OCaml à tables et les
adaptateurs C les combinent dans l'ordre fourni. C68 et C68-noalloc partagent
leur cache AND entre opérations ; les autres backends C conservent leurs scopes
de cache historiques. L'ordre des opérations et le partage du cache peuvent fortement
modifier le coût de construction, notamment pour les cavaliers. Ces graphiques
comparent donc les implémentations complètes, pas seulement leurs représentations.

### Finale roi et tour contre roi

```sh
dune exec bin/chessSolve.exe -- --white-king e1 --black-king h8 --rook a1 --turn white
```

Les cases utilisent la notation algébrique et le trait vaut `white` ou `black`.
La tour est blanche. L'exécutable rejette les positions illégales, affiche tous
les meilleurs premiers coups et une ligne principale déterministe. Une distance
est donnée en **demi-coups** jusqu'au mat ; un nul peut mener à la capture de la
tour, au pat ou à une position répétée. Le calcul ne modélise pas les règles des
50 et 75 coups.

Le modèle spécialisé `Chess.King_rook_symbolic` reste disponible pour les
tests et les comparaisons de performances. Le CLI utilise désormais
`Chess.Material_endgames` avec C68 (voir la section CLI générique ci-dessous).
Chaque état comporte 19 bits : six par roi, six pour la tour et un bit indiquant
sa capture. Les deux joueurs ont des ensembles distincts ; le trait n'occupe
pas de bit. Le classement construit les préimages ROBDD jusqu'au point fixe :
les Blancs minimisent la distance au mat et les Noirs évitent le mat ou le
retardent. Le calcul construit la table complète au démarrage, ce qui peut
prendre plusieurs secondes. Les règles génériques des pièces se trouvent dans
`Chess.Endgames`. Le modèle roi-tour utilise directement ce foncteur pour ses
transitions, ses contrôles d'échec et l'extraction des coups ; son encodage
décrit les cases et les mises à jour des bits. Pour les modèles avec pions ou
roque, l'encodage fournit aussi les droits issus de l'historique et les mises à
jour des coups spéciaux ; le foncteur vérifie leurs conditions de jeu.

Le modèle spécialisé compte aussi les positions légales gagnantes pour
les Blancs et nulles. Les états sont comptés séparément selon le trait et les
positions où la tour est capturée sont incluses, avec sa case canonique. Un mat
déjà présent compte parmi les positions gagnantes. Les états illégaux sont exclus.

Pour mesurer uniquement la classification et le comptage, sans conserver les
couches de distance ni extraire de ligne principale :

```sh
FOURINAROW_BENCH=1 dune build @benchmark-king-rook --force
```

Le benchmark lance chaque backend dans un processus distinct, avec une limite
par défaut de 30 secondes et de 1 536 Mio d'espace mémoire virtuel. Il écrit
`bench/king_rook.json` avec la durée, le pic RSS, les comptes par trait et le
statut (notamment les dépassements de temps), ainsi que `bench/king_rook.svg`
qui compare les temps et les pics mémoire. Une mesure unique est effectuée
par backend. Les paramètres et la liste des backends sont modifiables via les options de
`python3 bench/king_rook_benchmark.py --help`. Le script prend les chemins des
exécutables construits `_build/default/bench/king_rook_worker.exe` et
`_build/default/bench/rss_monitor.exe`, puis le chemin du fichier JSON de sortie.

On peut également régénérer le graphique à partir des mesures déjà enregistrées,
sans relancer le benchmark :

```sh
python3 bench/king_rook_benchmark.py --render bench/king_rook.json bench/king_rook.svg
```

![fin de parties roi tour](bench/king_rook.svg)

Les deux finales utilisent le même foncteur `Chess.Endgames.Solver` pour les
préimages, le classement minimax, les distances et l'extraction des coups. Le
module `Game` de chaque finale fournit son encodage, ses états légaux et ses
conversions de positions et de coups. Ce solveur traite les finales où seuls
les Blancs peuvent mater ; il ne modélise pas les victoires noires.

### Finale roi, fou et cavalier contre roi

`Chess.King_bishop_knight.Make(B)` construit les relations légales avec
`Chess.Endgames.Make`. Chaque état possède 26 bits : six par roi, six pour la
case du cavalier et un pour sa capture, puis six pour la case du fou et un
pour sa capture. Le trait est représenté par deux ensembles distincts. Une
pièce capturée est représentée par `None` et une case canonique. Si le fou ou
le cavalier est pris, la position est nulle par matériel insuffisant.

`build ()` calcule le point fixe complet ; `build ~max_plies:n ()` limite le
calcul à `n` demi-coups. Dans un calcul limité, une position non encore
classée vaut `Unknown` : seuls les mats découverts et les nulles déjà prouvées
(capture ou pat) sont annoncés. `exact_mates`, `known_draws`,
`iter_positions` et `layer_counts` donnent accès aux positions déjà classées et
aux comptes par distance et par trait. `best_moves` et `principal_variation`
renvoient `None` si la position n'est pas encore classée.
`totals ~present_only:true` limite les comptes aux positions où les deux pièces
sont présentes, pour les comparer aux tables KBNK. Les règles de répétition et
des 50/75 coups restent hors modèle.

L'instantané `bench/king_bishop_knight_analysis.json` conserve les couches du
calcul C68 effectivement terminées ; son champ `complete` indique si le point
fixe a été atteint. Il ne faut pas déduire un nombre total de nulles d'un
instantané incomplet.

Les 33 couches et totaux publiés par les sources externes sont recopiés
séparément dans `bench/king_bishop_knight_reference.json` : ce fichier de
référence ne doit pas être confondu avec le résultat ROBDD.

Le calcul C68 complet a convergé. Sur la machine du benchmark (Xeon E5-2665),
une exécution a pris environ 2 h 39 min ; le graphique ci-dessous mesure
uniquement les cinq premiers demi-coups. Avec les quatre pièces présentes, le
calcul donne
les résultats ci-dessous, conformes à l'OEIS et à la table KBNK de
[xegtb](https://github.com/farshim/xegtb) :

| Trait | Positions légales | Mat forcé par les Blancs | Nulles |
| --- | ---: | ---: | ---: |
| Blancs | 10 875 504 | 10 822 184 | 53 320 |
| Noirs | 13 660 584 | 11 188 168 | 2 472 416 |

Les 33 couches blanches concordent avec l'OEIS, dont 1 840 mats en 1,
1 200 en 2 et 3 216 en 3. Le plus long est un mat en 33 coups blancs.

Les tests comparent notamment les premières couches à la séquence
[OEIS A274683](https://oeis.org/A274683) et des positions de mat en 1, 2 et 3
à l'[analyse de Leslie-Hurd](https://www.gilith.com/chess/endgames/kbn_k.html)
et à la [table de finales Lichess](https://tablebase.lichess.ovh/).
Les références concernent les positions avec fou et cavalier présents ; elles
indiquent un mat maximal en 33 coups blancs et incluent aussi des positions
nulles même lorsque les deux pièces sont encore présentes.

Pour comparer les backends sur les trois premières couches de mat (jusqu'à
5 demi-coups) et produire un JSON ainsi qu'un SVG :

```sh
FOURINAROW_BENCH=1 dune build @benchmark-king-bishop-knight --force
```
![fin de parties fou cavalier](bench/king_bishop_knight.svg)

Chaque backend est exécuté séparément, avec 45 secondes et 3 072 Mio d'espace
virtuel au maximum par défaut. Les couches terminées restent enregistrées même
si le temps est dépassé. Pour mesurer le point fixe plutôt que cette profondeur
bornée, utiliser l'option `--full` du script
`bench/king_bishop_knight_benchmark.py` ; les limites peuvent être modifiées avec
`--timeout` et `--memory-mib`. Un calcul borné ne donne pas le nombre total de
nulles. Aucun exécutable destiné à l'utilisateur n'est ajouté.

Le test exhaustif, séparé de `dune runtest` en raison de son coût, compare les
33 couches aux données OEIS, vérifie les totaux KBNK et une position nulle au
trait blanc :

```sh
dune build @test-king-bishop-knight-full
```

### Résolution entre espaces matériels

`Chess.Material_endgames` construit un espace distinct pour chaque matériel.
Il couvre deux rois et un nombre configurable de fous, cavaliers, tours, dames
et pions, blancs ou noirs. Les pièces identiques sont ordonnées par case et
renumérotées après chaque coup. Une capture retire réellement un champ de
coordonnées ; une promotion remplace le type du pion dans le matériel cible.

`Chess.Endgames.Between(B)(Source)(Target)(Updates)` applique les règles communes
à deux modules d'affectation indépendants. Il impose la légalité aux deux
extrémités et calcule les préimages en quantifiant les variables du **module
cible**. Les deux espaces peuvent avoir des nombres de variables différents.
Les règles de déplacement restent dans `Endgames.Make`.

`Endgames.Retrograde` résout les gains, pertes et nulles du point de vue du
joueur au trait, en combinant les transitions internes et les résultats déjà
résolus des arcs externes. Les captures diminuent le nombre de pièces ; les
promotions diminuent le nombre de pions à nombre de pièces constant. Cet ordre
lexicographique permet de résoudre les dépendances avant leur espace source.
Les cycles restants sont classés nuls après convergence. Les relations de
transition temporaires sont libérées après la classification du matériel.

Exemple de construction du moteur générique :

```ocaml
module Config = struct
  let max_pieces = 4 (* les deux rois sont inclus *)
  let squares = List.init 64 (fun s -> s mod 8, s / 8)
end
module V = Chess.Material_endgames.Variables(Config)
module B = Robdds.C68.Make(V)
module Finals = Chess.Material_endgames.Make(B)(Config)

(* Les cinq finales de base sont résolues, puis la fermeture des combinaisons
   demandées par captures et promotions. Les tables sont mises en cache. *)
let tables = Finals.solve_counts ~bishops:1 ~knights:1 ()
```

`solve` traite un seul matériel et ses dépendances ; `solve_family` ajoute les
cinq bases KR/KQ/KN/KB/KP, puis traite les matériels demandés par rang croissant.
KP dépend des quatre promotions : les quatre autres bases sont donc calculées
avant lui. `solve_up_to ~max_pieces:N ()` énumère tous les matériels jusqu'à N
pièces, avec les deux couleurs par défaut. Pour un matériel mixte, fournir à
`solve` une liste contenant exactement les deux rois et les autres pièces avec
leurs couleurs. `outcome`, `successors` et `best_moves` fonctionnent aussi lors
d'un changement d'espace. Par défaut le choix optimal porte sur W/L/D.
`solve ~distances:true` ajoute les distances minimax en demi-coups : le gagnant
précipite le mat, le perdant le retarde, et une capture ou promotion ajoute un
demi-coup à la distance de la table destination. Le mat vaut zéro et les nulles
n'ont pas de distance. `distance` et `principal_variation` donnent accès à ces
résultats ; les tables W/L/D déjà en cache peuvent être enrichies.

Le domaine est explicitement **sans droits de roque**. La prise en passant est
encodée par quatre bits lorsque les deux couleurs possèdent un pion ; les coups
créent, consomment ou effacent ce droit. Les règles de répétition et des 50/75
coups restent hors modèle. Les rois seuls et un unique fou ou cavalier sont
initialisés comme matériels morts ; les autres nulles proviennent du point fixe.
Le nombre de matériels et la taille des relations augmentent avec les effectifs :
`solve_counts` limite la construction à la fermeture des combinaisons demandées.

Les tests ordinaires couvrent les arcs, les quatre promotions avec et sans
capture, la prise en passant et sa sécurité, la canonicalisation et un oracle
explicite exhaustif sur 3 × 3. La vérification complète sur 8 × 8 des cinq bases,
des comptes roi-tour et des successeurs comparés au générateur existant se lance
séparément :

```sh
dune build @test-material-endgames-full --force
```

### Benchmark des tables génériques (C68)

```sh
./chesstables.sh --max-pieces 3
# Forme courte, pour toutes les finales jusqu’à quatre pièces :
./chesstables.sh 4
```

Le script compile le solveur C68 en mode release, puis génère
[bench/material.svg](bench/material.svg) et [bench/material.json](bench/material.json).
Le nombre maximal inclut les deux rois et vaut 3 par défaut : 2 produit KvK seul,
3 produit onze matériels et 4 en produit 66. Toutes les combinaisons de types
et de couleurs jusqu’à ce maximum sont incluses. C68 accepte ici jusqu’à 20
pièces sans canonisation, ou 13 avec trois copies, selon sa capacité d’indices ; le coût du calcul croît fortement avec ce
nombre. Le script n’impose pas de délai par défaut ; `--timeout 3600` permet
de le limiter à une heure. `./chesstables.sh --help` décrit les options.

![Tables génériques de finales avec C68](bench/material.svg)

L'ordre des variables est également configurable :

```sh
./chesstables.sh 3 --canonicalization none --variable-order interleaved
./chesstables.sh 3 --canonicalization none --variable-order separated
```

Sans canonisation, l'ordre entrelace déjà les deux copies : `(bit0,courant)`,
`(bit0,suivant)`, `(bit1,courant)`, `(bit1,suivant)`, etc. L'ordre `separated`
place tous les bits courants avant tous les bits suivants. La disposition des
bits et des pièces dans chaque échiquier reste identique. Le choix s'effectue
à la construction du modèle, avec
`Chess.Material_endgames.Variables_with_order` ; `compare` et les indices C
suivent la même permutation. `Variables` conserve l'ordre entrelacé par défaut.

Le benchmark comparatif utilise des processus neufs, C68, un cache de 500 000
entrées par génération et les onze matériels jusqu'à trois pièces. Il vérifie
les comptes connus et leur égalité entre les ordres ; il mesure les temps et
le pic RSS, sans profilage. Les limites par processus sont de 600 s et 8 Gio
d'espace virtuel ; les essais interrompus et leurs matériels terminés sont
conservés dans le JSON.

```sh
FOURINAROW_BENCH=1 dune build --profile release @benchmark-material-orders --force
# Un seul essai par ordre :
python3 bench/material_order_benchmark.py _build/default/bench/material_worker.exe \
  _build/default/bench/rss_monitor.exe bench/material_orders.json \
  --svg bench/material_orders.svg --reference bench/material_reference.json --samples 1
```

Sur un essai à trois pièces, l'ordre actuel termine les onze matériels en
25,1 s (196 Mio au pic). L'ordre séparé atteint la limite de 600 s avec seulement
KvK et KQvK terminés (857 Mio au pic). KQvK demande 6,11 s contre 371,65 s,
avec les mêmes comptes. Le défaut reste donc entrelacé.

![Comparaison des ordres des variables C68](bench/material_orders.svg)

Les mesures et limites sont enregistrées dans
[bench/material_orders.json](bench/material_orders.json) ; le protocole et les
résultats sont détaillés dans [bench/material_orders.md](bench/material_orders.md).

La règle Dune reste disponible (trois pièces par défaut) :

```sh
FOURINAROW_BENCH=1 CHESS_MAX_PIECES=3 dune build @benchmark-material --force
```

Le graphique affiche, pour chaque matériel, le temps propre de construction et
les nombres de positions gagnantes, perdantes et nulles pour chaque trait.
Les valeurs sont relatives au joueur au trait : une position perdante au trait
noir dans KQvK est un gain blanc. Les pièces sont présentes dans leur table ;
les rois seuls après capture sont comptés dans KvK.

Les dépendances sont déjà résolues au début de chaque mesure. Le chronométrage
inclut la construction de l'espace, des relations et du point fixe, et exclut
le comptage, enregistré séparément dans le JSON. Les tables restent en mémoire
pour les dépendances suivantes. Il s'agit d'une mesure unique par matériel,
sans répétition ni règle des 50/75 coups.

Chaque génération vérifie les partitions et la symétrie des couleurs de tous
les matériels. Pour les finales jusqu’à trois pièces, elle vérifie aussi les
comptes connus avec [material_reference.json](bench/material_reference.json). Les valeurs dame/tour
viennent du [recensement xegtb](https://github.com/farshim/xegtb). Pour le pion,
le [compte publié des bitbases KPK](https://talkchess.com/forum3/viewtopic.php?start=10&t=51847)
est donné pour les fichiers a–d, les deux traits réunis : 111 282 gains et
54 394 nulles. Le benchmark multiplie ces nombres par deux pour a–h, sans
présenter les comptes par trait comme des références externes. Les finales
fou/cavalier sont entièrement nulles ; leurs domaines légaux sont obtenus par
énumération indépendante des placements. Les couleurs sont également comparées
par symétrie.

`dune runtest` exécute le vrai programme C68 et vérifie les valeurs connues,
les partitions, les deux couleurs, le collecteur et le contenu du SVG. Cette
vérification ajoute le temps de génération des onze tables aux tests ordinaires.


Les opérations de projection des finales sont partagées dans
`Chess.Symbolic_space` : préimages, images, restriction à une position et
renommage des variables source/cible. `Chess.Binary_fields` fournit les tests
de valeur, les égalités, la comparaison et le décodage des champs, à partir de
listes de bits indépendantes de leur disposition. Les finales spécialisées et
le modèle matériel générique utilisent ces deux briques sans changer leurs
encodages respectifs.


### CLI générique et distances au mat

`chessSolve` utilise le modèle matériel générique avec C68 et les distances
activées. L'ancienne option `--rook` reste disponible ; `--queen`, `--bishop`,
`--knight` et `--pawn` désignent également des pièces blanches. Toutes sont
répétables. Les options `--white-rook`, `--black-rook`, etc. permettent de
préciser la couleur pour chacun de ces cinq types.

```sh
dune exec bin/chessSolve.exe -- --white-king c7 --black-king a8 --rook b1 --turn white
dune exec bin/chessSolve.exe -- --white-king a1 --black-king c3 --black-pawn c2 --turn black
```

Le programme affiche le camp gagnant, le nombre de demi-coups, les meilleurs
premiers coups et une ligne déterministe sous jeu optimal. La ligne traverse
les captures et promotions vers les autres tables ; seuls les changements de
pièces sont affichés. `--en-passant f6` représente un droit de prise en passant
valide pour la position saisie. Les positions restent sans droits de roque.
Les benchmarks gardent le calcul W/L/D seul, sans coût de stockage des couches.

`Chess.Optimal_play` partage la sélection des coups et le parcours des lignes
principales entre les finales spécialisées et le modèle matériel générique.
L'ordre des coups reste défini par chaque modèle. `Chess.Minimax_predecessors`
partage les prédécesseurs existentiels/universels et l'extension monotone des
ensembles entre W/L/D et les horizons de distance. Les boucles gardent leurs
critères d'arrêt respectifs : stabilisation des valeurs pour W/L/D, couverture
des positions décisives pour les distances, même après des couches vides.

### Canonisation des échiquiers et de Puissance 4

Les solveurs acceptent `--canonicalization none|transition|project|filter`
(`auto` utilise le défaut du modèle). `transition` prépare la transition entre
formes canoniques ; `project` développe les cibles, calcule leurs antécédents,
puis les recanonise avec une relation C ; `filter` garde directement les
antécédents satisfaisant `IsCanonical`. Ces projections utilisent `and_exists`.
Les modes canoniques emploient trois copies, entrelacées par défaut :
`(bit0,S1)`, `(bit0,S2)`, `(bit0,S3)`, puis le bit suivant.

```sh
dune exec bin/chessSolve.exe -- --white-king c7 --black-king a8 --rook b1 --turn white --canonicalization filter
./chesstables.sh 3 --canonicalization transition
dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity --implementation c68 --canonicalization filter
# Régénérer les deux comparaisons, trois processus neufs par configuration :
./canonical-bench.sh
```

Le module générique `Chess.Symetries.Make(B)(Encoding)` construit les symétries
sans dépendre de l'ordre des variables : D4 sans pion, identité et miroir des
colonnes avec pions. Les couleurs et le trait sont conservés, la prise en
passant est transformée et un droit de roque possible impose l'identité.
Puissance 4 avec gravité utilise le miroir horizontal ; sans gravité, le
rectangle permet quatre symétries et le carré huit.

Les résultats publics restent physiques, y compris les distances et les coups.
Le développement des orbites tient compte des stabilisateurs ; les comptes
canoniques sont consultables séparément. C68 permet jusqu'à 13 pièces avec
trois copies, contre 20 avec deux copies. `--copies 3 --canonicalization none`
sert de contrôle pour isoler le coût du placement des variables.

![Canonisation des onze finales jusqu’à trois pièces](bench/canonical-chess.svg)

![Comparaison d'ordres de variables pour les symétries d'échecs](bench/canonical-chess-orders.svg)

![Canonisation de Puissance 4 5 × 4 avec gravité](bench/canonical-connect4.svg)

Le modèle matériel utilise `transition` par défaut : sur les onze finales,
sa médiane entrelacée est de 75,8 s, contre 96,1 s pour `filter` et 127,5 s pour
`project`. La référence sans canonisation prend 7,8 s et utilise moins de
mémoire ; `--canonicalization none` permet de la conserver. Le nouvel ordre
coordonnées accélère les trois stratégies canoniques de 2 à 4,6 fois, mais
ralentit le calcul sans canonisation ; il reste donc optionnel.

Puissance 4 conserve `none` par défaut : chacune des trois variantes canoniques
atteint la limite de 600 s sur le 5 × 4, contre 18,9 s pour la référence.
Ces essais interrompus sont affichés comme tels dans le SVG. Roi-tour utilise
également `transition` après sa qualification complète. Roi-fou-cavalier garde
`none` : sa référence complète passe, mais les trois candidats canoniques
atteignent 600 s. Les détails sont dans
[canonical-specialized.json](bench/canonical-specialized.json).

Le [protocole et les relations](bench/canonical.md) détaillent les variantes,
les contrôles et la sélection des valeurs par défaut. Les données brutes sont
[canonical-chess.json](bench/canonical-chess.json) et
[canonical-connect4.json](bench/canonical-connect4.json). Le graphique
`material.svg` à quatre pièces reste conservé.
Le benchmark des ordres adaptés aux symétries est dans
[canonical-chess-orders.json](bench/canonical-chess-orders.json).

Le backend parallèle **c68mt** s'initialise par
`Robdds.C68MT.Make(Config)(Var)`, où `Config` fournit `workers` et `segments`
(4 et 256 sont les valeurs CLI par défaut). AND, multi-AND et AndExists utilisent
un pool natif, un graphe canonique partagé et des caches segmentés. Exemple :
`dune exec bin/main.exe -- --implementation c68mt --workers 4 --segments 256 --width 4 --height 3 --align 3 --gravity`.
Son budget indépendant se règle avec `ROBDD_C68MT_MEMORY_LIMIT` ; les diagnostics
et le GC explicite sont `C68MT.stats ()` et `C68MT.collect ()`.
Voir les [invariants et commandes de validation](lib/robdd/c/C68MT.md).

Il reprend la représentation et les algorithmes natifs de C68 : valeurs de
16 octets et nœuds de 40 octets sur x86-64. Les adaptations multithread portent
sur les tables partagées, la durée de vie des références, le GC et l'ordonnanceur.

### Encodages de Puissance 4

`--encoding classic|bock|bock-columns` sélectionne la représentation (`classic` par défaut).
Les règles, l'exploration, la canonisation et le négamax sont communs.
`classic` conserve deux variables par case et fonctionne avec ou sans gravité.
`bock` exige explicitement `--gravity` et utilise exactement `W(H+1)` variables
par état, sans bit global : chaque colonne non nulle porte une sentinelle à
son bit à 1 le plus haut ; les bits inférieurs donnent les couleurs des pièces
(1 pour le premier joueur, 0 pour le second). Une colonne vide a seulement
son bit du bas à 1 ; une colonne entièrement nulle est invalide.

```sh
dune exec bin/main.exe -- --encoding bock --gravity --width 5 --height 4 --align 4 --implementation c68
```

Pour `classic` et `bock`, l'ordre Morton est conservé. Les deux ou trois
copies restent entrelacées dans les trois variantes.
Les modes `--perft`, `--profile` et les stratégies `--canonicalization` restent
disponibles avec leurs restrictions de backend habituelles. La construction
symbolique ne stocke pas le plateau dans un entier machine ; les limites du
backend choisi continuent de s'appliquer.

`bock-columns` fournit la même représentation Böck sans ordre Morton : les
variables sont ordonnées par colonne, puis par hauteur du bas vers le haut,
sentinelle comprise. Les copies restent entrelacées à chaque hauteur. Cette
variante exige aussi `--gravity` et conserve exactement `W(H+1)` variables par
état. Les règles, le solveur et la canonisation restent communs.

```sh
dune exec bin/main.exe -- --encoding bock-columns --gravity --width 5 --height 4 --align 4 --implementation c68
```

`--col-tables` construit une relation de transition par colonne et par joueur.
Pour chaque image ou préimage, le solveur applique `AndExists` séparément à
chaque relation, puis fusionne les ensembles obtenus par OU. Cette partition
sert à la fois à l'exploration et au négamax, avec les trois encodages et les
stratégies de canonisation. Elle fonctionne aussi sans gravité avec `classic`.
Sans cette option, chaque joueur conserve une seule relation de transition.
Les modes `--perft` et `--profile` permettent de comparer les deux approches.

```sh
./run.sh --width 6 --height 5 --align 4 --gravity --implementation c68mt --workers 4 --encoding bock-columns --col-tables
```

La bibliothèque expose cette variante par
`Solver.Make_with_transition_tables(Encoding)(B)(Options)`, avec
`Options.col_tables`. Le premier champ de chaque couche contient la liste des
relations. Les foncteurs existants conservent leurs signatures et la relation
unique.

`count_nodes : B.t -> int` compte les nœuds de décision physiques distincts
accessibles depuis une racine. Les sous-graphes partagés et les liens
complémentés sont comptés une seule fois ; les terminaux et les feuilles en
table compacte sont exclus. `Robdds.Count_nodes.Make` fournit le parcours
générique OCaml avec cache local. C68MT utilise un parcours parallèle avec un
cache de visite propre à l'appel, libéré après jonction de toutes les tâches.

Le solveur affiche ces tailles avec les nombres de possibilités. En mode
`--col-tables`, il détaille chaque relation de colonne, sans reconstruire leur
union pour l'affichage. Les lignes « Nœuds du pli » donnent les tailles des
quatre ensembles de la couche ; en perft, la taille correspond au ROBDD
regroupant les positions accessibles du pli.

`Robdds.Monitored_robdd.Make(B)` conserve les types et opérations de `B`, et
ajoute `snapshot ()` et `reset ()`. Il mesure les appels publics (AND, OR,
AndExists, renommage, quantification, comptages, etc.) avec leurs appels et
temps muraux cumulés, y compris les appels qui lèvent une exception. Les
opérations internes de `B` ne sont pas comptées une seconde fois. La CLI
Puissance 4 utilise ce foncteur et affiche le bilan trié par temps décroissant
à la fin, pour tous les backends. Les lignes `count` et `count_nodes` incluent
le coût des diagnostics d'affichage ; le temps C68MT mesure l'attente de
l'opération entière et non la somme des temps CPU de ses workers.

Les tests dédiés comparent les plateaux décodés, les transitions, les couches
et les résultats W/D/L à un oracle explicite. Ils couvrent les sentinelles,
les diagonales, les dimensions égales à un et toutes les stratégies canoniques.
Ils corrigent aussi une inversion préexistante dans la remontée négamax des
victoires terminales intermédiaires : sur 3×2 avec gravité et alignement 3,
la position initiale est nulle.

La campagne dédiée contient six mesures 5×4 : les trois variantes avec C68
et C68MT à quatre workers.
[rapport Markdown](bench/connect4_encoding_comparison.md),
[graphique SVG](bench/connect4_encoding_comparison.svg),
[données et sorties JSON](bench/connect4_encoding_comparison.json).
Pour lancer une nouvelle campagne (cela remplace ces trois rapports) :

```sh
dune build bin/main.exe bench/rss_monitor.exe
python3 bench/connect4_encoding_benchmark.py _build/default/bin/main.exe _build/default/bench/rss_monitor.exe bench/connect4_encoding_comparison
```

### Méthodes symboliques Puissance 4

`--symbolic-method rename|swap|alternating` choisit la méthode ; `rename` reste
le défaut. `swap` remplace les transferts entre copies par une permutation des
paires adjacentes. `alternating` prépare les relations avec source et destination
échangées, puis conserve chaque pli dans la copie `pli mod 2`. Ses boucles
d'exploration et de négamax n'effectuent aucun renommage ni permutation. Les
prédicats terminaux sont construits directement pour chaque copie et les
résultats sont normalisés vers la copie 0 après le négamax.

`swap` et `alternating` nécessitent `--implementation c68mt --copies 2
--canonicalization none`. Ils acceptent `--col-tables` ; chaque partition est
quantifiée avant fusion par OU. L'inversion des relations ne change ni le
joueur ni les règles.

`--symbolic-benchmark` exécute le solveur silencieusement et émet des lignes
JSON `SYMBOLIC_PHASE` et `SYMBOLIC_RESULT`. Construction, exploration, négamax,
normalisation, validation et diagnostics sont mesurés séparément, avec appels
et temps ROBDD. Les comptages et tailles des graphes sont réservés aux diagnostics.

La campagne reproductible et ses résultats sont décrits dans
[bench/connect4_symbolic.md](bench/connect4_symbolic.md). Après compilation release
et vérification, lancer :

```sh
python3 bench/connect4_symbolic_benchmark.py \
  _build/default/bin/main.exe _build/default/bench/rss_monitor.exe \
  bench/connect4_symbolic
```

Le script réalise exactement six mesures successives, sans répétition ni
échauffement, et sauvegarde Markdown, SVG et JSON après chacune.
