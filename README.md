# ROBDD : implémentations, jeux et vérification symbolique

Ce dépôt est un banc d’expérimentation de **ROBDD** (*Reduced Ordered Binary Decision Diagrams*), écrit en OCaml et en C. Il sert à comparer des représentations, des algorithmes et des stratégies de mémoire sur des problèmes dont les résultats peuvent être vérifiés indépendamment.

Les applications suivent trois directions :

- **Connect4 / Puissance 4** : représenter les plateaux et les coups légaux, explorer les positions, puis déterminer les victoires, défaites et nulles par négamax symbolique.
- **Finales d’échecs** : construire des tables de résultats et de distances au mat, traiter les captures et promotions entre matériels, puis vérifier des règles de finales.
- **Model Checking Contest (MCC)** : appliquer les mêmes opérations à des réseaux de Petri bornés, aux propriétés d’accessibilité et aux logiques temporelles. Cette partie reste une piste expérimentale, avec des limites de capacité et des statuts explicites.

Un ROBDD représente un ensemble d’affectations booléennes. Un jeu ou un réseau de Petri devient un ensemble d’états ; une relation sur plusieurs copies des variables décrit ses transitions. Les opérations booléennes, la quantification et les points fixes permettent alors de calculer des ensembles de positions sans les stocker une par une.

Le moteur MCC intègre les réductions de variables, les mises à jour locales sans copie, chaining et la worklist de deltas. Son état, ses résultats mesurés, ses limites et les commandes à suivre sont réunis dans la [référence MCC](data_mcc/README.md) ; la [spécification des algorithmes](mcc_algorithms.md) décrit la conception technique.

## Sommaire

- [Installation, compilation et tests communs](#installation-compilation-et-tests-communs)
- [Implémentations ROBDD](#implémentations-robdd)
- [Connect4 / Puissance 4](#connect4--puissance-4)
- [Finales d’échecs](#finales-déchecs)
- [Symétries et canonisation](#symétries-et-canonisation)
- [Piste MCC : réseaux de Petri](#piste-mcc--réseaux-de-petri)
- [Organisation du dépôt et protocole de mesure](#organisation-du-dépôt-et-protocole-de-mesure)

Tous les chemins et commandes ci-dessous partent de la **racine du dépôt**. La référence MCC distingue les mesures historiques de l’état actuel du moteur.

## Installation, compilation et tests communs

L’environnement de référence est Linux, avec OCaml 5, Dune, Python 3, un compilateur C compatible GNU C11, pthreads et les bibliothèques de développement GMP et MPFR. Les versions OCaml et Dune validées sont **5.4.1** et **3.23.1**. Les dépendances OCaml directes et transitives sont figées dans [fourinarow.opam](fourinarow.opam) et [fourinarow.opam.locked](fourinarow.opam.locked), dont APRON **0.9.15** avec Polka rationnel pour les invariants MCC.

```sh
opam install . --deps-only --locked

eval "$(opam env)"
dune build @all
dune runtest
```

`dune runtest` comprend les tests des ROBDD, de Connect4, des échecs, des collecteurs de mesures et de MCC. Certains tests construisent réellement de petites tables de finales ; ce n’est donc pas une simple vérification de compilation. Les contrôles exhaustifs les plus coûteux ont des alias séparés, indiqués plus bas.

Pour préparer les programmes et le superviseur de mesures en mode release :

```sh
dune build --profile release \
  bin/main.exe bin/chessSolve.exe bin/chessrules.exe bin/mcc.exe \
  bench/rss_monitor.exe
```

Dans l’environnement de travail où Xmlm et Zarith ont été construits localement sous `/tmp/mcc-deps/lib`, leur découverte peut nécessiter :

```sh
export OCAMLPATH="/tmp/mcc-deps/lib${OCAMLPATH:+:$OCAMLPATH}"
```

Ce chemin temporaire n’est pas une dépendance portable du projet : sur une nouvelle machine, installer les paquets décrits dans le manifeste.

Les validations fonctionnelles et les limites mesurées du moteur MCC sont résumées dans la [référence MCC](data_mcc/README.md).

## Implémentations ROBDD

### Interface commune et représentations

La bibliothèque Dune `robdds`, accessible par `Robdds`, expose les mêmes opérations à travers [Intf.S](lib/robdd/intf.mli). Les solveurs sont paramétrés par cette interface : changer de backend permet de comparer les moteurs sur le même problème.

| Sélecteur CLI | Module OCaml | Représentation et choix principaux |
| --- | --- | --- |
| `plain` | `Robdds.Plain.Make` | Graphe OCaml à deux terminaux, réduction des branches égales et partage des nœuds par table faible ; mémoire gérée par le GC OCaml. |
| `complemented` | `Robdds.Complemented.Make` | Graphe OCaml avec arêtes complémentées : une polarité représente la négation sans reconstruire systématiquement le graphe. |
| `table` | `Robdds.Table.Make` | Tables de vérité `int64` pour les fonctions utilisant au plus six variables ; recours au graphe complémenté au-delà. |
| `c` | `Robdds.C_simple.Make` | ROBDD binaire natif, deux terminaux, table unique et comptage de références. Référence C simple sans feuilles de vérité compactes. |
| `c64` | `Robdds.C64.Make` | Valeurs étiquetées, feuilles `uint64_t` sur les indices 0 à 5, nœuds partagés et indicateur de négation ; caches temporaires pour AND. |
| `c65` | `Robdds.C65.Make` | Valeurs allouées contenant une union table/nœud ; NAND sert de base à NOT, AND et OR. Variante conservée pour les comparaisons historiques. |
| `c66` | `Robdds.C66.Make` | Valeurs étiquetées table/pointeur sans polarité sur les références binaires ; opérations construites autour de NAND et de caches temporaires. |
| `c67` | `Robdds.C67.Make` | Représentation hybride avec polarité sur les références binaires et AND direct à caches temporaires. |
| `c68` | `Robdds.C68.Make` | Feuilles 64 bits, arêtes complémentées, normalisation, table unique khash, caches persistants à deux générations et budget natif commun. |
| `c68-noalloc` | `Robdds.C68_noalloc.Make` | Même logique que C68 avec réserves de nœuds réutilisables (`NOMALLOC`), pour mesurer l’effet de l’allocation. |
| `c68mt` | `Robdds.C68MT.Make` | Adaptation parallèle de C68 : graphe canonique partagé, tables et caches segmentés, pool natif, réserves locales et GC global coordonné. |

Les feuilles 64 bits représentent les **64 affectations de six variables**, pas une limite générale à 64 variables. C68 conserve ses indices sur 8 bits (**256 variables**). C68MT utilise des indices sur 16 bits (**65 536 variables**, indices 0 à 65 535), avec des nœuds de 32 octets. Ces capacités incluent les copies d’états et les auxiliaires.

Les versions C historiques sont dans `lib/robdd/c/<backend>/engine.inc`, dans un dossier par backend. `common/` porte l’interface et `ocaml/` les stubs ; les adaptateurs `backend_*.c` assemblent les implémentations privées. Elles conservent des différences de représentation, de cache et de durée de vie des nœuds ; ce ne sont pas seulement des réglages d’un unique moteur.

Sur x86-64, les nœuds C68 occupent 40 octets ; C68MT les compacte à 32 octets. Les valeurs hybrides occupent 16 octets. Le détail du stockage, de l’internement, des références et de la concurrence figure dans les documents associés :

- [Adaptateurs C, caches et gestion mémoire](lib/robdd/c/README.md).
- [C68MT : invariants, ordonnanceur, GC, placement des threads et validation](lib/robdd/c/C68MT.md).
- [Conception des caches globaux segmentés](c68_caches_globaux_segmentes.md).
- [khash : intégration et licence](lib/robdd/c/KHASH.md).

### Opérations et instrumentation

L’interface fournit notamment :

- AND, OR, NOT, conjonctions et disjonctions groupées ;
- quantification existentielle et `and_exists`, fusion de AND et de la projection ;
- renommage ordonné, échange de paires adjacentes et inversion de polarités de variables ;
- `fetch`, `iter`, comptage des affectations et taille physique des graphes.

`count` conserve son contrat historique d’entier machine. **`count_exact` renvoie un entier décimal exact**, y compris au-delà de la capacité d’un `int`. `count_nodes` compte les nœuds de décision physiques distincts, sans les terminaux ni les feuilles en table compacte. Le nombre d’affectations, le nombre de nœuds et le RSS mesurent donc des choses différentes. C68MT propose aussi `count_exact_with_nodes` pour obtenir les deux comptes dans un seul parcours natif ; les résultats de mesure sont dans la [référence MCC](data_mcc/README.md).

`Robdds.Monitored_robdd.Make(B)` mesure les appels publics et leur temps mural cumulé. Les interfaces C exigent des indices stables, uniques et compatibles avec l’ordre des variables. Le renommage doit préserver l’ordre relatif des variables présentes ; les contraintes exactes sont dans [intf.mli](lib/robdd/intf.mli).

### Mémoire et parallélisme

```sh
export ROBDD_C68_MEMORY_LIMIT=2GiB
export ROBDD_C68MT_MEMORY_LIMIT=2GiB
```

Ces plafonds natifs couvrent les allocations suivies par chaque moteur ; ils ne sont **pas** des limites du RSS total du processus. Les anciens paramètres de nombre d’entrées `ROBDD_C68_AND_CACHE_LIMIT` et `ROBDD_C68_ANDEXISTS_CACHE_LIMIT`, encore cités dans certains rapports historiques, sont désormais ignorés.

C68MT est configuré une fois par processus avec `workers` et `segments`. Les CLI utilisent par défaut 4 workers et 256 segments ; le nombre de segments doit être une puissance de deux. Le moteur choisit un socket dans le masque CPU autorisé et y place ses workers. Une nouvelle configuration nécessite un nouveau processus.

### Tester les moteurs

```sh
dune exec test/test_robdd.exe
dune exec test/test_and_exists.exe
dune exec test/test_count_nodes.exe
dune exec test/test_swap_adjacent.exe
dune exec test/test_c_gc.exe
dune exec test/test_c68mt.exe
dune exec test_mcc/test_exact.exe
```

Ces tests complètent la suite générale : sémantique des opérations, canonicité, quantification, renommage, comptages, partage, collecte et concurrence. Les commandes de sondes natives avec ASan/UBSan et ThreadSanitizer sont détaillées dans les documents C liés ci-dessus.

### Benchmarks natifs et C68MT

Microbenchmark du cache AND, avec et sans réserves de nœuds :

```sh
dune build --profile release \
  bench/c68_cache_benchmark.exe bench/c68_noalloc_cache_benchmark.exe
_build/default/bench/c68_cache_benchmark.exe
_build/default/bench/c68_noalloc_cache_benchmark.exe
```

Comparaison C68 / C68MT, puis rendu des résultats :

```sh
dune build --profile release \
  bench/c68_native_reference.exe bench/c68mt_native.exe bench/rss_monitor.exe

python3 bench/c68mt_benchmark.py \
  --workers 1 2 4 8 16 --output /tmp/c68mt-native.json

python3 bench/c68mt_plot.py --kind native \
  --input /tmp/c68mt-native.json --output /tmp/c68mt-native.svg

# Charge dépassant le seuil de parallélisation AND/AndExists.
python3 bench/c68mt_benchmark.py --width 16 --depth 40 \
  --output /tmp/c68mt-above30.json

# Parcours de comptage et de renommage.
python3 bench/c68mt_benchmark.py --workloads count rename \
  --width 2048 --depth 48 --workers 1 6 16 \
  --output /tmp/c68mt-walks.json

# Lots plus larges pour le multi-AND.
python3 bench/c68mt_benchmark.py --workloads multi_and \
  --width 32 --depth 20 --operands 32 --output /tmp/c68mt-multi32.json
python3 bench/c68mt_plot.py --kind multi \
  --input /tmp/c68mt-multi32.json --output /tmp/c68mt-multi32.svg
```

Pour comparer aussi les applications :

```sh
dune build --profile release \
  bench/material_worker.exe bench/king_rook_worker.exe \
  bench/king_bishop_knight_worker.exe bin/main.exe bench/rss_monitor.exe

python3 bench/c68mt_benchmark.py \
  --workloads KQvK KRvK KBNvK connect4 --workers 4 8 16 \
  --timeout 45 --repeats 1 --output /tmp/c68mt-games.json

python3 bench/c68mt_plot.py --kind games \
  --input /tmp/c68mt-games.json --output /tmp/c68mt-games.svg
```

Le collecteur de métriques détaillées sépare les exécutions de production, les compteurs internes et les profils CPU :

```sh
python3 -B bench/c68mt_metrics.py --timeout 90 --repeats 3
python3 -B bench/c68mt_metrics.py --render-only
```

Il reconstruit ses exécutables de mesure, met à jour son document et son SVG, et conserve les données temporaires sous `/tmp`. Le rapport précise l’affinité CPU et les conditions utilisées ; le masque CPU ne réserve pas les cœurs contre d’autres processus.

Pour collecter la phase actuelle de la comparaison AndExists :

```sh
dune build --profile release \
  bench/material_worker.exe bin/main.exe bench/rss_monitor.exe
python3 bench/and_exists_benchmark.py --phase after \
  --material-worker _build/default/bench/material_worker.exe \
  --main _build/default/bin/main.exe \
  --monitor _build/default/bench/rss_monitor.exe
```

Une vraie comparaison avant/après exige de conserver les exécutables de la version précédente. La phase de référence s’appelle ainsi, en remplaçant les deux chemins par ces binaires conservés :

```sh
python3 bench/and_exists_benchmark.py --phase before \
  --material-worker /chemin/ancienne-version/material_worker.exe \
  --main /chemin/ancienne-version/main.exe \
  --monitor _build/default/bench/rss_monitor.exe
```

Relancer deux fois le même moteur ne reconstitue pas cette référence.

Rapports associés :

- [Comparaison historique C68, khash et caches](bench/c68_comparison.md).
- [Comparaison avant/après AndExists et commandes des deux phases](bench/and_exists_comparison.md).
- [Document de référence des métriques C68MT](bench/c68mt_metrics.md).

## Connect4 / Puissance 4

`bin/main.exe` résout une variante paramétrable : largeur, hauteur, longueur d’alignement et gravité optionnelle. Le solveur construit les transitions légales, explore les couches de positions accessibles depuis le plateau vide, puis remonte les résultats gagnant/perdant/nul. Les tailles de graphes et les temps des opérations ROBDD permettent de relier le résultat du jeu au coût de sa représentation.

### Exécuter le solveur

```sh
# Petit exemple rapide, sans gravité.
dune exec bin/main.exe -- \
  --width 2 --height 2 --align 2 --implementation table

# Gravité et moteur natif séquentiel.
dune exec bin/main.exe -- \
  --width 4 --height 3 --align 3 --gravity --implementation c68

# Moteur parallèle.
dune exec bin/main.exe -- \
  --width 4 --height 3 --align 3 --gravity \
  --implementation c68mt --workers 4 --segments 256

# Options disponibles.
dune exec bin/main.exe -- --help
```

`--implementation` accepte les onze sélecteurs du tableau ROBDD. Le script `run.sh` compile en release, lance le solveur et affiche temps mural et pic RSS, en excluant la compilation :

```sh
./run.sh --width 5 --height 4 --align 4 --gravity --implementation c68
```

Sans arguments, `run.sh` choisit son propre cas par défaut, plus grand ; il ne reprend pas les défauts de la CLI.

### Encodages et relations de transition

| Option | Représentation |
| --- | --- |
| `--encoding classic` | Deux variables par case ; avec ou sans gravité. |
| `--encoding bock` | Encodage Böck à sentinelle, `W(H+1)` variables par état, ordre Morton ; gravité obligatoire. |
| `--encoding bock-columns` | Même encodage Böck, variables regroupées par colonne et hauteur ; gravité obligatoire. |
| `--col-tables` | Une relation par colonne et par joueur ; les images/préimages sont calculées séparément, puis réunies par OR. |

Les copies des états sont entrelacées. Elles désignent les états source/cible d’une relation, pas les deux joueurs. Le nombre de copies compte dans la capacité du backend.

```sh
./run.sh --width 5 --height 4 --align 4 --gravity \
  --implementation c68mt --workers 4 \
  --encoding bock-columns --col-tables
```

Pour examiner les coûts avec C68 :

```sh
dune exec bin/main.exe -- --implementation c68 \
  --width 5 --height 4 --align 4 --gravity --perft --c-stats

dune exec bin/main.exe -- --implementation c68 \
  --width 5 --height 4 --align 4 --gravity --profile-c68 --c-stats
```

`--perft` explore les couches sans négamax et exige C68. `--profile` accepte C68 ou `complemented` ; `--profile-c68` en est un alias.

### Renommage, permutation et alternance

`--symbolic-method rename|swap|alternating` compare trois façons de gérer les copies des variables. `rename` est le défaut. `swap` utilise la permutation de paires adjacentes ; `alternating` garde chaque pli dans la copie produite par la transition et normalise les résultats à la fin.

`swap` et `alternating` exigent **C68MT, deux copies et aucune canonisation**, sans `--perft` ni `--profile` :

```sh
dune exec bin/main.exe -- --implementation c68mt --workers 4 \
  --width 5 --height 4 --align 4 --gravity \
  --encoding bock-columns --copies 2 --canonicalization none \
  --symbolic-method alternating --col-tables --symbolic-benchmark
```

`--symbolic-benchmark` produit des lignes JSON par phase : construction, exploration, négamax, normalisation, validation et diagnostics. Les comptages et tailles de graphes restent dans les diagnostics.

### Tests et benchmarks Connect4

```sh
dune exec test/test_solver.exe
dune exec test/test_connect4_encoding.exe
python3 test/test_connect4_encoding_cli.py _build/default/bin/main.exe
python3 test/test_symbolic_methods_cli.py _build/default/bin/main.exe

# Comparaison des backends sur 4×3, puis sur le cas 5×4 plus coûteux.
FOURINAROW_BENCH=1 dune build --profile release @benchmark-connect4 --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-connect4-serious --force

# Comparaison des encodages, avec C68 et C68MT.
dune build --profile release bin/main.exe bench/rss_monitor.exe
python3 bench/connect4_encoding_benchmark.py \
  _build/default/bin/main.exe _build/default/bench/rss_monitor.exe \
  bench/connect4_encoding_comparison

# Six configurations de méthodes symboliques, exécutées successivement.
python3 bench/connect4_symbolic_benchmark.py \
  _build/default/bin/main.exe _build/default/bench/rss_monitor.exe \
  bench/connect4_symbolic
```

Les deux scripts de comparaison remplacent les fichiers Markdown, JSON et SVG correspondant au préfixe de sortie. Les tests CLI des encodages et des méthodes symboliques font également partie de `dune runtest`.

Rapports et archives :

- [Comparaison actuelle des encodages](bench/connect4_encoding_comparison.md).
- [Profil détaillé Classic / Böck](bench/connect4_encoding_profile.md).
- [Méthodes symboliques : protocole et résultats](bench/connect4_symbolic.md).
- [Campagne des méthodes avant les unions groupées](bench/connect4_symbolic_before_multi_and/connect4_symbolic.md).
- [Archive des encodages, ordre Morton](bench/archive/connect4_encoding_morton_only/connect4_encoding_comparison.md).
- [Archive des encodages avec contention](bench/archive/connect4_encoding_contended/connect4_encoding_comparison.md).

## Finales d’échecs

La bibliothèque `chess` propose des modèles spécialisés roi-tour contre roi et roi-fou-cavalier contre roi, ainsi qu’un modèle matériel générique. Ce dernier construit les dépendances entre matériels nécessaires aux captures et promotions. Les classifications **W/D/L** sont relatives au joueur au trait ; les **DTM** donnent les distances au mat en demi-coups, avec mat à distance zéro.

La CLI générique ne modélise pas les droits de roque ni la règle des 50 coups. La prise en passant peut être fournie explicitement. Ces tables et les vérifications de règles sont donc relatives à cette sémantique, pas à une partie FIDE munie de tout son historique.

### Résoudre une position

```sh
# Roi et tour contre roi.
dune exec bin/chessSolve.exe -- \
  --white-king c7 --black-king a8 --rook b1 --turn white

# Matériel noir et choix du trait.
dune exec bin/chessSolve.exe -- \
  --white-king a1 --black-king c3 --black-bishop c2 --turn black

# Backend parallèle et canonisation explicite.
dune exec bin/chessSolve.exe -- \
  --white-king c7 --black-king a8 --rook b1 --turn white \
  --implementation c68mt --workers 4 --segments 256 \
  --canonicalization filter

dune exec bin/chessSolve.exe -- --help
```

`--rook`, `--queen`, `--bishop`, `--knight` et `--pawn` ajoutent des pièces blanches. Les formes `--white-*` et `--black-*` permettent de choisir la couleur ; ces options sont répétables. `--en-passant f6` décrit une case de prise en passant compatible avec la position et le trait.

Le programme génère les tables requises, affiche le résultat de la position, les meilleurs coups et une ligne principale. Les calculs complets peuvent être longs, même si la saisie de la position est courte.

### Tester les finales

```sh
dune exec test/test_chess.exe
dune exec test/test_king_rook.exe
dune exec test/test_king_bishop_knight.exe
dune exec test/test_material_endgames.exe
dune exec test/test_optimal_play.exe
python3 test/test_chess_solve.py _build/default/bin/chessSolve.exe

# Contrôles exhaustifs, volontairement séparés des tests ordinaires.
dune build @test-king-bishop-knight-full --force
dune build @test-material-endgames-full --force
```

Les tests ordinaires emploient notamment des espaces réduits et des oracles indépendants. Les contrôles `full` poursuivent les calculs exhaustifs et peuvent demander beaucoup plus de mémoire et de temps.

### Benchmarks de placements : tours, reines et cavaliers

Ces problèmes de contraintes comparent les moteurs sans résoudre une finale : placer des pièces qui ne s’attaquent pas sur des échiquiers de tailles croissantes.

```sh
FOURINAROW_BENCH=1 dune build --profile release @benchmark-chess --force

# Chaque famille peut aussi être relancée séparément.
FOURINAROW_BENCH=1 dune build --profile release @benchmark-rooks --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-queens --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-knights --force
```

Les sorties sont les couples JSON/SVG `bench/rooks`, `bench/queens` et `bench/knights`.

### Benchmarks des finales spécialisées et génériques

```sh
FOURINAROW_BENCH=1 dune build --profile release @benchmark-king-rook --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-king-bishop-knight --force

# Tables génériques, deux rois compris dans le nombre de pièces.
./chesstables.sh 3
./chesstables.sh 4 --timeout 3600
./chesstables.sh --help

# Même générateur via un alias Dune.
FOURINAROW_BENCH=1 CHESS_MAX_PIECES=3 \
  dune build --profile release @benchmark-material --force
```

`chesstables.sh` construit en release puis met à jour `bench/material.json` et `bench/material.svg`, avec contrôle des références connues. Il ne fixe pas de délai par défaut. `--timeout` permet de borner les essais ; un résultat interrompu ne constitue pas une table complète.

Le benchmark roi-fou-cavalier est borné à un horizon par défaut. Pour demander le point fixe complet et choisir ses limites :

```sh
dune build --profile release bench/king_bishop_knight_worker.exe bench/rss_monitor.exe
python3 bench/king_bishop_knight_benchmark.py \
  _build/default/bench/king_bishop_knight_worker.exe \
  _build/default/bench/rss_monitor.exe \
  /tmp/king-bishop-knight-full.json --svg /tmp/king-bishop-knight-full.svg \
  --full --timeout 3600 --memory-mib 8192
```

Les scripts spécialisés acceptent aussi `--backends c68 c68mt --workers 4 --segments 256`. Leurs aides précisent les limites par processus :

```sh
python3 bench/king_rook_benchmark.py --help
python3 bench/king_bishop_knight_benchmark.py --help
```

Pour redessiner les résultats sans recalculer les tables :

```sh
python3 bench/material_benchmark.py --reference bench/material_reference.json \
  --render bench/material.json /tmp/material.svg
python3 bench/king_rook_benchmark.py --render bench/king_rook.json /tmp/king-rook.svg
python3 bench/king_bishop_knight_benchmark.py \
  --render bench/king_bishop_knight.json /tmp/king-bishop-knight.svg
```

### Ordre des variables

Le générateur générique expose `interleaved`, `separated` et `coordinates`. Pour isoler l’ordre des copies sans ajouter de quotient par symétrie :

```sh
./chesstables.sh 3 --canonicalization none --variable-order interleaved
./chesstables.sh 3 --canonicalization none --variable-order separated

FOURINAROW_BENCH=1 dune build --profile release @benchmark-material-orders --force

# Variante avec un seul essai par ordre et fichiers séparés.
dune build --profile release bench/material_worker.exe bench/rss_monitor.exe
python3 bench/material_order_benchmark.py \
  _build/default/bench/material_worker.exe _build/default/bench/rss_monitor.exe \
  /tmp/material-orders.json --svg /tmp/material-orders.svg \
  --reference bench/material_reference.json --samples 1
```

Le [rapport sur les ordres des variables](bench/material_orders.md) décrit l’encodage et les conditions de la comparaison historique.

### Vérifier des règles de finales

`chessrules` vérifie les formulations du catalogue sur les ensembles calculés, dans les deux couleurs. Il écrit un rapport avec domaines, durées, statuts et témoins. Une règle peut être réfutée : le but est de vérifier sa formulation, pas de lui attribuer automatiquement un résultat favorable.

```sh
dune exec bin/chessrules.exe -- --list-rules

# Catalogue complet ; calcul potentiellement long, rapport remplacé progressivement.
dune exec bin/chessrules.exe -- --output chessrules.md

# Tests rapides et contrôle des rapports.
dune exec test/test_chessrules.exe
python3 test/test_chessrules_report.py _build/default/bin/chessrules.exe

# Validations longues explicitement demandées.
dune build @test-chessrules-backends --force
dune build @test-chessrules-full --force
```

`--rule ID` sélectionne une règle et peut être répété. Par défaut, `chessrules` utilise C68MT avec 4 workers, 256 segments et aucune canonisation (`--canonicalization none`, deux copies des variables). Les options `--implementation c68|c68mt`, `--workers`, `--segments` et `--canonicalization` permettent de choisir le moteur et d'activer explicitement une stratégie canonique. Les codes de sortie distinguent conformité au registre, violation inattendue et erreur technique ; un rapport partiel reste disponible après interruption technique.

Documentation des finales et des règles :

- [Conception de la résolution symbolique des finales](finales_echecs_robdd.md).
- [Catalogue des règles exactes et obligations de vérification](regles_finales_echecs_robdd.md).
- [Guide du programme de vérification](chessrules.README.md).
- [Rapport de règles fourni dans le dépôt](chessrules.md), dont la sélection et les paramètres sont indiqués dans le document.
- [État de l’art et bibliographie](etat_art.md).

## Symétries et canonisation

Les jeux partagent `Robdds.Quotient` et `Chess.Symetries`. Les stratégies `none`, `transition`, `project` et `filter` comparent différentes utilisations des représentants canoniques. `auto` choisit le défaut du modèle. Les stratégies canoniques emploient trois copies des variables ; sans canonisation, deux copies suffisent généralement.

Connect4 exploite notamment le miroir horizontal avec gravité. Les finales sans pions utilisent les symétries de l’échiquier ; les pions restreignent les transformations admissibles. Les résultats publics sont développés vers les positions physiques, avec prise en compte des stabilisateurs.

```sh
# Campagne regroupant les échecs, les ordres adaptés et Connect4.
./canonical-bench.sh

# Les mêmes campagnes par alias Dune.
FOURINAROW_BENCH=1 dune build --profile release @benchmark-canonical --force

# Relances individuelles.
FOURINAROW_BENCH=1 dune build --profile release @benchmark-canonical-chess --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-canonical-chess-orders --force
FOURINAROW_BENCH=1 dune build --profile release @benchmark-canonical-connect4 --force

# Qualification des modèles spécialisés, après la comparaison générique.
dune build --profile release bench/canonical_special_worker.exe bench/rss_monitor.exe
python3 bench/canonical_qualify.py

# Comparaisons exhaustives des jeux avec et sans canonisation.
dune build @test-canonical-games --force
```

Le [protocole de canonisation](bench/canonical.md) détaille les relations, la qualification et les mesures. Les sorties principales sont `bench/canonical-chess`, `bench/canonical-chess-orders` et `bench/canonical-connect4`, en JSON/SVG. La qualification spécialisée produit `bench/canonical-specialized.json`.

## Piste MCC : réseaux de Petri

`Lib_mcc` et `bin/mcc.exe` appliquent le moteur aux réseaux de Petri PNML. L’interpréteur explicite sert d’oracle ; les explorations symboliques utilisent BFS sur l’ensemble atteint, BFS sur frontière, chaining, worklist de deltas et fermetures par groupes ou niveaux, avec relations locales, partitionnées ou globales selon leur compatibilité.

Le périmètre comprend StateSpace, les blocages, les examens génériques P/T, les bornes de places, les propriétés d’accessibilité, CTL et LTL. Pour LTL, une version figée de Spot produit l’automate de Büchi et le moteur calcule le produit symboliquement par prédécesseurs sur les marquages atteignables. Pour une formule réfutée, le rapport fournit un préfixe et un cycle. Le moteur traite directement certains réseaux colorés et peut utiliser Z3 pour prouver des propriétés de cardinalité. Selon le modèle et l’examen, l’import passe aussi par une conversion intégrée, une variante P/T officielle vérifiée ou un dépliage avec correspondance d’identifiants contrôlée. [Outils externes du moteur MCC](data_mcc/README.md#outils-externes)


En mode normal, `StateSpace` fournit quatre mesures exactes : `states`,
`transitions` (tirs), `max_token_per_marking` (maximum total) et
`max_token_in_place` (maximum par place). Avec `--diagnostics true`, une
exploration complète fournit aussi les comptes d’états pour les examens de
propriétés, les blocages et les nœuds ROBDD lorsque la représentation le permet.
Les champs optionnels non calculés valent `null`, jamais un zéro implicite.
Le comptage séparé des nœuds porte `nodes_source: "count_nodes"` ; son temps
`timings.count_nodes` est distinct de `timings.count_exact`. Les sous-temps de
`counting` totalisent `count_exact`. Les réponses exactes déjà acquises restent
disponibles après interruption. Une preuve de non-bornitude rend
`state_space_finite: false` et conserve les métriques finies à `null`.

La vivacité colorée porte sur les transitions d’origine : chacune doit pouvoir
redevenir tirable depuis tout marquage atteignable, pour au moins une de ses
liaisons. Une transition sans liaison possible est non vivante ; un réseau
sans transition satisfait la conjonction vide. Les réductions doivent conserver
ces obligations originales.

Le budget mémoire utilise le RSS du processus. Un lanceur qui entre réellement
dans un cgroup dédié transmet son chemin par `MCC_MEMORY_CGROUP` ; dans ce cas
seulement, le lecteur prend aussi en compte `memory.current`. Un groupe parent
partagé n’est pas imputé au solveur. Sous `RLIMIT_AS`, un échec du chargeur à
mapper une bibliothèque est classé `OUT_OF_MEMORY` ; une bibliothèque absente
reste une erreur interne.

Le service `mcc-bench` transmet `MCC_SCRIPT_DIR` et `MCC_NATIVE_WORKER` à
chaque essai : les scripts restent accessibles après copie de l’exécutable,
et le dépliage natif utilise exactement le même binaire figé que le solveur.

Les scripts internes sont résolus dans `MCC_SCRIPT_DIR` lorsqu’il est défini,
sinon dans `../scripts` par rapport au répertoire de l’exécutable. Les ressources
sont déclarées dans Dune ; les workers peuvent être lancés hors du dépôt avec
des chemins d’entrée absolus. Le maximum total évite une addition ROBDD globale
si le marquage initial atteint la somme de bornes individuellement certifiées ;
les planchers d’encodage ne sont pas des certificats.

Avec la réduction structurelle et un encodage binaire ou one-hot, le mode `--relation local --transition-repr auto` réserve des temporaires fixes tant que le codage tient dans la capacité du backend natif (65 536 variables). Au-delà, il essaie de les partager entre les transitions. Le nombre de bits temporaires partagés correspond au plus grand ensemble de bits d’état modifiés par une transition qui nécessite une relation. L’option `--transition-repr relation` réserve une copie complète des bits d’état.

Dans ce même mode local, `--temporaries shared` utilise le partage dès qu’il économise des variables.

Une place dont aucune transition n’augmente le marquage est bornée par son stock initial. Pour chaque compteur stocké, le PGCD des variations permet de coder uniquement les valeurs qui ont le même reste que le marquage initial. Les propriétés, les traces et les diagnostics de débordement utilisent les nombres de jetons reconstruits.

Les seuils des places éliminées sont compilés comme des inégalités affines. Le calcul de leurs bits est différé jusqu’à une lecture de la valeur ou à un contrôle du domaine qui en a besoin.

Sur les modèles dont la réduction structurelle ramène le codage sous 256 variables avec des bornes garanties par les invariants, ReachabilityFireability et QuasiLiveness peuvent rendre leur verdict dès que tous les témoins sont trouvés. Le résultat indique alors `reachability_complete: false` et les compteurs d’états et de blocages valent `null`. Avec `--diagnostics true`, le solveur poursuit jusqu’au point fixe et calcule ces compteurs.

### Acquisition et exécution locale

Le corpus 2026 acquis contient **1 953 instances de 147 familles**. Les archives et XML volumineux sont conservés localement et ignorés par Git ; les manifestes, digests, fixtures et configurations sont versionnables.

```sh
dune build bin/mcc.exe

dune exec bin/mcc.exe -- fetch --edition 2026
dune exec bin/mcc.exe -- index --edition 2026
dune exec bin/mcc.exe -- list --edition 2026

dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam StateSpace --strategy bfs-frontier --workers 4 \
  --memory 16GiB --timeout 30

dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam CTLFireability --properties data_mcc/fixtures/cycle-properties.xml \
  --config data_mcc/fixtures/cycle.yaml

dune exec bin/mcc.exe -- --help
```

Le chemin positionnel est celui du modèle ; `--properties` désigne les formules. Les options explicites remplacent le YAML, puis les défauts. Par défaut, `--bound auto` utilise les bornes certifiées par place. Pour les autres places, le domaine initial couvre le marquage de départ. Avec `--auto-strat`, le moteur l’élargit si des tirs répétés depuis ce marquage atteignent une valeur supérieure. En mode manuel, activer cet amorçage avec `--seed-repeated-bounds true`. Si un tir atteint sort du domaine, le moteur agrandit géométriquement les seules places concernées et reprend l’exploration sous le même délai. `--bound N` reste un plafond uniforme strict. L’historique est enregistré dans le JSON et, sous supervision, `bound-history.json`. Les encodages sont `binary`, `one-hot` et `nupn`, ce dernier exigeant un certificat vérifié.

`--auto-strat` choisit le profil d’exploration d’après le modèle et l’examen. Combiner avec `--analyze` pour inspecter le choix avant de lancer la résolution. [Profils automatiques et critères de choix](data_mcc/README.md#quel-profil-lancer-)

Les statuts distinguent `SOLVED`, `UNSUPPORTED`, `TIMEOUT`, `OUT_OF_MEMORY`, `BOUND_EXCEEDED`, `INVALID_INPUT` et `INTERNAL_ERROR`. Le solveur calcule le nombre de variables après réduction et disposition des temporaires à chaque tentative, puis utilise C68MT jusqu’à 65 536 variables incluses et Table au-delà. `--analyze` affiche le moteur prévu. La décomposition automatique en phases monotones conserve le graphe global quand C68MT convient ; `--multispace force` permet de demander cette décomposition avec le moteur sélectionné. Table s’exécute sur un seul thread. En LTL, chaque état de l’automate a son propre ensemble de marquages dans le moteur choisi. [Choisir un profil MCC](data_mcc/README.md#quel-profil-lancer-)

### Tests, références et convertisseurs

```sh
dune runtest test_mcc

# Chemin de Spot dans l’environnement de travail.
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba
python3 test_mcc/test_converters.py

# Import de références depuis l’archive CSV officielle déjà téléchargée.
python3 scripts/mcc_reference.py \
  --instances Sudoku-PT-AN01 ShieldRVt-PT-001A Eratosthenes-PT-010 Referendum-COL-0010
```

La version et les empreintes de Spot figurent dans le [manifeste](data_mcc/converters.json). Le dépliage natif des réseaux colorés conserve les correspondances d’identifiants utilisées pour réécrire les propriétés.

Les quatre examens génériques colorés sont désormais installés : ils conservent les regroupements de places et de transitions d’origine, avec sommes de jetons et activation d’au moins une liaison. Exemple :

```sh
_build/default/bin/mcc.exe data_mcc/fixtures/colored-bindings.pnml \
  --exam Liveness --workers 1
```

La [référence MCC](data_mcc/README.md) résume les validations antérieures : 20 contrôles officiels colorés et 39 contrôles P/T, séparés des essais de sélection.

### Campagne mesurée et cgroups

Le pilote utilise un processus neuf par essai, 4 workers, un cgroup de 16 Gio, un budget natif de 12 Gio et au plus 30 secondes par essai. Le budget total par défaut est de deux heures, sans essais simultanés. La sélection concerne les seules configurations réellement exécutées dans la campagne courante ; les échecs et désaccords avec les références sont conservés. Les petits modèles comparent d’abord neuf profils couvrant les moteurs et les contrôles relationnels, puis des tours alternent modèles, examens et réglages. Le budget peut être porté à 8 h ou 12 h ; il est cumulatif par campagne. Le pilote actuel parcourt les instances P/T admissibles. Les succès cgroup déjà mesurés sont automatiquement repris entre campagnes si le binaire, les digests du modèle et des propriétés ainsi que toutes les options concordent. Les timeouts et résultats d'autres binaires sont réessayés.

Sur une machine Linux avec systemd 254 ou plus récent, ouvrir d’abord un shell délégué depuis le terminal habituel :

```sh
systemd-run --user --pty --collect \
  --property=Delegate=memory \
  --property=DelegateSubgroup=supervisor \
  /bin/bash
```

Dans ce nouveau shell, revenir à la racine du dépôt puis activer le contrôleur pour les sous-groupes du pilote :

```sh
mcc_group=$(awk -F: '$1=="0" {print $3}' /proc/self/cgroup)
export MCC_CGROUP_ROOT="/sys/fs/cgroup${mcc_group%/supervisor}"
printf '+memory\n' > "$MCC_CGROUP_ROOT/cgroup.subtree_control"
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba

# Préparer les modèles avant de lancer les mesures.
_build/default/bin/mcc.exe prepare --edition 2026 --timeout 1 \
  --report data_mcc/runs/preparation-2026-v8.json

# Nouvelle campagne : les résultats strictement identiques déjà mesurés
# avec ce binaire sont réutilisés, les autres configurations sont lancées.
_build/default/bin/mcc.exe sweep \
  --edition 2026 --budget 12h --campaign pilot-2026-v8 \
  --preparation data_mcc/runs/preparation-2026-v8.json

# Prolonger la même campagne jusqu’à huit heures cumulées, après vérification.
_build/default/bin/mcc.exe sweep \
  --edition 2026 --budget 8h --campaign pilot-2026-v7 \
  --preparation data_mcc/runs/preparation-2026-v7.json
```

Pour inspecter les prochaines tâches sans lancer d’essai :

```sh
_build/default/bin/mcc.exe sweep --edition 2026 --plan 20
```

Le plan signale `reusable_from` quand un succès cgroup identique existe déjà.
La campagne le copie avec son origine et ne le recompte pas dans le budget
temps. `--no-reuse` force volontairement une campagne sans réutilisation.

Le résumé final affiche les compteurs sans la longue liste des essais ; `--verbose` restitue aussi cette liste. Pour une nouvelle version du solveur, utiliser un nouveau nom de campagne. Les résultats, commandes et journaux se trouvent sous `data_mcc/runs/<campagne>/`, et les sélections sous `data_mcc/strategies/2026/`. Sans cgroup mémoire utilisable, le pilote signale une erreur d’infrastructure ; la limite d’espace d’adressage des exécutions locales ne remplace pas cette isolation.

L’adaptateur BenchKit attend un répertoire contenant `model.pnml` :

```sh
mcc_repo=$(pwd)
(cd data_mcc/corpus/2026/Sudoku-PT-AN01/Sudoku-PT-AN01 && \
  BK_EXAMINATION=StateSpace "$mcc_repo/scripts/BenchKit_head.sh")
```

Il produit les lignes officielles, dont les statuts de non-participation ou d’échec. Tester cet adaptateur localement ne signifie pas avoir exécuté la VM du kit ni soumis le programme au concours.

Documentation MCC :

- [Plan de recherche et d’intégration C68/MCC](mcc_c68_plan.md) : objectifs et propositions, à distinguer du code livré.
- [État, résultats, prochaines étapes et commandes du moteur MCC](data_mcc/README.md).

## Organisation du dépôt et protocole de mesure

| Chemin | Rôle |
| --- | --- |
| `lib/robdd/` | Interface et moteurs ROBDD OCaml/C, instrumentation et quotients. |
| `lib/connect4/` | Encodages et solveur de Connect4. |
| `lib/chess/` | Contraintes de placements, finales, symétries et vérificateur de règles. |
| `lib_mcc/` | AST, sémantique Petri, encodage, propriétés, résolution et interfaces locales MCC. |
| `bin/` | Les quatre exécutables `main`, `chessSolve`, `chessrules` et `mcc`. |
| `test/`, `test_mcc/` | Tests d’opérations, oracles explicites, régressions et contrats des collecteurs. |
| `bench/` | Workers, superviseur RSS, scripts de collecte et rapports de benchmarks. |
| `data_mcc/`, `scripts/` | Manifestes MCC, configurations, acquisition, conversion et supervision. |

Les alias de benchmark Dune sont activés par `FOURINAROW_BENCH=1`. `--force` relance une règle même si ses sorties existent ; les règles promues remplacent les JSON/SVG du dépôt. Les campagnes peuvent être longues et leurs limites sont celles de chaque collecteur, pas une garantie de résolution complète.

Pour regrouper les trois campagnes historiques de base :

```sh
FOURINAROW_BENCH=1 dune build --profile release \
  @benchmark-connect4 @benchmark-connect4-serious @benchmark-chess --force
```

Pour une comparaison exploitable, compiler avant la mesure, fixer encodage, ordre, stratégie, nombre de copies, budget mémoire et workers, puis utiliser des processus neufs. Éviter de lancer tests et autres campagnes pendant les mesures. Le temps mural, le CPU cumulé des workers, le RSS, les allocations natives et les temps instrumentés des primitives ne sont pas interchangeables. Les rapports liés conservent les conditions et les interruptions ; un timeout n’est ni un résultat nul ni une preuve d’équivalence.
