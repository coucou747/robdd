# MCC local

Depuis la racine du dépôt, installer les dépendances avec `opam install . --deps-only --locked`, puis `dune build bin/mcc.exe`. Python 3, curl (pour les acquisitions manuelles) et les outils GNU usuels sont nécessaires. Les versions directes OCaml sont figées dans `fourinarow.opam` ; `fourinarow.opam.locked` consigne aussi la fermeture transitive mesurée.

```sh
dune exec bin/mcc.exe -- fetch --edition 2026
dune exec bin/mcc.exe -- index --edition 2026
dune exec bin/mcc.exe -- list --edition 2026

dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam StateSpace --strategy bfs-frontier --workers 4 \
  --memory 16GiB --timeout 30

dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam CTLFireability --properties data_mcc/fixtures/cycle-properties.xml \
  --config data_mcc/fixtures/cycle.yaml

dune exec bin/mcc.exe -- sweep --edition 2026 --budget 2h
```

Les options explicites remplacent celles du YAML, puis les valeurs par défaut. Les grands entiers YAML doivent être entre guillemets. Le modèle est le chemin positionnel ; les formules sont fournies par `--properties`. Les chemins ci-dessus sont relatifs à la racine du dépôt.

L’[analyse des huit heures de pilot-2026-v4](analysis/pilot-2026-v4/README.md) compare les profils à réglages identiques, les ressources et les causes des dépassements de borne. Les données et une proposition de campagne ciblée y sont disponibles.

## Solveur

Les [optimisations de comptage et de diagnostics v7](COUNTING_OPTIMIZATION.md) ajoutent un parcours natif exact fusionné et restreignent les blocages aux états atteints.

La [préparation optimisée v6](PREPARATION_OPTIMIZATION.md) détaille le profilage, les gains mesurés et les checkpoints de timeout.

L’[ajustement v5](CONFIRMATIONS.md) relève les bornes initiales non certifiées et fournit le pilote des 48 essais répétés.

La [version v4](ALGORITHMS_STATUS.md) détaille les mises à jour sans copie, les nouveaux moteurs, les métriques et les commandes de préparation/campagne. La [spécification algorithmique](../mcc_algorithms.md) distingue les fermetures actuelles de la saturation récursive restant à développer.

- `--strategy bfs-frontier|bfs-reached|chaining|delta-worklist|block-closure|hierarchical-closure|explicit` ; l'oracle explicite propose StateSpace et ReachabilityDeadlock.
- `--relation local|partitioned|global` ; la relation globale est réservée aux deux BFS ; les autres moteurs emploient les événements locaux ou partitionnés.
- `--encoding binary|one-hot|nupn` ; `--bound auto` utilise les bornes certifiées par place (`max(1, marquage initial)` sans preuve), `--bound N` impose un plafond uniforme.
- `--order pnml|interaction|nupn|leaf-6|hybrid` ; les copies temporaires nécessaires restent entrelacées ; leaf-6 groupe des champs couplés dans des blocs de six variables ; hybride combine le degré et ce groupement.
- `--group 1|8|32` dans la grille ; toute taille positive est acceptée en exécution directe.

NUPN vérifie l'arbre, les références et la couverture des places. Son encodage compact n'est accepté que si la somme des jetons de chaque groupe vaut initialement au plus 1 et ne croît dans aucune transition. Une déclaration `safe` seule n'est pas une preuve. Les unités nécessitant un invariant plus fort renvoient `UNSUPPORTED`.

Les examens disponibles sont StateSpace, ReachabilityDeadlock, OneSafe, StableMarking, QuasiLiveness, Liveness, UpperBounds, ReachabilityCardinality/Fireability et CTLCardinality/Fireability. Les sommes de jetons comparées à des constantes et les prédicats d’activation sont compilés directement en BDD, sans variables auxiliaires. Les autres expressions arithmétiques parcourent les marquages atteints et peuvent limiter les grands examens. La sémantique est confrontée aux vecteurs de référence officiels : EX est faux et AX vrai par vacuité aux blocages ; les éventualités et until restent forts. En LTL, les marquages terminaux sont répétés pour former des mots infinis.

Tout débordement atteignable interrompt le résultat avec `BOUND_EXCEEDED`. Relancer explicitement avec une borne plus grande est possible. Les variables courantes, leurs copies et les variables du produit LTL sont comptabilisées avant admission : maximum 256 pour C68MT. Il n'y a pas de troncature silencieuse. Les autres statuts sont `SOLVED`, `UNSUPPORTED`, `TIMEOUT`, `OUT_OF_MEMORY`, `INVALID_INPUT` et `INTERNAL_ERROR`.

## Convertisseurs

`converters.json` fige les versions, URL, digests des sources et digests observés des binaires utilisés pour la validation. LTL utilise Spot 2.14.4 avec `--ba --state-based-acceptance -H1`; le produit et la recherche de composantes acceptantes sont explicites. Le traitement des blocages a été validé sur Sudoku et Eratosthenes avec le CSV officiel, y compris les formules contenant X.

Configurer `MCC_SPOT` vers `ltl2tgba` et `MCC_UNFOLDER` vers le binaire dalzilio/mcc 2.0.0. Les binaires et les bibliothèques Spot sont contrôlés par digest. Une reconstruction sur un autre environnement peut nécessiter une nouvelle épingle documentée dans le manifeste. Les commandes de construction utilisées sont consignées dans `REPORT.md`.

Pour un modèle coloré, une variante P/T officielle est utilisée si le marqueur `equiv_pt`, le catalogue et les digests permettent de vérifier sa provenance. Pour les formules, le convertisseur produit une correspondance explicite et exhaustive entre identifiants colorés et dépliés. Les identifiants absents ou ambigus sont refusés. Les quatre examens génériques colorés sont traduits en une propriété XML sur le réseau déplié : `OneSafe` et `StableMarking` portent sur la somme des jetons des couleurs d’une place d’origine ; `QuasiLiveness` et `Liveness` portent sur l’activation d’au moins une liaison de chaque transition d’origine. Les déclarations d’origine doivent toutes avoir une correspondance explicite, exhaustive et non ambiguë. Une correspondance absente reste `UNSUPPORTED`, plutôt que d’être supposée vide. La propriété générée, son digest et les regroupements sont conservés dans les journaux de conversion.

## Corpus et mesures

`sources.json` consigne la provenance officielle ; le SHA observé est une épingle locale, sans prétention de signature officielle. L'extraction accepte seulement fichiers ordinaires et répertoires, refuse les chemins dangereux et les liens, limite le nombre de membres et le volume décompressé. Le reçu d'acquisition empêche de remplacer une édition par un digest différent. Les archives et XML volumineux restent locaux et ignorés par Git.

`catalogue.json` et les 1 953 YAML de `strategies/2026/` sont versionnables. Les YAML générés utilisent la syntaxe JSON, sous-ensemble valide de YAML. Les fichiers marqués `untested` ne proposent aucune option gagnante. Les digests du modèle et des propriétés sont contrôlés lors du chargement d'une sélection.

Chaque exécution directe lance un processus neuf, avec timeout du groupe de processus, limite d'espace d'adressage et budget natif de 75 % de la mémoire demandée. `runs/local/` conserve JSON atomique, stdout/stderr, CPU, RSS, révision et empreinte des sources. Les conversions conservent modèles, correspondances, commandes et automates. Cette limite locale d'espace d'adressage ne remplace pas l'isolation mémoire cumulée exigée par le pilote.

Le pilote exige un cgroup v2 délégué avec contrôleur mémoire et swap désactivé, fixe 16 Gio et 4 workers, lance un essai à la fois et limite chaque essai à 30 secondes. `MCC_CGROUP_ROOT` peut désigner un cgroup délégué sous `/sys/fs/cgroup`. Sans isolation disponible, il écrit une erreur d'infrastructure. La campagne se reprend avec `--campaign NOM`, refuse un changement du solveur ou du corpus et classe les seuls essais réussis par nombre de verdicts, temps puis RSS. Une grille incompatible est écartée ; les familles sont parcourues par tours, petits modèles d'abord. Les désaccords avec `references.json`, indexés par digests, sont conservés et exclus de la sélection. Les références versionnées comprennent les oracles explicites locaux et 104 vecteurs du consensus pondéré publié par le MCC, avec digests du CSV et des formules. `scripts/mcc_reference.py` permet d'importer d'autres instances depuis cette archive.

L'adaptateur `scripts/BenchKit_head.sh` lit `BK_EXAMINATION` et les limites du kit 2026 dans un répertoire contenant `model.pnml`. Il produit les lignes officielles, dont `DO_NOT_COMPETE` et `CANNOT_COMPUTE`. Les métriques StateSpace facultatives non calculées valent -1.

## Tests

```sh
dune runtest test_mcc
MCC_SPOT=/chemin/ltl2tgba MCC_UNFOLDER=/chemin/mcc-unfold \
  python3 test_mcc/test_converters.py
```

L'état réel de la livraison et les limitations de l'environnement figurent dans [REPORT.md](REPORT.md).

### Exemple d’examen générique coloré

```sh
export MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold
dune exec bin/mcc.exe -- data_mcc/fixtures/colored-bindings.pnml --exam Liveness --workers 1
```

Cette fixture est vivante au niveau coloré, même si certaines liaisons dépliées ne sont jamais activables. `CSRepetitions-COL-02`, utilisé pour la validation officielle, requiert `--bound 2` par place dépliée. Le pilote actuellement implémenté sélectionne les instances P/T ; ces validations colorées ont été exécutées séparément, sans être présentées comme des mesures de sélection.

## Après le premier pilote

Le premier pilote a épuisé ses deux heures sur un seul modèle, sans succès. Le [bilan et la correction de l’ordonnanceur](PILOT_2026.md) expliquent les 429 essais et la relance recommandée. La version v4 compare d’abord les profils des algorithmes sur les petits modèles, puis alterne modèles, examens et réglages ; elle publie les sélections après chaque essai et ne mélange pas les campagnes de solveurs différents.

```sh
# Plan sans exécution ni cgroup.
_build/default/bin/mcc.exe sweep --edition 2026 --plan 20

# Préparation de la nouvelle version, distincte du rapport historique v4.
_build/default/bin/mcc.exe prepare --edition 2026 --timeout 1 \
  --report data_mcc/runs/preparation-2026-v7.json

# Dans le terminal délégué : essai court, puis prolongation si concluant.
_build/default/bin/mcc.exe sweep --edition 2026 --budget 5m --campaign pilot-2026-v7 \
  --preparation data_mcc/runs/preparation-2026-v7.json
_build/default/bin/mcc.exe sweep --edition 2026 --budget 8h --campaign pilot-2026-v7 \
  --preparation data_mcc/runs/preparation-2026-v7.json
```

Le JSON final est un résumé compact ; `--verbose` inclut aussi tous les identifiants d’essai. Les fichiers `campaign.json` conservent toujours la liste complète pour la reprise. Les refus NUPN dont la cause est indépendante de la configuration permettent d’éviter les essais redondants ; les timeouts ne sont pas interprétés comme des incompatibilités générales.
