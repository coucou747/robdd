# Livraison MCC — 16 novembre 2026

Ce document conserve le bilan de la livraison initiale. La campagne a ensuite été exécutée dans un terminal délégué ; voir le [bilan du pilote du 17 novembre et sa relance corrigée](PILOT_2026.md).

L'intégration locale est implémentée : bibliothèque `Lib_mcc`, CLI, corpus complet, catalogue, configurations par instance/examen, oracle explicite, explorations symboliques, examens de portée et temporels, convertisseurs et adaptateur BenchKit. La campagne de sélection de deux heures n'a pas pu démarrer : l'environnement ne permet pas de créer un cgroup mémoire. Aucun vainqueur n'est inventé dans les YAML.

## Corpus acquis

- Archive officielle 2026 complète : 1 953 instances, 147 familles ; 1 681 modèles P/T et 272 colorés.
- Modèles, formules et métadonnées conservés dans `corpus/2026/`, avec reçu d'acquisition et SHA-256 de l'archive. Aucun XML invalide détecté lors de l'inventaire.
- `catalogue.json`, `sources.json`, `converters.json`, `dependencies.json` et les 1 953 YAML sont versionnables. Le corpus et les archives volumineuses sont ignorés par Git.
- Le Submission Kit 2026 et l'archive CSV des résultats ont également été téléchargés. Les 104 vecteurs importés du CSV officiel sont indexés par digest de modèle et de formules dans `references.json`.

Sources : [modèles officiels](https://mcc.lip6.fr/2026/models.php), [résultats et description du consensus pondéré](https://mcc.lip6.fr/2026/results.php), [Submission Kit](https://mcc.lip6.fr/2026/archives/SubmissionKit.tar.gz). Les digests observés figurent dans `sources.json` ; ce sont des observations locales et non des signatures publiées.

## Vérifications effectuées

`dune build @all` et `dune runtest test_mcc` passent. Les tests MCC couvrent notamment :

- PNML avec namespaces, pages, références, grands entiers, arcs parallèles/pondérés, boucles, transitions vides et erreurs explicites ;
- comparaison des ensembles atteints, successeurs, prédécesseurs et blocages avec l'oracle explicite, sur réseaux cycliques, pondérés et 30 réseaux aléatoires déterministes ;
- BFS atteint/frontière, saturation récursive, relations globales/partitionnées/locales, encodages binaire/one-hot et NUPN certifié ;
- témoins de blocage rejoués par la sémantique Petri indépendante ;
- cardinalités exactes de 200 bits sur les backends OCaml, C64 à C68 et C68MT, avec arêtes complémentées et feuilles compactes ;
- points fixes CTL confrontés à un évaluateur explicite indépendant, y compris aux blocages ;
- extraction imbriquée, refus des liens/chemins dangereux, quotas, reprise, modification d'un corpus déjà catalogué, YAML et priorité des options, timeout et manque de mémoire au démarrage.

Les tests réels des convertisseurs (`test_mcc/test_converters.py`) passent avec Spot 2.14.4 et dalzilio/mcc 2.0.0, contrôlés par digest : formules LTL cycliques et terminales, conversion d'un petit réseau coloré de 10 états, contrôle des correspondances et deux verdicts de portée. La variante P/T officielle de Referendum-COL-0010 donne 59 050 états et 1 024 blocages.

Les 13 examens ont été exécutés sur **Sudoku-PT-AN01, ShieldRVt-PT-001A et Eratosthenes-PT-010** : 39 couples instance/examen, concordance avec les 354 valeurs primaires du consensus officiel (3 nombres d'états, 15 verdicts génériques et 336 verdicts de propriétés/bornes). Le détail est dans `validation.json` et les journaux locaux dans `runs/`.

La confrontation avec le CSV a révélé puis permis de corriger une interprétation initiale incorrecte aux blocages : AX est vrai par vacuité, les éventualités/until demeurent forts, et LTL complète les exécutions terminales par répétition du dernier marquage. Les essais antérieurs en désaccord sont conservés et exclus de toute sélection ; les vecteurs relancés concordent.

## Régressions existantes

La suite générale `dune runtest` signale deux échecs :

- `test/test_material_oracle.ml:90` ;
- `test/test_chess_solve.py`, `test_black_promotion_and_optimal_line`, erreur `option is None`.

Les deux ont été reproduits sur une extraction intacte de `HEAD` (`8fa9486ade5cc764c13505683ac58c426fa5e80c`) dans `/tmp/mcc-baseline`. Ils ne sont pas présentés comme des régressions MCC. Les autres vérifications de la suite générale ont passé lors de cette exécution.

## Campagne et BenchKit

Le pilote a été invoqué avec `--edition 2026 --budget 2h`. La création de son cgroup échoue avec `Read-only file system`. Son état est `INTERNAL_ERROR`, avec erreur d'infrastructure et zéro essai. Tous les YAML restent `untested`, sans options sélectionnées. Les validations locales avec limite d'espace d'adressage ne sont pas utilisées comme essais admissibles pour ce classement.

Le pilote implémente une grille déterministe, un seul essai simultané, 4 workers, 16 Gio, 12 Gio de budget natif, 30 secondes par essai, reprise et sélection justifiée par les seuls journaux existants. Un cgroup v2 mémoire délégué doit être fourni pour lancer effectivement la campagne. Les chemins et digests du solveur/corpus sont contrôlés à la reprise.

L'adaptateur BenchKit a été testé localement sur le contrat du kit 2026 : variables d'environnement, fichiers d'entrée et lignes officielles. La VM du kit n'a pas été démarrée ; QEMU n'est pas installé dans cet environnement. Aucune inscription ni soumission externe n'a été effectuée.

## Limites explicites

- La borne est uniforme et explicite (1 par défaut). Un dépassement donne `BOUND_EXCEEDED`, sans suppression de tir. Pas de recherche automatique d'une borne supérieure.
- NUPN n'accepte que les certificats de groupes vérifiés par non-croissance de leur somme de jetons ; les preuves plus générales restent `UNSUPPORTED`.
- Les sommes de jetons comparées à des constantes et les activations sont compilées en BDD ; les autres prédicats arithmétiques parcourent les marquages atteints. Le produit de Büchi LTL est explicite. Ces étapes peuvent devenir coûteuses même si l'exploration symbolique reste compacte.
- Les examens génériques colorés OneSafe, StableMarking, QuasiLiveness et Liveness sont désormais pris en charge par génération de propriétés regroupées. Ils exigent une correspondance complète de toutes les déclarations d’origine ; une omission ou ambiguïté reste `UNSUPPORTED`. Les limites de 256 variables, de borne et de ressources demeurent applicables.
- Les traces disponibles sont celles de l'oracle explicite et des blocages symboliques. Les contre-exemples LTL sous forme de lassos ne sont pas encore exportés.
- StateSpace fournit les nombres d'états et de blocages. Les trois métriques BenchKit facultatives non calculées sont annoncées à -1.
- Pas de campagne mesurée complète ni de sélection de configurations dans cet environnement ; pas de test de la VM BenchKit.

## Environnement et reproduction

L'environnement OCaml de l'utilisateur est en lecture seule. Xmlm 1.4.0 et Zarith 1.14 ont donc été construits et installés sous `/tmp/mcc-deps/lib`, sans modifier le switch utilisateur. Pour utiliser les artefacts présents dans cette session :

```sh
export OCAMLPATH=/tmp/mcc-deps/lib${OCAMLPATH:+:$OCAMLPATH}
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba
export MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold
dune build @all
dune runtest test_mcc
python3 test_mcc/test_converters.py
```

Les versions directes sont figées dans `fourinarow.opam` et leur fermeture transitive dans `fourinarow.opam.locked`; les sources de secours et le compilateur Go sont consignés avec SHA-256 dans `dependencies.json`. Les binaires temporaires ne sont pas versionnés.

Spot a été construit depuis l'archive 2.14.4 dont le digest est dans `converters.json`, avec :

```sh
./configure --prefix=/tmp/mcc-deps/spot --disable-python --disable-devel --disable-doc --disable-static
make -j4
make install
```

Le convertisseur coloré a été construit depuis l'archive dalzilio/mcc v2.0.0 avec Go 1.23.6 et les dépendances de son `go.sum` :

```sh
GOPATH=/tmp/mcc-deps/gopath GOCACHE=/tmp/mcc-deps/gocache \
  /tmp/mcc-deps/go/bin/go build -buildvcs=false -trimpath -o /tmp/mcc-deps/mcc-unfold .
```

Une reconstruction avec un autre compilateur ou préfixe peut changer les digests binaires ; documenter et réépingler cette reconstruction avant son utilisation. Les sources, commandes de conversion, digests et sorties demeurent enregistrés par essai.

## Mise à jour : quatre examens génériques colorés

La nouvelle version génère un fichier XML de propriété à partir des correspondances certifiées par le convertisseur figé. Les sommes portent sur les couleurs d’une place d’origine ; les prédicats d’activation regroupent les liaisons d’une transition d’origine. StableMarking compare chaque total à sa somme initiale exacte. L’identifiant du verdict reste celui de l’examen pour BenchKit.

Validation supplémentaire : **20 verdicts officiels, aucun désaccord**, sur Sudoku-COL-AN01, Philosophers-COL-000005, CSRepetitions-COL-02 (borne 2), DatabaseWithMutex-COL-02 et Referendum-COL-0010. Les 39 couples instance/examen P/T déjà utilisés ont été revérifiés, également sans désaccord. Le détail est dans `colored-generics-validation.json` et `colored-generics-pt-regressions.json`.

Trois petits réseaux distinguent les résultats colorés de ceux de leur P/T déplié : dépassement du total d’une place par plusieurs couleurs, changement de couleur à total constant, et liaisons mortes malgré une transition colorée vivante. Les tests incluent les correspondances incomplètes/ambiguës, les domaines de quantification vides et les sommes exactes de plus de 64 bits, pour les encodages binaire, one-hot et NUPN.

Les premiers essais de Referendum et CSRepetitions qui dépassaient le timeout ont été conservés dans la copie de validation. Le calcul direct des sommes et activations en BDD évite cette énumération et les essais relancés avec la borne appropriée réussissent.

Cette mise à jour a été préparée et testée dans une copie isolée pour conserver la campagne demandée par l’utilisateur. Elle ne constitue pas une nouvelle campagne de sélection. Les mesures déjà en cours ne sont ni arrêtées ni remplacées par ces validations.
