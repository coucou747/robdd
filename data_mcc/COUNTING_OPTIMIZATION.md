# Comptage exact et diagnostics finaux — v7

## Changements intégrés

`count_exact` conserve son résultat décimal exact et `count` conserve son contrat
historique d'entier machine. Aucune cardinalité ni aucun diagnostic obligatoire
n'est supprimé pour terminer plus vite.

Le comptage générique mémorise désormais chaque nœud signé une seule fois sur
son propre suffixe de l'univers. Les variables sautées multiplient le compte
sur les arêtes, au lieu de produire des entrées `(nœud, position)` supplémentaires.
Cette version reste utilisée par les moteurs OCaml et les anciens moteurs C.

C68MT dispose d'un parcours natif direct :

- les enfants sont lus sans allouer de poignées OCaml temporaires ;
- les arêtes complémentées partagent le même compte du nœud physique ;
- cinq mots de 64 bits permettent de représenter exactement jusqu'à `2^256` ;
- la mémoïsation est locale à l'appel, suivie dans le budget mémoire natif et
  libérée à la fin, y compris en cas d'erreur ;
- le nombre de nœuds physiques est obtenu dans le même parcours.

`Robdds.C68MT.Make(...).count_exact_with_nodes` expose le couple
`string * int`. L'interface historique `Intf.S` reste compatible. Les univers
contenant plus de 256 variables ou des indices supérieurs à 255 utilisent le
comptage générique exact ; cette possibilité ne relève pas la capacité native
des graphes C68MT, toujours limitée à 256 indices.

Le solveur MCC utilise ce parcours fusionné. Le champ `nodes` reste exact,
`nodes_source` vaut `count_exact` et `timings.count_nodes` vaut zéro : le coût
commun est inclus dans `timings.count_exact`, sans second parcours du graphe.

## Construction des blocages

La mesure v6 `count_exact` regroupait le comptage des états, la construction de
l'ensemble des blocages et son comptage. Les nouvelles sous-mesures ont révélé
que SupplyChain passait environ 14 secondes dans la construction des blocages,
contre 0,03 seconde pour compter les états avec le nouveau parcours natif.

La condition reste exactement `atteints ∩ ∩(¬activation_transition)`. Elle est
maintenant calculée par intersections successives à partir de l'ensemble
atteint, avec arrêt dès que l'ensemble est vide. Le solveur évite ainsi de former
l'union des activations sur tout le domaine encodé, potentiellement beaucoup
plus complexe que les seuls états atteints. Chaque étape vérifie le délai.
Pour ReachabilityDeadlock, le même ensemble est réutilisé pour le verdict,
le témoin et le comptage.

Le résultat fournit désormais `counting.states_and_nodes`,
`counting.deadlock_set` et `counting.deadlocks`. Leur somme correspond au temps
`timings.count_exact`. Les checkpoints utilisent ces noms dans `step`, afin de
localiser les prochaines limites sans confondre ces opérations. Un timeout
reste un timeout ; aucun checkpoint ne vaut résultat complet.

## Mesures avant/après

Trois répétitions par version, en alternant l'ordre avant/après, sur deux
profils `block-closure` identiques à ceux des confirmations v6. Le délai de
90 secondes évite de tronquer l'ancienne version autour de 30 secondes.

| Modèle | Phase finale `count_exact`, avant → après | Temps complet, avant → après |
|---|---:|---:|
| SupplyChain-PT-00005 | 14,049 → 0,137 s (**102,6×**) | 29,71 → 15,92 s |
| Parking-PT-208 | 1,608 → 0,028 s (**57,4×**) | 27,48 → 25,60 s |

Ces chiffres sont des médianes sur trois observations par version. Les douze
essais sont résolus et concordent sur les états, blocages, verdicts, nœuds et
variables : SupplyChain compte 14 258 états, aucun blocage et 70 338 nœuds ;
Parking compte 4 567 597 057 états, 289 blocages et 610 nœuds.

Le RSS maximal médian de SupplyChain passe de 2 159 976 à 1 080 840 Kio, soit
environ deux fois moins. Celui de Parking reste voisin de 4 370 724 et
4 375 372 Kio ; aucun gain mémoire n'est observé sur ce modèle. La résolution
reste le coût dominant de Parking.

Le gain de la phase finale ne doit pas être attribué au seul compteur natif :
la construction restreinte des blocages supprime ici l'essentiel du coût. Le
parcours fusionné supprime aussi le second parcours des nœuds sans en omettre
le résultat. Les [mesures JSON](counting-optimization.json) conservent les
commandes, empreintes des exécutables/sources, répétitions et dispersions.
Le répertoire `runs/count-opt/bench/` conserve un essai intermédiaire arrêté
après identification du coût des blocages ; il ne fait pas partie de ces douze
mesures finales, conservées sous `runs/count-opt/validated/`.

## Confirmation cgroup v7

La campagne complète est conservée dans le [rapport v7 audité](confirmation-2026-v7-report.json) :
48 essais en 805,71 secondes, **36 SOLVED et 12 TIMEOUT**, contre 36/12 en
v6. Le temps total de campagne baisse de 11,7 %. Les 12 timeouts annoncés sont
tous en phase `solve` ; aucun n’atteint les comptages ou diagnostics finaux.

Sur SupplyChain, le profil alternatif résout désormais les trois répétitions
avec un temps mural médian de 15,25 s ; v6 n’avait résolu aucun des six essais
sur les deux profils. Le profil de base v7 résout aussi les trois essais. Les
36 résultats v7 concordent avec les résultats v6 chaque fois qu’une référence
résolue existait. Les essais v7 sont tous sous cgroup-v2, sans désaccord ni
erreur interne, avec un pic cgroup maximal de 5,71 Gio. Aucun des 48 cas n’a été
comparé à une référence officielle.

## Vérifications et reproduction

Le [bilan de validation](counting-optimization-validation.json) enregistre les
contrôles réussis et l’identité du binaire mesuré.

Les tests comparent les comptes entre moteurs, les ensembles explicites et
symboliques, les blocages et les témoins. Les nouveaux cas couvrent les entiers
jusqu'à `2^256`, les compléments, les feuilles compactes, les univers creux,
les variables absentes ou répétées, le repli sur un univers de 300 variables,
les appels concurrents et la survie après collecte. Le comptage fusionné des
nœuds est comparé au parcours indépendant `count_nodes`. Un graphe partagé
vérifie que le comptage générique visite chaque nœud une seule fois malgré les
variables sautées. Le test natif contrôle aussi la libération du mémo et un
échec d'allocation suivi d'une reprise réussie.

```sh
OCAMLPATH=/tmp/mcc-deps/lib dune build @all
OCAMLPATH=/tmp/mcc-deps/lib dune runtest test_mcc
OCAMLPATH=/tmp/mcc-deps/lib dune exec test/test_c_count.exe
OCAMLPATH=/tmp/mcc-deps/lib dune exec test/test_count_nodes.exe
OCAMLPATH=/tmp/mcc-deps/lib dune exec test/test_c68mt.exe
OCAMLPATH=/tmp/mcc-deps/lib dune exec test/test_c68mt_internal.exe
python3 -m unittest discover -s analysis_mcc -p 'test_*.py'

# Mesures locales, avec un répertoire neuf à chaque nouvelle expérience.
python3 analysis_mcc/benchmark_counting.py \
  --run-dir data_mcc/runs/count-opt/recheck \
  --output data_mcc/counting-optimization-recheck.json
```

Les mesures locales utilisent des processus neufs, sans essais simultanés,
4 workers, RLIMIT_AS de 16 Gio, budget natif de 12 Gio et délai de 90 secondes
pour observer les deux versions. Elles ne remplacent pas les mesures cgroup
utilisées pour sélectionner les stratégies.

Pour refaire les 48 confirmations dans le terminal cgroup :

```sh
python3 analysis_mcc/run_confirmations.py \
  --campaign confirm-2026-v7 --budget 1h
```

Les campagnes et YAML antérieurs sont conservés. Les résultats v6 sont décrits
dans le [rapport de préparation](PREPARATION_OPTIMIZATION.md), avec le
[bilan audité des confirmations](confirmation-2026-v6-report.json).

## Résolution symbolique : ordre `leaf-6` pour Parking

La comparaison de stratégie sur les quatre cas qui time-out en résolution est
conservée dans [solve-strategies-v7.json](solve-strategies-v7.json) : 32 essais
séquentiels, 11 résolus en moins de 30 secondes. BFS global résout CSRepetitions
en 25,3 s et FireWire en 9,1 s ; les variantes locales dépassent le délai.
CircadianClock se résout en 3,2 s avec `bfs-reached` global ou 3,7 s avec
`block-closure`. Pour Parking, `block-closure` et BFS global terminent autour
de 25 s, tandis que plusieurs moteurs locaux time-out.

Le réglage le plus coûteux est Parking. Les essais d’ordre de variables montrent
que PNML entrelacé est le choix le plus lent, et que `leaf-6` conserve le même
ensemble d’états en réduisant nettement la taille du graphe décisionnel. Trois
répétitions appariées du profil `block-closure`, 4 workers, 16 Gio RLIMIT_AS et
délai 30 s, donnent :

| Mesure | PNML entrelacé | `leaf-6` | Gain |
|---|---:|---:|---:|
| Temps mural médian | 25,43 s | 9,66 s | **2,63×** |
| CPU médian | 64,62 s | 20,18 s | **3,20×** |
| RSS médian | 4,26 Gio | 0,53 Gio | **8,0×** |
| Nœuds ROBDD | 610 | 1 339 | — |

Les deux ordres donnent exactement 4 567 597 057 états et 289 blocages. `leaf-6`
augmente le nombre de nœuds, mais ces nœuds sont beaucoup moins coûteux à
construire et à parcourir. Les mesures détaillées et les exécutables figés sont
dans [solve-optimization-v7.json](solve-optimization-v7.json) et
`runs/solve-orders-confirm-v7/`. C’est une mesure locale RLIMIT_AS ; une
confirmation de sélection MCC exigerait une campagne cgroup avec un nouveau nom.

Les essais pour les autres modèles confirment des réglages prometteurs :
BFS global pour CSRepetitions et FireWire, BFS global ou `block-closure` pour
CircadianClock. Leurs temps proches du plafond de 30 secondes et l’absence de
répétitions appariées signifient qu’ils restent à valider avant sélection.
