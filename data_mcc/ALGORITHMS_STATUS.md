# Exploration MCC : version v4

L’[ajustement v5 des bornes initiales et le pilote des confirmations](CONFIRMATIONS.md) complètent ces moteurs. Les chiffres de préparation ci-dessous restent ceux de la campagne v4.

La version v4 intègre les réductions structurelles et les nouveaux moteurs décrits
ci-dessous. Aucun installateur supplémentaire n'est nécessaire. Le document
[`mcc_algorithms.md`](../mcc_algorithms.md) reste la spécification de conception ;
ce fichier décrit les fonctions disponibles et leurs limites.

## Bilan conservé de la campagne précédente

`pilot-2026-v2` a consommé 7 200,33 secondes : **895 essais**, dont 291 `SOLVED`,
408 `BOUND_EXCEEDED` et 196 `TIMEOUT`. Les 291 essais conclusifs correspondent à
**166 couples modèle/examen** distincts, sur 534 couples essayés. Les différents
essais d'un couple comparent plusieurs configurations.

Le [bilan JSON](pilot-2026-v2-report.json) conserve les identifiants et l'empreinte
du fichier de campagne. Les anciens résultats sont intacts. Une copie des YAML
antérieurs aux nouvelles mesures est dans
`runs/pilot-2026-v2/baseline-snapshot.zip` (non versionnée).

## Mises à jour locales et variables natives

Le compilateur distingue :

- `Simple` : la garde et le contrôle de débordement fixent une valeur de sortie
  unique pour chaque champ écrasé. L'image est `A ∧ ∃V(P ∧ C)` et la préimage est
  `C ∧ ∃V(Q ∧ A)`. Les bits inchangés sont conservés, y compris dans les groupes
  où une place est reconstruite par un invariant.
- `Cases` : l'IR et les opérateurs prennent en charge une union de mises à jour
  simples. Les tests couvrent des cas disjoints ; le compilateur P/T ne découpe
  pas automatiquement les compteurs en cas.
- Relation locale : les mises à jour dépendant d'une ancienne valeur utilisent
  des bits temporaires suivis d'une quantification et d'un renommage.

`--transition-repr auto` est le défaut avec `--relation local`. Seuls les groupes
modifiés par un événement nécessitant une relation reçoivent des copies. Ces bits
restent intercalés avec leurs bits courants pour préserver le contrat de renommage
du ROBDD. Ils ne sont pas encore partagés dans un pool minimal par événement.
`--transition-repr relation` conserve la représentation à deux copies comme
contrôle expérimental. Les relations partitionnées/globales utilisent ce contrôle.

Les quatre réductions installées sont : places constantes, sommes conservées
avec reconstruction d'un compteur, groupes exclusifs certifiés, bornes par place.
Leur découverte est structurelle et non exhaustive ; les invariants généraux à
coefficients quelconques ne sont pas calculés.

`--bound auto` exploite les bornes certifiées ; depuis v5, une place sans preuve commence à `max(1, marquage initial)`.
`--bound N` impose un plafond uniforme. Un dépassement atteignable produit
`BOUND_EXCEEDED`, y compris avec les affectations directes : une sortie occupée
n'est jamais transformée silencieusement en interdiction de tir P/T.

Le plan d'admission calcule les variables d'état et temporaires **avant** la
compilation des BDD. Le filtre sur les 128 places est supprimé. Au-delà de 256
variables natives après réduction et choix des mises à jour, le résultat reste
`UNSUPPORTED`. Les identifiants des propriétés et les marquages décodés sont
conservés.

## Résultat de la préparation courte

Les 1 953 instances ont été examinées avec une seconde par analyse P/T :

| Résultat | Instances |
|---|---:|
| P/T admises dans au moins un encodage | **712** |
| P/T dont tous les plans examinés dépassent la capacité | 378 |
| P/T encore inconnues après le délai court | 591 |
| Colorées hors du pilote global | 272 |

Parmi les 712 admises, **228 dépassent 128 places**. En binaire, 706 modèles
entrent avec la représentation automatique, contre 557 avec les copies : **149
modèles supplémentaires** sont admis grâce aux affectations directes. Les autres
encodages portent le total à 712. Ces nombres décrivent l'admission, pas la
résolution des examens. Les 591 inconnues restent présentes dans la grille.

Exemples de variables natives après réductions : SmartHome-PT-04 passe de 174
avec copies à 87 en automatique ; ShieldIIPt-PT-002B de 258 à 129 ; DES-PT-05a de
260 à 130. Le [bilan JSON](preparation-2026-v4-summary.json) conserve les compteurs,
les empreintes et les exemples ; les détails de chaque instance restent locaux.

## Algorithmes et regroupements

| Option `--strategy` | Calcul |
|---|---|
| `bfs-frontier` | Images des seuls nouveaux fronts |
| `bfs-reached` | Point fixe sur l'ensemble atteint complet |
| `chaining` | Chaque événement enrichit immédiatement l'ensemble consommé par le suivant |
| `delta-worklist` | Tous les événements sont appliqués à chaque lot nouveau ; fusion des lots lorsque la file atteint sa limite |
| `block-closure` | Fermeture de chaque groupe, puis répétition jusqu'à fermeture globale |
| `hierarchical-closure` | Fermetures imbriquées par niveaux sur des racines globales |
| `explicit` | Oracle indépendant, StateSpace et ReachabilityDeadlock |

L'ancien nom `saturation` est refusé avec un message explicite. La fermeture
hiérarchique ne réalise pas la saturation de Ciardo sur les sous-diagrammes.
Cette dernière reste à développer dans le backend, après comparaison des moteurs
actuels. Le mode de sélection `--strategy auto` n'est pas implémenté non plus.

Les relations globales sont un contrôle disponible pour les deux BFS. Chaining,
worklist et fermetures emploient des événements locaux ou partitionnés.

Options supplémentaires :

- `--event-order pnml|reverse|top|support` : ordre d'application des événements ;
- `--event-groups size|support|component|nupn` : groupes consécutifs, proximité des
  niveaux, composantes du graphe de dépendances, ou unités NUPN validées ;
- `--group N` : taille maximale d'un groupe ;
- `--batch-limit N` : nombre maximal de lots en attente dans la worklist. Atteindre
  cette limite fusionne les lots sans perdre d'états ni abandonner un événement.

Les composantes et les supports sont calculés sur les variables effectivement
lues/écrites de l'encodage. Il n'y a pas de suppression des réveils fondée sur la
seule indépendance supposée de deux transitions. Le regroupement est un outil
heuristique, pas une preuve de réduction de l'espace des états.

## Commandes de résolution et validation

Depuis la racine du projet :

```sh
OCAMLPATH=/tmp/mcc-deps/lib dune build @all
OCAMLPATH=/tmp/mcc-deps/lib dune runtest test_mcc

_build/default/bin/mcc.exe data_mcc/fixtures/cycle.pnml \
  --strategy chaining --transition-repr auto --event-order support --workers 4

_build/default/bin/mcc.exe data_mcc/fixtures/cycle.pnml \
  --strategy delta-worklist --batch-limit 8 --workers 4

_build/default/bin/mcc.exe data_mcc/fixtures/cycle.pnml \
  --strategy block-closure --event-groups component --group 8 --workers 4

# Contrôle : conserver les relations avec copies.
_build/default/bin/mcc.exe data_mcc/fixtures/cycle.pnml \
  --strategy bfs-frontier --transition-repr relation --workers 4

# Diagnostics facultatifs, à séparer des mesures de vitesse ordinaires.
_build/default/bin/mcc.exe data_mcc/fixtures/cycle.pnml \
  --strategy chaining --diagnostics true --workers 4

# Convertisseurs réels aux empreintes figées.
MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold \
python3 test_mcc/test_converters.py
```

Les tests différentiels comparent les ensembles atteints, images, préimages,
blocages et traces à l'oracle explicite : tous les six moteurs, binary/one-hot,
représentations directe et relationnelle, ordres et groupes. Les cas incluent
compteurs pondérés, places constantes, reconstructions, débordements, cycles et
événements indépendants. Les affectations génériques et les cas disjoints sont
également vérifiés de façon exhaustive sur de petits jeux de bits. Les diagnostics YAML peuvent être écrits sous la forme `diagnostics: "true"`.

Un produit de 200 composants indépendants atteint exactement **2^200 états avec
200 variables natives**. Le contrôle avec copies en demanderait 400 et est refusé.
Les tests CLI couvrent aussi 1, 2 et 4 workers et la reprise d'une campagne. `dune build @all`, les 15 tests Python MCC, les tests différentiels OCaml et les trois tests des convertisseurs passent. La suite générale conserve les deux échecs d'échecs déjà identifiés avant ces modifications : `test_material_oracle.ml:90` et `test_black_promotion_and_optimal_line`.

Les [vérifications sur les familles officielles](algorithms-v4-validation.json)
sont des validations fonctionnelles locales sous RLIMIT_AS. Elles ne sont pas
éligibles à la sélection de configurations mesurées ; les 57 vérifications correspondent aux références officielles. Leurs temps ne servent pas
à annoncer un vainqueur. La préparation du corpus pouvait être concurrente. Les essais exploratoires de trois modèles plus grands sont conservés [séparément](algorithms-v4-large-validation.json) : tous ont atteint le délai local de trois secondes, sans verdict complet.

## Préparation et campagne nocturne

La préparation n'alloue pas de BDD. Elle examine les modèles P/T, vérifie les
certificats, puis estime séparément les représentations directe et relationnelle.
Les modèles colorés restent exclus du pilote global ; une résolution individuelle
leur applique les réductions après conversion vérifiée.

```sh
_build/default/bin/mcc.exe prepare --edition 2026 --timeout 1 \
  --report data_mcc/runs/preparation-2026-v7.json

# Facultatif : compléter les analyses inconnues avec davantage de temps.
# À effectuer avant le démarrage du sweep utilisant ce rapport.
_build/default/bin/mcc.exe prepare --edition 2026 --timeout 30 --retry-incomplete \
  --report data_mcc/runs/preparation-2026-v7.json

_build/default/bin/mcc.exe sweep --edition 2026 --budget 8h --plan 20 \
  --preparation data_mcc/runs/preparation-2026-v7.json
```

Le délai d'une seconde est une première passe de classement, pas une preuve
contre un modèle trop long à analyser. Un `TIMEOUT` reste inconnu et est conservé
pour les essais. Un modèle n'est éliminé pour capacité que lorsque le plan de
l'encodage demandé dépasse réellement 256 variables. Le rapport détaillé est
conservé dans le dossier `.details` voisin ; une copie immuable du binaire garantit
une préparation cohérente même si une compilation remplace l'exécutable courant.

Dans le shell délégué cgroup décrit dans le [guide MCC](README.md), lancer :

```sh
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba
export MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold

_build/default/bin/mcc.exe sweep --edition 2026 --budget 8h \
  --campaign pilot-2026-v7 \
  --preparation data_mcc/runs/preparation-2026-v7.json
```

Le plafond de deux heures est supprimé : toute durée positive finie est acceptée,
par exemple `8h` ou `12h`. Le budget reste **cumulatif par campagne**. Les essais
restent séquentiels, avec 4 workers, 16 Gio au total, 12 Gio natifs et au plus
30 secondes par essai. Le sweep prend un verrou exclusif par campagne.

Les neuf premiers profils d'un petit modèle comparent les six moteurs, puis les
contrôles relationnels, avant les variations d'ordres et de tailles. Des tours
diagonaux répartissent ensuite les essais entre familles, modèles et examens.
Les combinaisons sans effet ou incompatibles sont évitées dans la grille.

Reprendre avec le même nom conserve les essais terminés, identifiés par
modèle/examen/options. Un examen déjà résolu peut recevoir un autre profil pour
comparer les performances. Le code, le corpus et le rapport de préparation doivent
rester inchangés ; changer de version demande un nouveau nom de campagne.

## Mesures disponibles et limites

Le JSON sépare parsing, préparation, résolution, propriétés, comptage exact et
diagnostics. Le comptage exact reste final. Depuis les [optimisations v7](COUNTING_OPTIMIZATION.md),
le nombre de nœuds final est obtenu dans le même parcours natif que la
cardinalité : `timings.count_nodes` vaut zéro et le coût commun figure dans
`timings.count_exact`. `counting` sépare états/nœuds, construction des blocages
et cardinalité des blocages.
`exploration` est figé à la fin du calcul atteint ; `symbolic_total` inclut les
applications supplémentaires des propriétés et des traces.

Les mesures incluent les applications symboliques, tours, taille maximale de la
file de lots et fusions. `native_solve` fournit les différences de compteurs natifs
pendant la résolution : opérations, créations de nœuds, GC, hits/misses/évictions
des caches. Les compteurs détaillés AND/AndExists et les observations de nœuds
intermédiaires sont activés par `--diagnostics true`. Le temps des observations est
isolé du temps de résolution annoncé. Les nœuds comptés excluent les feuilles
compactes : ce compteur n'est pas une mesure de toute la mémoire.

L'environnement de l'agent refuse l'écriture dans `/sys/fs/cgroup`. Le contrôle
local a donc enregistré une erreur d'infrastructure explicite avec **zéro essai**
dans `runs/validation-v4-cgroup/`. La campagne mesurée doit être lancée depuis le
shell délégué de l'utilisateur ; aucun résultat local n'est présenté comme une
mesure cgroup.
