# Réductions structurelles — version préparée

**Archive : cette mise à jour est installée. La version courante est décrite dans le [bilan v4](../../ALGORITHMS_STATUS.md). Les instructions ci-dessous documentent le paquet préparé antérieur ; ne pas le réappliquer aux sources v4.**

Cette mise à jour est préparée et testée dans `/tmp/fourinarow-reductions`.
Elle n'est pas encore installée : la campagne `pilot-2026-v2` conserve ses sources,
son exécutable et ses scripts. L'installateur refuse toute campagne marquée
`running`, vérifie les empreintes de tous les fichiers avant écriture, sauvegarde
les anciennes sources, puis compile et teste la nouvelle version.

## Installation après la campagne actuelle

Depuis la racine du projet :

```sh
python3 data_mcc/updates/structural-reductions/install.py --check
python3 data_mcc/updates/structural-reductions/install.py
```

Le premier appel vérifie sans installer. Le second installe les 13 fichiers du
[manifeste](manifest.json), compile `bin/mcc.exe` et lance les tests MCC.
Si un fichier a changé entre-temps, l'installation s'arrête avant toute écriture.
Le [patch](changes.patch) est consultable ; [payload.zip](payload.zip) contient
les sources vérifiées. La sauvegarde se trouve dans
`data_mcc/runs/structural-reductions-install/`.

## Les quatre réductions

1. **Places constantes.** Une colonne d'incidence nulle prouve que la valeur de
   la place reste égale au marquage initial. Une somme positive non croissante,
   initialement nulle, prouve également que ses places restent vides. Ces places
   n'occupent aucun bit ; leurs conditions d'activation restent vérifiées.
2. **Sommes conservées.** Les composantes conservatrices et les colonnes
   d'incidence opposées fournissent des invariants à coefficients 1. Pour un
   groupe `p + q + r = K`, un compteur est supprimé et reconstruit par
   `r = K - p - q`. Le domaine impose la positivité et les bornes ; le comptage
   exact conserve une représentation unique de chaque marquage.
3. **Groupes exclusifs.** Une recherche déterministe bornée ferme les incidences
   positives avec des places consommatrices. Les groupes découverts et les groupes
   NUPN sont tous vérifiés sur la matrice d'incidence originale. Un groupe dont
   la somme initiale vaut au plus 1 et ne peut croître utilise un code partagé.
   Si la somme vaut toujours exactement 1, le code « vide » est supprimé.
4. **Bornes par place.** Les sommes certifiées donnent une borne propre à chaque
   place ; leur minimum est retenu lorsque plusieurs certificats s'appliquent.
   Un compteur binaire reçoit les bits nécessaires à sa borne, un compteur
   one-hot les valeurs nécessaires. Les places constantes n'ont aucun compteur.

Par défaut, `--bound auto` exploite les bornes certifiées, y compris celles
supérieures à 1. Sans certificat, la borne de départ reste 1 et un tir sortant du
domaine produit `BOUND_EXCEEDED`. `--bound 1` ou `--bound 7` impose au contraire
ce plafond uniforme ; les preuves peuvent le resserrer. `--reduction none`
permet de retrouver l'encodage antérieur, avec la borne explicite choisie.

Les identifiants des places et transitions restent ceux du modèle original :
les propriétés, les traces et les marquages décodés conservent leur signification.
Les images et prédécesseurs utilisent les compteurs réduits, et les formules
arithmétiques lisent les valeurs reconstruites sans ajouter de variables natives.

La recherche n'est pas exhaustive : 256 graines, groupes découverts de 64 places
maximum et budget de recherche de 50 000 visites de candidats. Les invariants
pondérés généraux ne sont pas calculés. L'absence de preuve conserve les
compteurs ; `discovery_truncated` rend la limitation visible. Le choix des groupes
est glouton et ne prétend pas produire l'encodage minimum.

## Préparer puis filtrer le corpus

Après installation, un modèle peut être inspecté sans construire de BDD :

```sh
_build/default/bin/mcc.exe --analyze chemin/model.pnml --bound auto
```

Le JSON donne les plans binary, one-hot et NUPN, les variables avant/après, les
places constantes, les bornes et les groupes retenus. Les deux copies
présent/suivant sont comprises dans le total. L'encodage NUPN explicite conserve
ses contrôles historiques ; binary et one-hot utilisent les réductions nouvelles.

La préparation globale est distincte des mesures de résolution :

```sh
_build/default/bin/mcc.exe prepare --edition 2026 \
  --report data_mcc/runs/preparation-2026-v3.json
```

Elle travaille séquentiellement, par XML croissants, avec 30 secondes et 2 Gio
par processus. Le rapport contient un index compact et renvoie aux détails par
instance dans un dossier `.details` voisin. Il est écrit atomiquement après
chaque instance ; relancer
la même commande reprend la préparation. Un changement du binaire, du catalogue
ou de la borne exige un nouveau rapport. `--limit 10` permet un premier essai.
Les résultats de préparation ne sont pas des verdicts MCC ni des benchmarks.

La préparation globale et le pilote restent limités aux modèles P/T. Les modèles
colorés figurent avec un statut explicite exigeant un dépliage vérifié. Les
résolutions individuelles colorées bénéficient déjà des réductions après la
conversion, sans modifier la correspondance des propriétés.

Le pilote ne possède plus de filtre `places <= 128`. Avec le rapport, il ne retient
que les encodages admissibles **après** réduction ; un résultat de préparation
inconnu ou un timeout ne devient pas une preuve de dépassement. Sans rapport,
les modèles P/T sont présentés au solveur, qui réduit avant de vérifier sa capacité.
Le rapport partiel est accepté : les instances absentes restent à préparer lors
des essais. La capacité est toujours revérifiée par le solveur.

```sh
_build/default/bin/mcc.exe sweep --edition 2026 --plan 20 \
  --preparation data_mcc/runs/preparation-2026-v3.json

_build/default/bin/mcc.exe sweep --edition 2026 --budget 5m \
  --campaign pilot-2026-v3 \
  --preparation data_mcc/runs/preparation-2026-v3.json

_build/default/bin/mcc.exe sweep --edition 2026 --budget 2h \
  --campaign pilot-2026-v3 \
  --preparation data_mcc/runs/preparation-2026-v3.json
```

Les deux dernières commandes s'exécutent dans le shell avec délégation cgroup
habituel ; voir le [guide des données MCC](../../README.md). Le nom de campagne
change car le solveur a changé. La dernière commande reprend jusqu'à deux heures
cumulées. Le rapport de préparation doit rester identique pendant la campagne.
Les essais restent séquentiels, avec 4 workers, 16 Gio et 30 secondes maximum.

## Vérifications effectuées

```sh
OCAMLPATH=/tmp/mcc-deps/lib dune build bin/mcc.exe
OCAMLPATH=/tmp/mcc-deps/lib dune runtest test_mcc
MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold \
python3 test_mcc/test_converters.py
```

Les comparaisons avec l'interpréteur explicite couvrent les ensembles atteints,
les successeurs et prédécesseurs, les blocages et traces, les stratégies et
relations, les deux encodages, les propriétés et la reconstruction exacte.
Les tests Python couvrent aussi la reprise, les empreintes, le rejeu YAML et le
filtrage d'un modèle de 1 000 places rendu admissible.

Un cycle synthétique de 130 places passe de 260 à **16 variables** ; ses 130 états
sont retrouvés. Les comptes officiels de trois familles sont conservés : Sudoku
2 états, Eratosthenes 32 et ShieldRVt 33. Voir les
[résultats des trois familles](official-reduction-smokes.json).

Sur six petits XML officiels de plus de 128 places inspectés :

| Modèle | Places | Variables avant | Après | Admissible |
|---|---:|---:|---:|---|
| ShieldIIPt-PT-002B | 143 | 286 | 258 | Non |
| ShieldPPPs-PT-002B | 139 | 278 | 254 | Oui |
| SmartHome-PT-04 | 139 | 278 | 174 | Oui |
| ShieldRVt-PT-003B | 153 | 306 | 278 | Non |
| AutoFlight-PT-05a | 132 | 264 | 218 | Oui |
| DES-PT-05a | 135 | 270 | 260 | Non |

Ces résultats prouvent l'admissibilité de l'encodage, sans annoncer la résolution
de ces gros modèles. Les [mesures détaillées](large-reduction-smokes.json) et le
[bilan de validation](validation.json) sont conservés. Une préparation de tout le
corpus et une nouvelle campagne de mesures restent à lancer après la campagne en
cours ; aucune statistique globale de compression n'est encore annoncée.

Le [README du projet](../../../README.md), le
[rapport MCC](../../REPORT.md) et le
[bilan du pilote précédent](../../PILOT_2026.md) décrivent le contexte existant.
