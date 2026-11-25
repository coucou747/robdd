# MCC : état, résultats et prochaines étapes

Document de référence du moteur MCC local. Il distingue les mesures réalisées
des essais prévus et des validations fonctionnelles. Les détails par essai
restent dans les JSON et CSV sous `data_mcc/runs/`. Dernière mise à jour le
25 novembre 2026 après les essais d’entrelacement des bits.

## Où en sommes-nous ?

Le dépôt contient un solveur ROBDD pour les réseaux de Petri P/T et une voie de
conversion vérifiée pour plusieurs modèles colorés. Le moteur sait traiter les
examens MCC StateSpace, ReachabilityDeadlock, génériques, Reachability, CTL et
LTL. Les bornes automatiques s’agrandissent à partir des témoins de débordement.
`StateSpace` ferme exactement l’ensemble des états atteignables avant de le
compter. Certains verdicts de propriétés peuvent être établis plus tôt par des
témoins. C68MT accepte jusqu’à 256 variables, temporaires comprises. Le mode
`--implementation table` permet d’explorer des modèles P/T au-delà de cette
capacité après réduction structurelle.

Le corpus 2026 contient 1 953 instances : 1 681 P/T et 272 colorées. Les
campagnes locales couvrent une partie de ce corpus. Les sweeps historiques
utilisaient des essais séquentiels de 30 secondes avec quatre workers et un
cgroup v2 de 16 Gio. Les campagnes ciblées récentes indiquent leur durée, leur
parallélisme et leur profil dans leurs rapports.

### Profil NUPN à masque fixe

Pour un modèle P/T dont les unités NUPN sont certifiées, le profil retenu pour
la campagne ciblée est C68MT, BFS sur la frontière, l’ordre FORCE et
`--relation groups-fixed-mask --relation-group-divisor 4`. Le moteur forme les
mêmes groupes que `groups` à N/4, puis complète chaque relation avec les
égalités courant–suivant nécessaires au masque commun. Il calcule une image
par relation et réunit les images. C68MT conserve ainsi le même contexte de
cache d’`AndExists` entre les groupes et les tours.

| Mesure | Résultat |
|---|---|
| [Comparaison des masques à groupes N/4 identiques](runs/nupn-fixed-mask-900s-v1/summary.json) | FireWire-17 atteint le tour 208 en 304,2 s à masque fixe contre 437,3 s à masques locaux. HealthRecord-17 atteint le tour 96 en 143,5 s contre 205,1 s. Les quatre essais expirent à 15 min. Le pic mémoire de FireWire passe de 8,19 à 11,60 Gio. |
| [Comparaison avec la relation globale](runs/nupn-global-cache-900s-v1/summary.json) | La relation globale contient 3 159 nœuds sur FireWire-17 et 5 672 sur HealthRecord-17. Le masque reste fixe et l’exploration atteint davantage de tours qu’avec N/4 à masques locaux. Les quatre essais expirent à 15 min. |
| [Plafonds de fusion avec masques locaux](runs/healthrecord16-group-limits-900s-v1/comparison.json) | HealthRecord-16 termine en 821,5 s à N/4 et 873,1 s à N/2. Les deux profils trouvent exactement 1 989 873 167 440 états. N/3 et la fusion par écritures identiques expirent à 15 min. Un [essai N/8](runs/healthrecord16-group-limit-eighth-900s-v1/summary.json) expire aussi. |

Pour les modèles au-delà de 256 variables, le pilote Table avec temporaires
partagés a terminé 3 examens sur 28 à 60 s. Dans la comparaison suivante à
120 s, la fusion d’`AndExists` a débloqué la quasi-vivacité de
CircularTrains-096 en 98,6 s. SquareGrid-040204 termine avec les deux versions
autour de 71 s, et la variante fusionnée réduit son pic mémoire de 16 %.
[Pilote Table](runs/table-pilot-shared-v1/summary.json) · [Comparaison AndExists](runs/table-fused-and-exists-v1/summary.json)

La [campagne à masque fixe](runs/nupn-fixed-mask-campaign-v1/summary.json)
ajoute six comptes validés sur douze modèles P/T de onze familles. Elle utilise
deux essais simultanés, avec 15 min et 16 Gio sans swap par modèle.
Solitaire-SqrNC5x5, Anderson-06 et UtahNoC étaient des échecs antérieurs.
FireWire-11, FlexibleBarrier-04b et MedleyA-17 étaient inédits en `StateSpace`
dans l’historique utilisé pour sélectionner le panel. Les deux témoins
HealthRecord terminent en 33,3 s pour le 15 et 764,4 s pour le 16. Les quatre
timeouts sont ErlangenMainframeV2-bP05C05, ShieldRVt-004B, DiscoveryGPU-14b et
NoC3x3-1A. Leurs derniers points de contrôle sont en exploration.
[Plan et références exactes](runs/nupn-fixed-mask-campaign-v1/plan.json)

`--event-groups` règle l’organisation des événements pendant l’exploration.
La fusion des relations avant le calcul d’image se règle avec
`--relation groups-same-write`, `--relation groups` ou
`--relation groups-fixed-mask`. Ces modes de fusion sont actuellement
disponibles avec NUPN et BFS. [Compilation des groupes](../lib_mcc/symbolic.ml)

### Campagnes mesurées

| Campagne | Périmètre | Durée | Essais et résultats |
|---|---|---:|---|
| `pilot-2026-v4` | StateSpace et ReachabilityDeadlock | 8 h | 3 626 essais : 1 708 `SOLVED`, 1 054 `BOUND_EXCEEDED`, 733 `TIMEOUT`, 131 `UNSUPPORTED`. 153 couples distincts résolus. |
| `pilot-2026-v8` | StateSpace et ReachabilityDeadlock | 12 h | 4 130 essais : 1 843 `SOLVED`, 875 `BOUND_EXCEEDED`, 1 184 `TIMEOUT`, 228 `UNSUPPORTED`. 168 couples résolus sur 237 modèles. 103 comparaisons à des références, aucun désaccord. |
| `pilot-2026-other-exams-v1` | 11 examens sur les modèles P/T | 24 h | 6 348 essais : 946 `SOLVED`, 1 276 `BOUND_EXCEEDED`, 2 520 `TIMEOUT`, 1 595 `UNSUPPORTED`, 11 `OUT_OF_MEMORY`. 578 modèles visités. |
| `pilot-2026-bound-adaptive-v1` | 11 examens sur les 116 modèles précédemment en dépassement de borne | 24 h | 3 246 essais : 474 `SOLVED`, 2 673 `TIMEOUT`, 99 `UNSUPPORTED`. 190 couples modèle/examen distincts résolus. |
| [`recovery-2026-9h-v1`](runs/recovery-2026-9h-v1/summary.json) | Anciens échecs et couples P/T inédits | 9 h | 393 essais, 157 `SOLVED` dont 99 anciens échecs et 58 cas inédits, 231 `TIMEOUT`, 5 `OUT_OF_MEMORY`. Les 16 résultats disposant d’une référence concordent avec elle. |
| [`nupn-fixed-mask-campaign-v1`](runs/nupn-fixed-mask-campaign-v1/summary.json) | `StateSpace` sur 12 modèles NUPN | 44 min | 8 `SOLVED` dont 6 nouveaux comptes, 4 `TIMEOUT`. Huit comptes exacts validés contre tedd. |

Les campagnes et leurs essais sont conservés dans `data_mcc/runs/<campagne>/`.
Les nombres d’essais réussis ne sont pas des nombres de couples distincts :
plusieurs configurations peuvent résoudre le même couple.

### Effet mesuré des bornes adaptatives

La comparaison appariée porte sur les 1 276 couples qui avaient tous terminé en
`BOUND_EXCEEDED` avec le profil de base de `pilot-2026-other-exams-v1`. Dans la
nouvelle campagne, le même profil en a résolu **174** ; 1 058 ont expiré et 44
ont atteint la limite de variables. Aucun de ces essais n’a terminé avec le
statut `BOUND_EXCEEDED` : l’agrandissement permet de poursuivre jusqu’à une
solution exacte, une autre limite ou un timeout.

Sur la campagne adaptative complète, **474 essais réussis** correspondent à
**190 couples distincts** et 4 464 verdicts de propriétés. Aucun de ces 474
résultats n’a été comparé à une référence officielle disponible dans le registre
au moment de l’exécution ; aucun désaccord entre profils n’a été détecté. Ils ne
doivent donc pas être présentés comme 474 résultats validés officiellement.

La campagne a essayé trois moteurs sur ce périmètre : BFS frontier (1 276
essais), chaining (1 276) et delta worklist (694). Chaining résout 186 couples,
contre 174 pour BFS frontier : il résout 16 couples où BFS expire, tandis que
BFS en résout 4 où chaining expire. Delta worklist ne résout aucun couple
supplémentaire par rapport à BFS dans cet essai. Les fermetures `block-closure`
et `hierarchical-closure`, BFS reached, les relations globales/partitionnées et
les autres ordres n’ont pas été atteints dans cette campagne ciblée. Ces
comparaisons n’ont qu’un essai par configuration.

Les **2 673 timeouts** dominent les échecs. Le dernier checkpoint persisté
indique `solve` pour 2 322, `properties` pour 261, `prepare` pour 89 et
`count_exact` pour un essai ; ces checkpoints localisent la dernière phase
annoncée, pas le temps exact passé dans cette phase. Les essais réussis ont
consommé environ 1 895 secondes en évaluation des propriétés, 1 507 en
préparation et 615 en résolution. Le pic mémoire cgroup est de **4,18 Gio sur
16 Gio**, sans OOM. Les 99 `UNSUPPORTED` concernent neuf modèles qui demandent
257 à 259 variables, juste au-dessus de la limite C68MT.

Les campagnes v4, v8 et autres examens ont utilisé des versions ou des grilles
différentes. Leurs nombres ne peuvent pas être additionnés pour annoncer un
score global. Le sweep adaptatif ciblait 116 modèles P/T. L’adaptateur BenchKit a été testé
localement, mais le kit officiel n’a pas été exécuté en VM et aucune soumission
au concours n’a eu lieu. Les métriques secondaires StateSpace non calculées
sont transmises comme `-1`. **Nous n’avons donc pas de score MCC global fiable
et ne pouvons pas encore qualifier le moteur de compétitif au classement.**

Des validations fonctionnelles antérieures ont comparé 103 essais de `v8` à des
références sans désaccord, ainsi que 20 verdicts sur cinq familles colorées et
39 couples P/T. Ces contrôles concernaient leurs versions respectives ; ils ne
remplacent pas la vérification des nouveaux résultats adaptatifs.

## Méthodes qui ont résolu des cas

Les options ci-dessous reprennent les profils des essais cités. Les durées
correspondent aux budgets et binaires de ces essais. Pour rejouer un cas,
prendre sa commande dans le `result.json` indiqué par le rapport et reprendre
le même budget et le mode d’isolation indiqué.

### Encodage binaire réduit, temporaires partagés et BFS local

```text
--implementation c68mt --encoding binary --bound auto --reduction structural
--strategy bfs-frontier --relation local --transition-repr auto --temporaries shared
--order pnml --event-order pnml --event-groups size --group 8 --workers 4 --memory 16GiB
```

C’est le profil qui a fourni 153 succès sur les 333 essais C68MT de la
campagne de rattrapage. Par exemple, TwoPhaseLocking-nC00010vN termine
`StateSpace` en 0,19 s et Parking-208 résout `ReachabilityDeadlock` en 8,29 s.
Le budget par essai figure dans le rapport. [Campagne de rattrapage](runs/recovery-2026-9h-v1/summary.json)

Le moteur prouve des constantes et des invariants linéaires à partir du
marquage initial et des variations de jetons. Il remplace les places
éliminées par des expressions sur les places stockées. Il compacte aussi
les groupes mutuellement exclusifs et code un compteur par son quotient
quand ses variations préservent un reste constant. Le choix des pivots
peut garder une place dont la reconstruction rendrait une garde coûteuse,
à taille ROBDD au plus égale.

Une transition dont les valeurs écrites sont déterminées par sa garde
utilise une affectation directe. Les autres obtiennent un cadre local,
avec un bit temporaire à côté de chaque bit d’état modifié. Les cadres
partagent les mêmes emplacements de travail entre transitions. Le nombre
de temporaires dépend ainsi de la plus large écriture simultanée.
Pour chaque tour de BFS, le moteur calcule les successeurs de la frontière,
réunit ces images et retire les états déjà atteints. La frontière vide
établit le point fixe, puis `StateSpace` compte les affectations exactement.
[Réduction et cadres](../lib_mcc/layout.ml) · [Images et parcours](../lib_mcc/symbolic.ml)

### Repli Table au-delà de 256 variables

Reprendre le profil binaire précédent avec `--implementation table --workers 1`.
Les deux moteurs appliquent le même réducteur structurel. Lors d’une
image, Table calcule `∃x (S(x) ∧ R(x,y))` par une
récursion fusionnée qui choisit entre construire le nœud courant et réunir
ses deux branches si la variable est quantifiée. Cela évite de matérialiser
la conjonction complète avant la projection.

La campagne de rattrapage a obtenu quatre succès sur 60 essais Table,
dont JoinFreeModules-0050 en 39,36 s. Dans la comparaison appariée à
120 s, la fusion a débloqué `QuasiLiveness` sur CircularTrains-096 en
98,6 s. SquareGrid-040204 réussit avec les deux versions et utilise 16 %
de mémoire en moins dans la version fusionnée.
[Comparaison Table](runs/table-fused-and-exists-v1/summary.json) · [Implémentation](../lib/robdd/table.ml)

### NUPN certifié, ordre FORCE et groupes à masque fixe

```text
--exam StateSpace --implementation c68mt --encoding nupn --bound auto
--strategy bfs-frontier --order force --relation groups-fixed-mask
--relation-group-divisor 4 --group 8 --workers 4 --memory 16GiB --timeout 900
```

Ce profil a fourni huit comptes vérifiés contre tedd sur douze modèles,
dont six nouveaux pour le panel. HealthRecord-16 termine en 764,4 s
avec 1 989 873 167 440 états. Le profil a aussi débloqué Anderson-06 en
41,2 s, UtahNoC en 69,8 s et Solitaire-SqrNC5x5 en 300,9 s.
[Campagne et comptes exacts](runs/nupn-fixed-mask-campaign-v1/summary.json)

Le moteur vérifie l’exclusivité de chaque unité NUPN et représente ses
places par un code unique, avec un code pour l’unité vide. FORCE déplace
chaque unité vers la moyenne des centres des transitions qui l’utilisent.
Il accepte une nouvelle permutation quand la somme des étendues des
transitions diminue.

Le regroupement commence par les écritures identiques. Il prend ensuite
le groupe de plus petit support et cherche celui qui lui ajoute le moins
de variables. Il fusionne si le support de l’union tient dans `N/4`,
où `N` est le nombre de variables d’état. Chaque alternative garde
inchangées les variables supplémentaires de son cadre. Le mode à masque
fixe complète chaque groupe au cadre d’écriture commun, de façon à
réutiliser le même masque de quantification pour tous les appels à
`AndExists`. Les relations restent distinctes. À chaque tour, le moteur
réunit leurs images et les renomme une fois après l’union.
[Ordre FORCE](../lib_mcc/nupn.ml) · [Fusion des relations](../lib_mcc/symbolic.ml#L741)

### Chaining, bornes adaptatives et relation globale

Pour **chaining**, reprendre le profil binaire avec
`--strategy chaining --relation local --temporaries auto --timeout 30`.
Un balayage applique chaque transition à l’ensemble atteint enrichi par
les transitions précédentes. Les états ajoutés peuvent ainsi servir dans
le même tour. Les balayages s’arrêtent quand un tour complet n’ajoute
aucun état. Avec `--bound auto`, un témoin de débordement sur une place
non certifiée agrandit son domaine et le solveur relance l’essai avec
les nouvelles bornes. Sur le panel apparié des anciens dépassements de
borne, chaining résout 186 couples modèle/examen, contre 174 pour BFS,
avec 16 succès propres à chaining et quatre propres à BFS.
[Exemple StableMarking](runs/pilot-2026-bound-adaptive-v1/trial-ad138cfb8d6bba52162b0507/result.json) · [Boucle d’adaptation](../lib_mcc/solver.ml)

Le profil historique **BFS sur l’atteint avec une relation globale**
utilisait `--strategy bfs-reached --relation global --encoding binary
--order pnml --event-order pnml --event-groups support --group 8
--transition-repr auto --batch-limit 64 --workers 4 --timeout 30
--memory 16GiB`, avec C68MT et les bornes automatiques. Le moteur
complète chaque transition par les égalités courant–suivant des places
inchangées et prend la disjonction des relations. Une seule image par
tour s’applique alors à l’ensemble atteint. Ce profil termine
CircadianClock-000100 en 3,15 s et FireWire-01 en 8,28 s dans le pilote
historique. Sur CSRepetitions-03, c’est la variante `bfs-frontier` avec
la même relation globale qui termine, en 25,30 s.
[Pilote des stratégies](runs/solve-strategies-v7/observations.json) · [Options du pilote](../analysis_mcc/benchmark_solve_strategies.py)

### Entrelacement des bits pour les gardes affines

Reprendre le profil Table local et remplacer `--order pnml` par
`--order bit-interleaved`. Les deux essais utilisent `--exam StateSpace
--timeout 120 --memory 16GiB` et un cgroup par modèle. Le mode
entrelacé visite les bits de même poids de tous les champs avant de
passer au poids inférieur. Dans chaque cadre de transition, les bits
temporaires sont accolés aux bits d’état qu’ils copient. Les pivots et
le nombre de variables sont identiques pour les deux ordres.

La compilation affine parcourt les bits dans l’ordre des variables.
Elle mémorise les seuils restants, utilise la somme maximale des poids
restants pour élaguer les cas triviaux et leur PGCD pour réunir des
seuils équivalents. Entrelacer les poids change les sommes partielles
que cette récursion doit distinguer. Les deux modèles passent la
préparation avec l’ordre entrelacé et expirent pendant l’exploration.

| Modèle | Variables | Événements terminés avec PNML | Événements terminés avec entrelacement | Dernier tour annoncé |
|---|---:|---:|---:|---:|
| CloudOpsManagement-20480by10240 | 288 | 0 | 29 en 0,37 s | 16 |
| CircularTrains-192 | 863 | 165 | 192 en 59,25 s | 3 |

[Témoin PNML](runs/guard-aware-pivots-v1/summary.json) · [Essai entrelacé](runs/bit-interleaved-120s-v1/summary.json)

## Quoi faire ensuite ?

1. **Mesurer le travail restant après le renommage par tour.** Le profil
   à masque fixe réunit désormais les images dans leur cadre de sortie
   commun avant de les renommer. À quatre minutes, le temps mesuré du
   renommage passe de 58,9 à 14,9 s sur Erlangen et de 85,4 à 15,5 s sur
   NoC3x3-1A. Erlangen atteint le tour 64 en 195,2 s lors du nouvel essai
   contre 166,9 s auparavant. NoC3x3 avance jusqu’au relevé du tour 27
   contre 26. Les deux modèles expirent encore. Comparer les autres
   opérations à travail égal sur ces cas.
   [Profilages initiaux](runs/mcc-targeted-profiles-v1/summary.json) · [Renommage par tour](runs/nupn-rename-once-240s-v1/summary.json)
2. **Tester un changement à la fois sur les cas profilés.** Comparer au
   profil actuel sous les mêmes limites de 15 min et 16 Gio. Garder
   HealthRecord-15 et -16 comme témoins avec des comptes exacts. Élargir
   ensuite le panel pour mesurer les nouveaux cas résolus, le temps total
   et le pic mémoire sur d’autres familles.
3. **Profiler l’exploration après entrelacement.** L’ordre PNML bloque
   dans les gardes de `Wsr3Started` sur CloudOps et de `F62` sur
   CircularTrains-192. Le choix de pivots selon les gardes a conservé les
   reconstructions sur ces deux modèles. L’entrelacement débloque leur
   compilation. Sur CircularTrains, la construction des prédicats prend
   encore 56,6 s. Mesurer le coût des images, des renommages de cadres et
   de la croissance de la frontière pour comprendre le nouveau blocage.
   [Profilages ciblés](runs/mcc-targeted-profiles-v1/summary.json) · [Essai entrelacé](runs/bit-interleaved-120s-v1/summary.json)
4. **Mesurer le niveau au MCC.** Préparer une exécution avec le BenchKit
   officiel sur un panel représentatif de familles P/T et colorées.

### Diagnostic : dix timeouts avec une heure par essai

Le plan [`timeout-extension-1h.json`](analysis/pilot-2026-other-exams-v1/timeout-extension-1h.json)
reprend dix essais `TIMEOUT` de la campagne adaptative, avec exactement les
mêmes options et une limite individuelle de 3 600 secondes. Il couvre dix
familles : huit cas dont le dernier checkpoint était la résolution, un cas en
évaluation des propriétés et un en préparation. Les essais sont séquentiels,
avec 4 workers et cgroup v2 de 16 Gio ; durée maximale totale des workers :
10 heures.

La campagne a terminé ses dix essais en environ 5 h 43. Bilan de 4 `SOLVED`,
2 `TIMEOUT` et 4 `UNSUPPORTED`. Le budget d’une heure servait à diagnostiquer
la résolution avec les anciens profils. [Rapport du diagnostic](runs/timeout-extension-1h-v1/summary.json)

Depuis le shell cgroup délégué décrit ci-dessus, vérifier puis lancer :

```sh
python3 analysis_mcc/run_timeout_extensions.py --dry-run

python3 analysis_mcc/run_timeout_extensions.py --budget 11h
```

Le budget de 11 heures laisse une heure d’orchestration en plus des dix limites
de worker. La campagne `timeout-extension-1h-v1` reprend les essais déjà
terminés si elle est interrompue et n’écrit aucune sélection YAML. Le bilan et
les journaux sont dans `data_mcc/runs/timeout-extension-1h-v1/`. Modifier le
plan ou le binaire exige un nouveau nom de campagne.

## Comment reprendre, tester et analyser

### Reprendre la campagne sans refaire les essais terminés

Le budget est cumulatif : `48h` signifie 48 heures au total, donc jusqu’à
24 heures supplémentaires après le budget déjà consommé. Garder le même nom,
les mêmes examens, le même manifeste et le même binaire. Le sweep ignore les
clés déjà inscrites dans `campaign.json` et reprend les essais inachevés.

La commande doit être lancée depuis le shell qui dispose du cgroup v2 délégué.
Pour en ouvrir un sous systemd (Linux avec systemd 254 ou plus récent) :

```sh
systemd-run --user --pty --collect \
  --property=Delegate=memory \
  --property=DelegateSubgroup=supervisor \
  /bin/bash
```

Dans ce shell, depuis la racine du dépôt :

```sh
mcc_group=$(awk -F: '$1=="0" {print $3}' /proc/self/cgroup)
export MCC_CGROUP_ROOT="/sys/fs/cgroup${mcc_group%/supervisor}"
printf '+memory\n' > "$MCC_CGROUP_ROOT/cgroup.subtree_control"
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba

_build/default/bin/mcc.exe sweep \
  --edition 2026 \
  --budget 48h \
  --campaign pilot-2026-bound-adaptive-v1 \
  --exam-first \
  --instances-file data_mcc/analysis/pilot-2026-other-exams-v1/bound-exceeded-models.txt \
  --exams OneSafe,StableMarking,QuasiLiveness,Liveness,UpperBounds,ReachabilityCardinality,ReachabilityFireability,CTLCardinality,CTLFireability,LTLCardinality,LTLFireability
```

Ne pas modifier `references.json`, le catalogue, les scripts de campagne ou le
binaire avant cette reprise : leur identité est vérifiée contre l’état déjà
enregistré. Les résultats courants sont dans
`data_mcc/runs/pilot-2026-bound-adaptive-v1/campaign.json` et `trial-*/`.

### Installer, compiler et lancer les tests MCC

```sh
opam install . --deps-only --locked
eval "$(opam env)"
dune build bin/mcc.exe
dune runtest test_mcc

MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold \
python3 test_mcc/test_converters.py
```

Résolution directe d’un modèle :

```sh
dune exec bin/mcc.exe -- data_mcc/fixtures/cycle.pnml \
  --exam StateSpace --strategy bfs-frontier --workers 4 \
  --memory 16GiB --timeout 30
```

### Rejouer le profil NUPN à masque fixe

Commande de résolution directe pour un modèle du panel.

```sh
_build/default/bin/mcc.exe \
  data_mcc/corpus/2026/HealthRecord-PT-15/HealthRecord-PT-15/model.pnml \
  --exam StateSpace --bound auto --implementation c68mt \
  --encoding nupn --order force --strategy bfs-frontier \
  --relation groups-fixed-mask --relation-group-divisor 4 \
  --workers 4 --memory 16GiB --timeout 900
```

Le [lanceur de la campagne ciblée](runs/nupn-fixed-mask-campaign-v1/benchmark.py)
enregistre le binaire, le plan, l’isolation cgroup et la comparaison aux comptes
exacts de tedd. Pour comparer des temps, reprendre cette isolation. La
[commande exacte de chaque essai](runs/nupn-fixed-mask-campaign-v1/summary.json)
est accessible via son `result_path`.

### Analyser une campagne terminée

L’analyseur produit `report.json`, `next_trials.json` et `trials.csv`, sans créer
un README par campagne :

```sh
python3 analysis_mcc/analyze_campaign.py \
  --campaign data_mcc/runs/pilot-2026-bound-adaptive-v1 \
  --output /tmp/mcc-bound-adaptive-analysis
```

### Acquisition du corpus et examen coloré

```sh
dune exec bin/mcc.exe -- fetch --edition 2026
dune exec bin/mcc.exe -- index --edition 2026
dune exec bin/mcc.exe -- list --edition 2026

export MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold
dune exec bin/mcc.exe -- data_mcc/fixtures/colored-bindings.pnml \
  --exam Liveness --workers 1
```

`--bound auto` agrandit les seules places ayant débordé ; `--bound N` reste une
limite stricte. Les états sont comptés exactement. Les statuts de fin sont
`SOLVED`, `UNSUPPORTED`, `TIMEOUT`, `OUT_OF_MEMORY`, `BOUND_EXCEEDED`,
`INVALID_INPUT` ou `INTERNAL_ERROR`. La limite native reste 256 variables ; les
modèles plus grands ne sont pas tronqués.

Pour la conception détaillée des moteurs ROBDD, voir la
[spécification algorithmique](../mcc_algorithms.md). Pour les résultats
traçables, utiliser `data_mcc/runs/`, `data_mcc/references.json`, les rapports
JSON et les manifests de campagne ; ce document reste le seul résumé Markdown
de l’état MCC.
