# MCC : état, résultats et prochaines étapes

Document de référence du moteur MCC local. Il distingue les mesures réalisées
des essais prévus et des validations fonctionnelles. Les détails par essai
restent dans les JSON et CSV sous `data_mcc/runs/` ; les archives, résultats et
scripts sont conservés séparément de ce résumé.

## Où en sommes-nous ?

Le dépôt contient un solveur ROBDD pour les réseaux de Petri P/T et une voie de
conversion vérifiée pour plusieurs modèles colorés. Le moteur sait traiter les
examens MCC StateSpace, ReachabilityDeadlock, génériques, Reachability, CTL et
LTL. Les bornes automatiques s’agrandissent à partir des témoins de débordement ;
le solveur ne renvoie `SOLVED` qu’après fermeture exacte. La capacité de C68MT
reste fixée à 256 variables, temporaires comprises. Une limite dépassée donne
`UNSUPPORTED`, sans troncature.

Le corpus 2026 contient 1 953 instances : 1 681 P/T et 272 colorées. Les
campagnes globales réalisées ne couvrent qu’une partie de ce corpus. Elles
utilisent un processus neuf par essai, un cgroup v2 de 16 Gio, 4 workers et
30 secondes au plus par essai ; les essais sont séquentiels.

### Campagnes mesurées

| Campagne | Périmètre | Durée | Essais et résultats |
|---|---|---:|---|
| `pilot-2026-v4` | StateSpace et ReachabilityDeadlock | 8 h | 3 626 essais : 1 708 `SOLVED`, 1 054 `BOUND_EXCEEDED`, 733 `TIMEOUT`, 131 `UNSUPPORTED`. 153 couples distincts résolus. |
| `pilot-2026-v8` | StateSpace et ReachabilityDeadlock | 12 h | 4 130 essais : 1 843 `SOLVED`, 875 `BOUND_EXCEEDED`, 1 184 `TIMEOUT`, 228 `UNSUPPORTED`. 168 couples résolus sur 237 modèles. 103 comparaisons à des références, aucun désaccord. |
| `pilot-2026-other-exams-v1` | 11 examens sur les modèles P/T | 24 h | 6 348 essais : 946 `SOLVED`, 1 276 `BOUND_EXCEEDED`, 2 520 `TIMEOUT`, 1 595 `UNSUPPORTED`, 11 `OUT_OF_MEMORY`. 578 modèles visités. |
| `pilot-2026-bound-adaptive-v1` | 11 examens sur les 116 modèles précédemment en dépassement de borne | 24 h | 3 246 essais : 474 `SOLVED`, 2 673 `TIMEOUT`, 99 `UNSUPPORTED`. 190 couples modèle/examen distincts résolus. |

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
score global. La dernière campagne ciblait 116 modèles P/T ; les modèles
colorés n’ont pas été couverts par ce sweep. L’adaptateur BenchKit a été testé
localement, mais le kit officiel n’a pas été exécuté en VM et aucune soumission
au concours n’a eu lieu. Les métriques secondaires StateSpace non calculées
sont transmises comme `-1`. **Nous n’avons donc pas de score MCC global fiable
et ne pouvons pas encore qualifier le moteur de compétitif au classement.**

Des validations fonctionnelles antérieures ont comparé 103 essais de `v8` à des
références sans désaccord, ainsi que 20 verdicts sur cinq familles colorées et
39 couples P/T. Ces contrôles concernaient leurs versions respectives ; ils ne
remplacent pas la vérification des nouveaux résultats adaptatifs.

## Quoi faire ensuite ?

1. **Poursuivre la comparaison des moteurs** sur les 116 modèles déjà ciblés.
   Cette campagne n’a pas atteint la majorité des moteurs et réglages. La
   prolonger permet de reprendre à la première configuration inachevée, sans
   relancer les 3 246 essais terminés.
2. **Lancer le diagnostic des dix timeouts à une heure** décrit ci-dessous.
   Il dira quels cas précis aboutissent avec davantage de temps, sans généraliser
   ce résultat à l’ensemble du corpus.
3. **Vérifier les résultats résolus avec les références officielles** lorsque
   le CSV MCC fournit une réponse comparable. Faire cette importation après la
   reprise : modifier `references.json` avant celle-ci invaliderait l’identité
   de campagne.
4. **Réduire les timeouts de résolution et de formules**, puis étudier le coût
   des reprises de borne. La campagne a enregistré 77 647 agrandissements au
   total, avec une médiane de 23 par essai ; une stratégie de croissance plus
   efficace ou des bornes initiales mieux informées pourrait réduire le travail
   répété, sans jamais perdre la garantie d’exactitude.
5. **Étudier les neuf modèles proches de 256 variables** pour voir si des
   réductions peuvent les faire entrer dans la limite sans augmenter celle-ci.
6. **Élargir la validation au concours** : davantage de modèles P/T, les modèles
   colorés et une exécution du BenchKit officiel avant toute estimation de score.

### Diagnostic : dix timeouts avec une heure par essai

Le plan [`timeout-extension-1h.json`](analysis/pilot-2026-other-exams-v1/timeout-extension-1h.json)
reprend dix essais `TIMEOUT` de la campagne adaptative, avec exactement les
mêmes options et une limite individuelle de 3 600 secondes. Il couvre dix
familles : huit cas dont le dernier checkpoint était la résolution, un cas en
évaluation des propriétés et un en préparation. Les essais sont séquentiels,
avec 4 workers et cgroup v2 de 16 Gio ; durée maximale totale des workers :
10 heures.

C’est une mesure de diagnostic, **pas une exécution dans la limite de temps du
concours** : le kit MCC local impose par défaut 30 secondes. Un résultat qui
termine après 30 secondes indique un potentiel de résolution, pas un succès en
conditions de score. Un timeout après une heure ne prouve pas que le réseau est
non borné.

Depuis le shell cgroup délégué décrit ci-dessus, vérifier puis lancer :

```sh
python3 analysis_mcc/run_timeout_extensions.py --dry-run

python3 analysis_mcc/run_timeout_extensions.py --budget 11h
```

Le budget de 11 heures laisse une heure d’orchestration en plus des dix limites
de worker. La campagne `timeout-extension-1h-v1` reprend les essais déjà
terminés si elle est interrompue et n’écrit aucune sélection YAML. Le bilan et
les journaux seront dans `data_mcc/runs/timeout-extension-1h-v1/`. Modifier le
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
