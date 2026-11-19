# Campagne proposée : examens MCC hors StateSpace/ReachabilityDeadlock

## Périmètre

Cette campagne cible les onze examens restants sur les modèles P/T éligibles :

`OneSafe`, `StableMarking`, `QuasiLiveness`, `Liveness`, `UpperBounds`,
`ReachabilityCardinality`, `ReachabilityFireability`, `CTLCardinality`,
`CTLFireability`, `LTLCardinality` et `LTLFireability`.

Le catalogue local contient actuellement 1 681 modèles P/T sans erreur
d’importation, soit jusqu’à 18 491 couples modèle/examen pour ces onze examens.
Le sweep les exécute d’abord avec le profil de base sur l’ordre small-first,
puis passe aux variantes de stratégie et d’encodage. C’est une campagne de
couverture et de première estimation ; elle ne couvre pas les modèles colorés.

`OneSafe`, `StableMarking`, `QuasiLiveness` et `Liveness` sont les examens
génériques P/T calculés depuis la sémantique interne. Les autres examens utilisent
les XML de propriétés du corpus. Les deux examens LTL nécessitent Spot 2.14.4 ;
la commande ci-dessous lui fournit le chemin local et le solveur vérifie le
digest du binaire et de ses bibliothèques.

## Prévisualisation sans exécution

```sh
_build/default/bin/mcc.exe sweep \
  --edition 2026 \
  --campaign pilot-2026-other-exams-v1 \
  --exam-first \
  --exams OneSafe,StableMarking,QuasiLiveness,Liveness,UpperBounds,ReachabilityCardinality,ReachabilityFireability,CTLCardinality,CTLFireability,LTLCardinality,LTLFireability \
  --plan 22
```

La prévisualisation confirmée alterne les onze examens sur chaque modèle avant
de passer au modèle suivant et indique zéro essai antérieur réutilisable pour
ce plan.

## Lancement proposé

```sh
export MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba

_build/default/bin/mcc.exe sweep \
  --edition 2026 \
  --budget 24h \
  --campaign pilot-2026-other-exams-v1 \
  --exam-first \
  --exams OneSafe,StableMarking,QuasiLiveness,Liveness,UpperBounds,ReachabilityCardinality,ReachabilityFireability,CTLCardinality,CTLFireability,LTLCardinality,LTLFireability
```

La campagne est séquentielle, reprend son état sous le même nom et conserve
les essais terminés. Pour prolonger après une campagne arrêtée au budget, relancer
la même commande en augmentant `--budget` ; la durée est cumulative. Les résultats
antérieurs ne sont importés que si le binaire, le modèle, les propriétés et les
options correspondent exactement. La configuration enregistrée pour cette
campagne doit donc rester identique à la reprise.

Le sweep teste un processus isolé par essai, avec 4 workers, 16 Gio de plafond
cgroup v2, et jusqu’à 30 secondes par essai. Les références officielles seront
comparées quand elles sont disponibles dans le corpus local.

## Étape après la campagne

Importer/valider les références officielles, puis agréger les verdicts par
examen et modèle. Ce résultat donnera une estimation de couverture MCC pour
les modèles P/T. Une estimation du score global nécessitera aussi les examens
sur réseaux colorés et les autres catégories du BenchKit ; cette campagne ne
permet pas à elle seule de conclure sur la compétitivité générale.

## Résultats de la campagne terminée

La campagne a épuisé son budget de 24 heures après **6 348 essais**. Le sweep a
parcouru les onze examens avec un seul profil de base — BFS frontier, relation
locale, encodage binaire, ordre PNML, groupe 8 — avant de passer aux autres
configurations. Il a terminé les onze examens sur **577 modèles**, puis
`OneSafe` sur un 578e modèle. Ce n’est donc pas encore une comparaison de
stratégies.

| Statut | Essais | Lecture |
|---|---:|---|
| `SOLVED` | 946 | Verdicts calculés pour 946 couples modèle/examen |
| `TIMEOUT` | 2 520 | Temps maximal atteint pendant la préparation ou le calcul |
| `BOUND_EXCEEDED` | 1 276 | Borne automatique insuffisante sur 116 modèles, répétée pour les examens |
| `UNSUPPORTED` | 1 595 | Capacité C68MT dépassée sur 145 modèles, répétée pour les examens |
| `OUT_OF_MEMORY` | 11 | Un seul modèle a atteint la limite mémoire, une fois par examen |

Tous les essais ont utilisé cgroup v2. Les 11 OOM concernent
`FamilyReunion-PT-L00100M0010C005P005G002`; le pic cgroup est exactement 16 Gio.
Les 145 modèles `UNSUPPORTED` demandaient de 259 à 20 928 variables, au-delà
de la limite actuelle de 256.

| Examen | Résolus | Essais | Taux résolu |
|---|---:|---:|---:|
| `OneSafe` | 139 | 578 | 24,0 % |
| `StableMarking` | 96 | 577 | 16,6 % |
| `QuasiLiveness` | 92 | 577 | 15,9 % |
| `Liveness` | 129 | 577 | 22,4 % |
| `UpperBounds` | 86 | 577 | 14,9 % |
| `ReachabilityCardinality` | 31 | 577 | 5,4 % |
| `ReachabilityFireability` | 115 | 577 | 19,9 % |
| `CTLCardinality` | 33 | 577 | 5,7 % |
| `CTLFireability` | 95 | 577 | 16,5 % |
| `LTLCardinality` | 64 | 577 | 11,1 % |
| `LTLFireability` | 66 | 577 | 11,4 % |

Les timeouts se répartissent en 1 639 pendant l’exploration, 627 pendant
l’évaluation des propriétés, 252 pendant la préparation, un pendant le parsing
et un pendant les diagnostics. Les examens de cardinalité perdent beaucoup
d’essais lors de l’évaluation des propriétés, en plus du coût de construction
de l’espace d’états.

Les 946 résultats `SOLVED` contiennent **8 296 verdicts de propriété** au total.
47 essais ont été comparés à une référence officielle disponible, sans aucun
désaccord. Cette validation reste limitée à 47 essais ; le nombre calculé n’est
pas un score MCC officiel. Il ne faut pas non plus lire `selected_sections: 946`
comme 946 configurations gagnantes : une seule configuration avait été essayée
par couple.

La campagne établit une première base de couverture sur les examens P/T. Pour
améliorer les résultats, les priorités sont d’augmenter la capacité de variables,
d’obtenir des bornes automatiques sûres plus larges, puis d’optimiser l’évaluation
des propriétés de cardinalité. Le cas OOM doit être traité séparément. Après ces
changements, il faudra exécuter des variantes sur les examens les plus coûteux et
couvrir les modèles colorés avant d’estimer la compétitivité générale.
