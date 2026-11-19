# Préparation Petri optimisée — v6

L'optimisation est intégrée et le binaire recompilé. Les anciennes campagnes
et leurs YAML sont conservés. Le [bilan des confirmations v5](confirmation-2026-v5-report.json)
reste disponible comme référence.

## Coût identifié

Le profilage séparait réduction structurelle, ordre des variables, plan des
copies, construction des champs, domaine, marquage initial et transitions.
Sur Kanban-PT-00005 et Diffusion2D-PT-D05N010, les transitions occupaient environ
25 et 22 secondes de préparation, contre moins de trois millisecondes pour
l'analyse structurelle et le plan des variables.

Les groupes conservés ont une somme certifiée `p + q + … = K`. Un compteur est
éliminé et reconstruit à partir des autres. Le compilateur construisait cependant
son expression sur les variables temporaires, puis son équation de mise à jour
pour chaque transition. Cette équation était redondante sur les marquages valides.

Le compilateur utilise désormais les mises à jour des seuls compteurs stockés.
Les compteurs inchangés gardent leurs égalités de bits. La valeur future du
compteur éliminé découle de la somme conservée et des variations des autres.
Les tests d'activation, les prédicats de débordement et la validité des codes
one-hot et exclusifs sont conservés. Les affectations directes n'entraînent plus
la construction d'une relation qui serait ensuite jetée.

L'équivalence concerne les marquages valides du domaine d'encodage. Les images
et préimages publiques continuent à imposer ce domaine. Il ne s'agit pas de
supprimer arbitrairement des gardes ni de changer la borne des places.

## Mesures avant/après

Trois répétitions par version, processus neufs, exécution séquentielle avec
alternance avant/après, même modèle et même profil BFS global : 4 workers,
16 Gio d'espace d'adressage, limite native de 12 Gio, délai de 60 secondes pour
observer les deux versions sans tronquer les mesures.

| Modèle | Préparation avant, médiane | Après, médiane | Rapport avant/après |
|---|---:|---:|---:|
| Kanban-PT-00005 | 28,38 s | 1,69 s | **16,8×** |
| Diffusion2D-PT-D05N010 | 24,98 s | 2,59 s | **9,6×** |

Les 12 calculs donnent les mêmes nombres exacts d'états et de blocages, avec les
mêmes variables : Kanban 2 546 432 états, Diffusion2D 131 128 140 états ; aucun
blocage dans ces deux modèles. Les médianes et dispersions figurent dans les
[mesures JSON](preparation-optimization.json). Ce sont des validations locales
sous RLIMIT_AS, distinctes des mesures cgroup éligibles à une sélection MCC.

Deux [essais supplémentaires du profil local par défaut](preparation-optimization-smokes.json)
se terminent en 6,11 s et 11,73 s, avec les mêmes résultats. Il s'agit d'un seul
essai par modèle ; ces temps ne sont pas des médianes de comparaison.

## Confirmation cgroup terminée

Les 48 essais de `confirm-2026-v6` sont terminés, avec trois répétitions de
chaque profil sur huit couples modèle/examen : **30 SOLVED et 18 TIMEOUT**, contre
21 et 27 dans v5. La campagne dure 912,21 secondes, contre 1 217,99 secondes
précédemment (25,1 % de temps en moins pour ce plan).

| Profil alternatif | Temps complet médian v5 | Temps complet médian v6 |
|---|---:|---:|
| Diffusion2D, BFS global | 26,28 s (3/3 réussites) | 3,34 s (3/3) |
| Kanban, BFS global | 28,21 s (2/3 réussites) | 2,66 s (3/3) |
| HexagonalGrid, chaining | 6,39 s (3/3 réussites) | 2,14 s (3/3) |

La médiane v5 de Kanban ne porte que sur les deux succès ; le troisième essai
était un timeout. Elle ne constitue donc pas une comparaison complète sur trois
répétitions. Les rôles `baseline` et `alternative` de v6 comparent deux profils
sur le même nouveau solveur ; les colonnes ci-dessus comparent les versions.

Les 30 succès sont cohérents entre profils et avec les résultats v5 disponibles.
Chaque essai utilise cgroup-v2 ; une seule empreinte des sources est observée et
le binaire conservé correspond à l'empreinte de campagne. Aucun désaccord ni
erreur interne n'est observé. Ces cas ne disposent pas de vérification par une
référence officielle : la concordance historique ne la remplace pas. Les YAML
ne sont pas modifiés par cette confirmation.

La dernière phase annoncée des 18 timeouts est `solve` pour 10 essais,
`count_exact` pour 7 et `diagnostics` pour 1. Aucun ne reste en préparation.
Ces checkpoints désignent la phase en cours, sans fournir son coût isolé ni
prouver à eux seuls un verdict complet. SupplyChain échoue encore au délai de
30 secondes avec les deux profils. Le prochain travail ciblé peut donc porter
sur le comptage exact et les diagnostics de fin, puis sur les profils dont la
résolution reste trop longue.

Le [rapport v6 audité](confirmation-2026-v6-report.json) conserve les empreintes,
les distributions et la comparaison au [rapport v5](confirmation-2026-v5-report.json).

## Diagnostic des prochaines limites de temps

Chaque résultat symbolique réussi contient désormais `result.preparation`, avec
le temps des sous-étapes. Les coûts globaux restent dans `result.timings`.

Quand un worker est supervisé, il écrit aussi `progress.json` atomiquement à
chaque changement de phase, sans comptage d'états ni instrumentation par
itération. Le superviseur conserve ce dernier checkpoint dans `last_progress`,
y compris si le worker est tué par le timeout ou la mémoire. Exemple :

```json
{"phase":"prepare","step":"events","elapsed_seconds":1.25}
```

Ce checkpoint indique la dernière étape annoncée. Il n'établit aucun verdict :
un worker tué reste `TIMEOUT` ou `OUT_OF_MEMORY`, même si un checkpoint existe.

## Vérifications et reproduction

Les tests différentiels comparent tous les moteurs à l'oracle explicite, en
binary et one-hot, avec les relations locales, partitionnées et globales. Un
nouveau test vérifie chaque image et préimage de chaque transition sur tous les
marquages valides d'un groupe conservé, y compris des marquages inatteignables.
Un autre test impose une borne explicite inférieure au total conservé et vérifie
que le débordement du compteur éliminé est toujours signalé. Les tests de traces
et de comptage exact sont conservés.
Les tests de supervision vérifient qu'un worker tué laisse un diagnostic, jamais
un faux résultat complet. Le pilote de benchmark tue et récupère son worker si
l'utilisateur interrompt le test.

```sh
OCAMLPATH=/tmp/mcc-deps/lib dune build @all
OCAMLPATH=/tmp/mcc-deps/lib dune runtest test_mcc
python3 -m unittest discover -s analysis_mcc -p 'test_*.py'

MCC_SPOT=/tmp/mcc-deps/spot/bin/ltl2tgba \
MCC_UNFOLDER=/tmp/mcc-deps/mcc-unfold \
python3 test_mcc/test_converters.py

# Refaire les mesures locales ; les exécutables et sources avant/après
# de cette expérience sont conservés dans le répertoire runs indiqué.
python3 analysis_mcc/benchmark_preparation.py \
  --run-dir data_mcc/runs/preparation-opt/recheck \
  --output data_mcc/preparation-optimization-recheck.json
```

Pour confirmer les effets avec les cgroups du terminal utilisateur, le pilote
existant est disponible avec un **nouveau nom** de campagne :

```sh
python3 analysis_mcc/run_confirmations.py \
  --campaign confirm-2026-v6 --budget 1h
```

La nouvelle version change l'identité du solveur. Pour une campagne générale,
générer `preparation-2026-v6.json` et utiliser `pilot-2026-v6`, sans écraser les
rapports ni les mesures v4/v5. Les anciens chiffres d'admission restent ceux de
leurs versions respectives.
