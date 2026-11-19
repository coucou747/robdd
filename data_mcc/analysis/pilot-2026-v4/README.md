# Analyse de pilot-2026-v4

3626 essais, 153 couples modèle/examen résolus sur 98 modèles.
Références vérifiées : 78 essais ; désaccords officiels : 0 ; désaccords entre profils : 0.

## Couverture et budget

Examens essayés : `{'StateSpace': 2762, 'ReachabilityDeadlock': 864}`. Examens résolus : `{'ReachabilityDeadlock': 56, 'StateSpace': 97}`.
La campagne ne permet aucune conclusion sur CTL, LTL ou les examens génériques non essayés.

| Statut | Essais | Temps processus (s) | Part du budget global |
|---|---:|---:|---:|
| SOLVED | 1708 | 4843.3 | 16.8 % |
| BOUND_EXCEEDED | 1054 | 651.0 | 2.3 % |
| TIMEOUT | 733 | 22201.5 | 77.1 % |
| UNSUPPORTED | 131 | 192.1 | 0.7 % |

Le résidu hors durée des workers vaut 912.4 s : orchestration, publication des YAML et autres frais. Il ne peut être attribué exclusivement à une de ces opérations.

## Apport des moteurs

Les essais ne sont pas répartis également. Cette table décrit la couverture constatée, sans classement brut de taux de succès.

| Moteur | Essais | Couples résolus | Suppléments aux profils BFS-frontier | Exclusifs parmi les moteurs essayés |
|---|---:|---:|---:|---:|
| bfs-frontier | 2066 | 152 | 0 | 3 |
| bfs-reached | 312 | 143 | 0 | 0 |
| block-closure | 312 | 150 | 1 | 0 |
| chaining | 312 | 148 | 1 | 0 |
| delta-worklist | 312 | 136 | 0 | 0 |
| hierarchical-closure | 312 | 140 | 0 | 0 |

## Comparaisons appariées aux profils initiaux

Même instance/examen, version, ressources et délai complet. `block_support` change aussi le groupement : son effet ne peut être attribué au seul algorithme.
Les ratios sont BFS-frontier / alternative, donc supérieurs à 1 quand l’alternative est plus rapide. La médiane porte sur les succès concordants, avec au moins un des deux temps ≥ 0,1 s ; elle exclut les timeouts. Un seul essai par configuration ne permet pas de conclure statistiquement.

| Profil | Paires | Deux succès | Alternative seule face au timeout BFS | BFS seul face au timeout alternatif | Médiane temps complet | N | Médiane résolution | N |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| block_support | 312 | 144 | 6 | 0 | 1.21 | 132 | 1.38 | 101 |
| chaining | 312 | 143 | 5 | 1 | 1.03 | 132 | 1.25 | 106 |
| delta_worklist | 312 | 136 | 0 | 8 | 0.39 | 127 | 0.22 | 119 |
| frontier_global | 293 | 142 | 7 | 1 | 1.28 | 132 | 2.04 | 99 |
| frontier_partitioned | 293 | 120 | 1 | 23 | 0.28 | 112 | 0.16 | 110 |
| frontier_relation | 293 | 133 | 1 | 10 | 0.71 | 122 | 0.57 | 108 |
| full_set | 311 | 142 | 0 | 1 | 0.93 | 130 | 0.83 | 101 |
| hierarchical | 311 | 139 | 1 | 4 | 0.78 | 128 | 0.58 | 109 |

Les répétitions de dépassements de borne consomment 2.3 % du budget ; améliorer ce point vise surtout la couverture. Les timeouts concentrent le principal enjeu de temps.

Les comparaisons strictes où seul `strategy` change sont conservées séparément dans le JSON. Les contrôles de représentation et de relation ne sont pas des algorithmes supplémentaires.

## Dépassements de borne

Le marquage initial dépasse le domaine dans 918 essais sur 54 modèles. Un tir dépasse ensuite le domaine dans 136 essais sur 9 modèles.
Des détails de préparation sont disponibles pour 57 des 63 modèles concernés.
Places initiales hors borne documentées : 153 sans certificat, 0 avec certificat.

La borne par défaut 1 des places non certifiées peut être inférieure au nombre de jetons initial. Le programme le signale correctement, mais la campagne dépense plusieurs profils sur le même refus initial.
Prochaine correction à vérifier : partir de `max(1, initial)` pour ces places, conserver les plafonds explicitement demandés, recomposer les temporaires et contrôler à nouveau la limite de 256 variables. Cela ne constitue pas une preuve de bornitude ; un tir sortant du domaine doit toujours donner BOUND_EXCEEDED.

Un dépassement lors d’un tir ne démontre pas que le réseau est non borné. Il faut examiner le marquage et les places en cause avant de choisir une borne supérieure.

## Proposition ciblée

Le manifeste `next_trials.json` propose 48 essais de confirmation, soit au plus 24 minutes de délais workers, hors orchestration : trois répétitions de chaque profil sur les gains marginaux retenus.
Aucun de ces nouveaux essais n’a été lancé. Les commandes enregistrées sont celles des workers : elles doivent être supervisées avec cgroup, timeout et journaux avant toute sélection.

Portefeuille exploratoire : BFS-frontier local, BFS-frontier global et block-closure/support couvrent 152 des 153 couples déjà résolus. Ajouter BFS-frontier avec leaf-6/groupe 1 porte cette couverture observée à 153. Ce portefeuille est choisi après observation : il doit être confirmé sur de nouvelles instances.

Priorités :

1. Corriger et tester les bornes initiales par place ; préfiltrer les refus structurels indépendants des moteurs après préparation.
2. Confirmer les gains marginaux sur les mêmes problèmes, puis retenir un petit portefeuille plutôt que répéter toute la grille.
3. Ajouter un marqueur de phase persistant pour les timeouts : les journaux actuels ne permettent pas de répartir leur temps entre parsing, préparation, exploration et comptage.
4. Réserver une partie du prochain budget aux examens encore absents. Ne pas prolonger aveuglément la grille actuelle.

## Phases et ressources

Sur les seuls succès, les temps cumulés sont : préparation 821.0 s, résolution 3692.3 s et comptage exact 74.3 s. Ce constat ne décrit pas les 733 timeouts, dont la phase reste inconnue.
Pic cgroup maximal enregistré : 6.38 Gio sur les 16 Gio autorisés. Ce pic inclut les essais tués. Verdicts OUT_OF_MEMORY : 0.
Les ratios CPU, RSS et mémoire native sont conservés pour les paires concordantes dans le JSON. Le CSV conserve ces mesures par essai. Les timeouts ne sont pas imputés artificiellement à une phase.
Une différence de statut près du délai ne prouve donc pas un gain dû au seul moteur d’exploration. Les exemples ci-dessous proviennent des phases réellement enregistrées.

## Reproduction

```sh
python3 analysis_mcc/analyze_campaign.py --campaign data_mcc/runs/pilot-2026-v4 \
  --output data_mcc/analysis/pilot-2026-v4
python3 -m unittest discover -s analysis_mcc -p "test_*.py"
```

Fichiers : [report.json](report.json) (résultats détaillés et limites), [trials.csv](trials.csv) (mesures par essai), [next_trials.json](next_trials.json) (proposition). Les campagnes, YAML et scripts du solveur restent inchangés.

## Ordres et phases détaillés

Comparaisons à ordre PNML, tous les autres réglages identiques. Les nombres sont des profils appariés, avec parfois plusieurs profils d’un même modèle ; ils ne sont pas des répétitions indépendantes.

| Ordre | Profils appariés | Instances/examens distincts | Ordre seul face au timeout PNML | Médiane temps complet | N |
|---|---:|---:|---:|---:|---:|
| hybrid | 1 | 1 | 0 | — | 0 |
| interaction | 308 | 114 | 6 | 0.92 | 143 |
| leaf-6 | 98 | 96 | 2 | 0.97 | 49 |
| nupn | 239 | 97 | 0 | 1.05 | 99 |

Encodages effectivement essayés : `{'binary': 3617, 'nupn': 9}`. Aucune conclusion n’est tirée sur les encodages absents.

- `Kanban-PT-00005` / StateSpace : prepare 28.62 s, résolution 0.71 s, processus complet 29.86 s. Voir `data_mcc/runs/pilot-2026-v4/trial-fc763ff98a337a247dba8369/result.json`.
- `TriangularGrid-PT-1500` / StateSpace : prepare 24.93 s, résolution 1.98 s, processus complet 27.48 s. Voir `data_mcc/runs/pilot-2026-v4/trial-597defdc7877b46179424b37/result.json`.
- `Diffusion2D-PT-D05N010` / ReachabilityDeadlock : prepare 23.89 s, résolution 0.60 s, processus complet 24.91 s. Voir `data_mcc/runs/pilot-2026-v4/trial-2d391b24760b2d6fcba43e41/result.json`.
- `SupplyChain-PT-00005` / StateSpace : count_exact 13.62 s, résolution 15.15 s, processus complet 29.10 s. Voir `data_mcc/runs/pilot-2026-v4/trial-e85453963903af914ef42611/result.json`.
- `DLCround-PT-03a` / StateSpace : count_exact 3.33 s, résolution 12.73 s, processus complet 16.93 s. Voir `data_mcc/runs/pilot-2026-v4/trial-d2226a038f9ea369b79ffa3d/result.json`.
- `Parking-PT-208` / StateSpace : count_exact 1.94 s, résolution 24.64 s, processus complet 27.28 s. Voir `data_mcc/runs/pilot-2026-v4/trial-2bb72ce6f41edcea702c0d71/result.json`.
