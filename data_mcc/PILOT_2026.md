# Bilan du pilote MCC 2026 — 17 novembre 2026

La campagne `pilot-2026` s’est terminée à son budget global : **7 200,256 secondes**, avec **429 essais** sous cgroup v2. Aucun essai n’a résolu l’examen demandé ; aucune configuration gagnante n’a été sélectionnée.

| Statut | Essais |
| --- | ---: |
| `TIMEOUT` | 219 |
| `UNSUPPORTED` | 210 |
| `SOLVED` | 0 |

Les 210 refus signalent tous que la sûreté des unités NUPN demanderait un certificat plus fort que celui vérifié par l’implémentation. Ils ne prouvent ni que le modèle est impossible à résoudre avec d’autres encodages, ni qu’une propriété est fausse. Aucun verdict n’a pu être confronté aux références lors de cette campagne.

## Cause du manque de résultats

L’ordonnanceur initial choisissait les familles par ordre alphabétique, puis épuisait la grille de configurations d’un examen avant de passer à la suite. Le premier modèle était `ARMCacheCoherence-PT-none` : 87 places, mais **33 676 transitions** et environ 14 Mo de PNML. La préparation des relations de ce modèle rendait déjà les essais de 30 secondes difficiles.

Le budget a été consommé sur ce seul modèle :

- 240 configurations de StateSpace ;
- 189 configurations de ReachabilityDeadlock.

L’isolation et les limites de temps ont fonctionné. L’absence de résultat provient ici d’un défaut de sélection et de répartition des essais dans le pilote, et non d’un échec de mise en place des cgroups. Les journaux, commandes et identifiants de la campagne initiale sont conservés dans `runs/pilot-2026/` ; ses deux sections YAML restent sans configuration sélectionnée.

## Corrections du pilote

La nouvelle version :

1. Classe les modèles avec le nombre de places **et** de transitions, puis leur taille et leur identifiant, de façon déterministe.
2. Teste une configuration de base sur le premier modèle de chaque famille avant toute deuxième configuration ou tout deuxième examen.
3. Parcourt ensuite les rangs de modèle, d’examen et de configuration en diagonale, afin de progresser sur les trois axes sans épuiser la grille d’un seul modèle.
4. Écarte les autres configurations NUPN d’une instance après un refus qui prouve l’incompatibilité de cet encodage. La justification est conservée dans l’état de campagne. Un timeout ne provoque pas cette exclusion.
5. Publie les preuves et sélections YAML après chaque essai, reconstruit ces sélections lors d’une reprise, et compare uniquement les essais de la campagne courante.
6. Imprime un résumé compact : nombre d’essais, statuts, instances visitées et sections sélectionnées. La liste complète reste dans `campaign.json`, et peut aussi être affichée avec `--verbose`.

Une section sans succès reste `no_successful_run` : quelques configurations refusées ne suffisent pas à déclarer tout l’examen non pris en charge.

Les premières tâches planifiées sont désormais StateSpace sur Sudoku, TwoPhaseLocking, ResAllocation, CryptoMiner, SwimmingPool et Eratosthenes, avec des réseaux beaucoup plus petits. Cela ne garantit pas une résolution pour chaque instance ; le but est de ne plus consommer tout le budget avant d’en avoir essayé plusieurs familles.

## Mise à jour colorée

La campagne initiale étant terminée, la mise à jour préparée des examens génériques colorés a été installée, avec sauvegarde des sources précédentes dans `runs/colored-generics-install/`. Les tests MCC et les tests réels de convertisseurs ont été relancés. Les résultats de `pilot-2026` ne sont pas réinterprétés comme des mesures de cette nouvelle version.

La validation antérieure de la mise à jour comprend 20 verdicts colorés sur cinq familles et 39 couples instance/examen P/T, conformes aux références officielles. Voir la [notice de la mise à jour](updates/colored-generics/README.md) et son [compte rendu JSON](updates/colored-generics/validation.json).

## Relance recommandée

Depuis la racine du dépôt, afficher d’abord les tâches sans lancer d’essai ni créer de campagne :

```sh
_build/default/bin/mcc.exe sweep --edition 2026 --plan 20
```

Puis, **dans le terminal disposant du cgroup délégué**, commencer par cinq minutes avec un nouveau nom :

```sh
_build/default/bin/mcc.exe sweep \
  --edition 2026 --budget 5m --campaign pilot-2026-v2
```

Si le bilan court contient des essais `SOLVED`, la même campagne peut être prolongée jusqu’à deux heures cumulées, sans rejouer les configurations déjà terminées :

```sh
_build/default/bin/mcc.exe sweep \
  --edition 2026 --budget 2h --campaign pilot-2026-v2
```

Ne pas reprendre `pilot-2026` avec le nouveau solveur : son empreinte de code et ses conditions d’exécution appartiennent à l’ancienne version. Les campagnes continuent à utiliser 4 workers, 16 Gio par cgroup, 12 Gio de budget natif et au plus 30 secondes par essai. La nouvelle sélection ne promet pas d’explorer toute la grille dans ce budget.

Le pilote parcourt encore les instances P/T admissibles ; les examens colorés sont disponibles par la CLI et validés séparément.
