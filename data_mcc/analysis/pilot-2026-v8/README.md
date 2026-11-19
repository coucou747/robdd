# Analyse de la campagne MCC `pilot-2026-v8`

## Résumé

La campagne a consommé le budget de 12 heures et enregistré 4 130 essais sur 237 instances. Elle a établi au moins un résultat `SOLVED` pour 168 couples instance/examen. Les résultats concernent les examens `StateSpace` et `ReachabilityDeadlock`.

| Statut | Essais | Part |
|---|---:|---:|
| `SOLVED` | 1 843 | 44,6 % |
| `TIMEOUT` | 1 184 | 28,7 % |
| `BOUND_EXCEEDED` | 875 | 21,2 % |
| `UNSUPPORTED` | 228 | 5,5 % |

La campagne s’est terminée avec `budget_exhausted`, sans erreur d’infrastructure. Les 4 130 résultats sont isolés par cgroup v2. Aucun `OUT_OF_MEMORY` ni `INTERNAL_ERROR` n’a été observé.

## Résultats par examen

| Examen | `SOLVED` | `TIMEOUT` | `BOUND_EXCEEDED` | `UNSUPPORTED` | Couples instance/examen avec succès |
|---|---:|---:|---:|---:|---:|
| `StateSpace` | 1 326 | 898 | 634 | 219 | 108 / 237 |
| `ReachabilityDeadlock` | 517 | 286 | 241 | 9 | 60 / 117 |

Au total, 354 couples instance/examen ont été essayés ; 168 ont au moins un essai réussi. Pour 186 couples, aucun essai de la grille n’a abouti. Parmi eux, 80 n’ont produit que des timeouts et 50 uniquement des dépassements de borne ; d’autres ont des mélanges de statuts.

## Ce que signifient les échecs

- **1 184 timeouts** : 1 145 sont survenus pendant la résolution, 37 pendant la préparation (18 lors de la préparation des événements, 17 lors de la réduction, 1 pour le layout et 1 pour le chemin legacy), 1 lors du traitement des propriétés et 1 pendant les diagnostics. Le principal besoin immédiat est donc du temps de résolution supplémentaire pour les cas difficiles ; augmenter seulement le budget global fait surtout avancer la couverture, sans donner plus de temps à chaque essai.
- **875 dépassements de borne** : tous signalent `enabled firing leaves the encoded domain`. Ce sont des bornes de marquage trop faibles pour les tirs activés rencontrés, pas des erreurs CPU/RAM. Ces résultats indiquent qu’il faut améliorer l’estimation ou l’extension des bornes, puis relancer ces cas.
- **228 cas non pris en charge** : 174 dépassent la capacité actuelle de 256 variables C68MT après réductions et préparation des mises à jour ; les 54 autres n’ont pas les métadonnées NUPN nécessaires. Ce sont des limites fonctionnelles explicites.
- **Mémoire** : le plus grand RSS relevé est d’environ 6,76 Gio, sous la limite cgroup de 16 Gio. La campagne ne montre pas de saturation mémoire ; son goulot observé est le timeout CPU/temps de résolution.

## Vérification des réponses

103 essais ont été comparés à une référence, sur 10 couples instance/examen. Aucun désaccord n’a été trouvé. Cette vérification est rassurante, mais elle ne couvre qu’une petite part des résultats ; les autres essais ne doivent pas être décrits comme vérifiés par référence.

## Réutilisation des essais antérieurs

Les 4 130 entrées v8 ont chacune un résultat d’essai enregistré : aucun essai n’a été importé depuis une campagne antérieure. Le SHA-256 du solveur v8 est `5b9d83f6176db4a208e004cfbbdafe31119bbcda656fbee9651b75cf69b77a52`. Le binaire disponible actuellement et celui conservé avec `confirm-2026-v7` ont le SHA-256 `d28a9857a5745a4c1ebd8b58da6e2a3dd23f26b29d96c6d3730193ef50f4b82b`. La différence d’empreinte interdit à juste titre de traiter leurs résultats comme preuve d’une exécution avec le même solveur. En outre, aucune clé de configuration exacte de la grille v8 n’a correspondu à l’index de résultats réutilisables calculé avec ce binaire courant.

Correction : l’hypothèse précédente selon laquelle 12 configurations v7 auraient été directement réutilisables dans v8 n’est pas confirmée par les données. La différence de binaire, puis l’absence de correspondance exacte de configuration dans la grille v8, invalident cette hypothèse.

## Comparaison avec les campagnes plus courtes

La campagne v4 avait enregistré 3 626 essais en 8 heures (1 708 `SOLVED`, 1 054 `BOUND_EXCEEDED`, 733 `TIMEOUT`, 131 `UNSUPPORTED`). V8 a couvert plus d’essais et établi davantage de résultats. Ces chiffres ne mesurent pas un gain direct de performance : les versions du solveur, les campagnes et leur sélection d’essais diffèrent.

## Suites recommandées

1. Pour les couples dont tous les essais ont expiré en résolution, exécuter une confirmation ciblée avec un timeout individuel plus long, sans repasser les options déjà réussies.
2. Pour les dépassements de borne, améliorer ou tester séparément l’extension de borne. Éviter de compter ces cas comme des timeouts ou comme des erreurs d’infrastructure.
3. Pour les 174 dépassements de capacité, étudier les encodages et réductions qui diminuent le nombre de variables, puis mesurer précisément les variables auxiliaires requises. Garder les cas au-dessus de 256 explicitement `UNSUPPORTED` tant que la capacité n’a pas changé.
4. Traiter les 54 absences de métadonnées NUPN comme un besoin de données/conversion distinct.
5. Étendre les comparaisons aux références avant de considérer les nouveaux résultats comme suffisamment validés.

Les sources de cette analyse sont [campaign.json](../../runs/pilot-2026-v8/campaign.json) et les `result.json` des essais sous `data_mcc/runs/pilot-2026-v8/`.
