# Diagnostic C68 : pourquoi Böck est plus lent ici ?

Deux exécutions instrumentées supplémentaires, séquentielles, sans test ni compilation concurrente lancés par cet agent. Ces mesures de diagnostic sont distinctes des quatre exécutions du rapport comparatif. Même problème 5×4, alignement 4, gravité, deux copies, Morton, sans canonisation, CPU 8–11, budget natif 2 Gio, plafond virtuel 4 Gio et délai de 90 s. L’instrumentation ajoute du travail : ces temps servent à localiser le coût, pas à remplacer les temps de la campagne.

| Phase | Classic (s) | Böck (s) |
|---|---:|---:|
| construction | 0.189 | 0.212 |
| exploration avant négamax | 2.907 | 6.259 |
| négamax | 18.176 | 20.960 |

La construction des formules représente moins de 1 % du temps. Le surcoût se situe dans les opérations répétées sur les ROBDD, surtout pendant l’exploration.

| Compteur ou primitive | Classic | Böck |
|---|---:|---:|
| exploration avant négamax : appels récursifs AND | 3531987 | 6583697 |
| exploration avant négamax : temps and_exists (s) | 1.209976 | 3.614087 |
| négamax : appels récursifs AND | 14118332 | 16353116 |
| négamax : temps and_exists (s) | 7.162267 | 9.807121 |

Les appels de haut niveau sont identiques pendant ces phases (20 images directes puis 42 préimages). En revanche, l’exploration Böck déclenche environ 86 % d’appels récursifs AND supplémentaires. La baisse du nombre de variables n’entraîne donc pas une baisse du travail parcouru.

Le code fournit une explication structurelle plausible : Classic lit la couleur directement dans les deux bits de la case. Avec Böck, une pièce exige un test de couleur et un test d’occupation ; ce dernier est le OU des bits strictement au-dessus. Un coup modifie deux hauteurs adjacentes (ancienne et nouvelle sentinelles). Les dépendances entre variables changent donc malgré le maintien de l’ordre spatial Morton.

Particularité vérifiée sur 5×4 : dans l’ordre Morton actuel, les cinq bits de la ligne supplémentaire y=4 sont tous placés après les vingt bits des cases physiques. Ces bits signalent notamment le remplissage des colonnes et interviennent dans les tests d’occupation. Un ordre regroupant les bits de chaque colonne, sentinelle comprise, constitue une piste à mesurer ; ce profil seul ne prouve pas que le placement de cette ligne est la cause du ralentissement.

Le compteur final de nœuds vivants ne permet pas non plus de conclure que tous les diagrammes Böck sont plus gros : il vaut 3353792 pour Classic et 2743839 pour Böck, avec des rotations de caches différentes. Il faudrait mesurer les diagrammes et les allocations par couche pour aller plus loin.

[Sorties et compteurs complets](connect4_encoding_profile.json).
