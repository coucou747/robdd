# Puissance 4 : méthodes symboliques

![Temps par phase](connect4_symbolic.svg)

5×4, alignement 4, gravité, `bock-columns`, C68MT, deux copies, aucune canonisation. Quatre workers, 256 segments, CPU 8–11, budget natif 2 Gio, plafond virtuel 4 Gio, délai mural de 90 s par processus. Une seule mesure par configuration, sans échauffement.

Dans le graphique, **« mono » et « colonnes »** indiquent comment sont regroupés les coups légaux dans les relations de transition. Une relation de transition décrit les couples de plateaux « avant un coup / après ce coup » autorisés pour un joueur.

- **Mono** signifie *monolithique* : une seule relation ROBDD par joueur regroupe les coups possibles dans toutes les colonnes. Cela correspond à l’absence de `--col-tables`, donc à `False` dans la colonne « Colonnes » du tableau.
- **Colonnes** signifie que `--col-tables` est activé : une relation ROBDD par colonne et par joueur décrit les coups joués dans cette colonne. Sur ce plateau de largeur 5, cela donne cinq relations par joueur. Chaque relation décrit le plateau entier, y compris les cases qui restent inchangées. Le solveur calcule les successeurs ou les prédécesseurs avec chaque relation séparément, élimine les variables devenues inutiles, puis réunit les ensembles obtenus par un OU. Ce mode correspond à `True` dans le tableau.

Ce choix est indépendant de l’encodage `bock-columns`, qui fixe l’ordre des variables du plateau et reste identique dans les six mesures.

Les **copies 0 et 1** sont deux jeux de variables ROBDD permettant de décrire deux plateaux dans une même relation de transition : le plateau avant un coup et le plateau après ce coup. Elles ne désignent pas les deux joueurs. Un même plateau peut être représenté avec l’un ou l’autre jeu de variables.

Les trois méthodes diffèrent par la façon de gérer ces variables pendant les calculs :

- **`rename`** : chaque couche de positions est stockée avec les variables de la copie 0. Pour calculer les successeurs ou les prédécesseurs, le solveur transfère temporairement un ensemble d’une copie à l’autre en renommant ses variables. Ce renommage préserve l’ordre relatif des variables présentes dans l’ensemble ; c’est le sens de « renommage ordonné ».
- **`swap`** : les couches restent également en copie 0 et les transferts ont lieu aux mêmes endroits que dans `rename`. La primitive utilisée échange simultanément chaque variable de la copie 0 avec sa correspondante de la copie 1 : indices `0↔1`, `2↔3`, etc. Sur un ensemble qui utilise une seule copie, cet échange réalise le transfert voulu.
- **`alternating`** : le solveur laisse les positions dans la copie produite par le calcul : copie 0 au pli 0, copie 1 au pli 1, copie 0 au pli 2, etc. Un pli correspond à un coup joué. Il prépare les deux orientations des relations de transition avant l’exploration, puis choisit celle qui convient à chaque pli. L’exploration et le négamax n’ont ainsi aucun transfert de variables à effectuer. À la fin, une phase de normalisation ramène les résultats en copie 0 pour leur restitution.

Pour `alternating`, préparer une relation avec les copies échangées signifie, par exemple, passer de « avant le coup en copie 1, après le coup en copie 0 » à « avant le coup en copie 0, après le coup en copie 1 ». Le coup légal représenté et le joueur qui le joue restent identiques. Le terme « transition inverse » désigne ici cet échange des copies ; il ne signifie pas que l’on annule un coup.

| Méthode | Colonnes | Statut | Construction | Exploration | Négamax | Moteur¹ | Normalisation | Validation | Diagnostics | Processus | CPU cumulé | RSS Mio |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| rename | False | ok | 0.070 | 0.552 | 4.266 | 4.818 | 0.000 | 0.874 | 0.129 | 6.036 | 16.044 | 1132.8 |
| swap | False | ok | 0.075 | 0.697 | 4.121 | 4.817 | 0.000 | 1.001 | 0.129 | 6.161 | 16.427 | 1132.6 |
| alternating | False | ok | 0.107 | 0.563 | 2.795 | 3.358 | 0.734 | 0.971 | 0.137 | 5.424 | 14.754 | 953.7 |
| rename | True | ok | 0.076 | 0.760 | 5.045 | 5.805 | 0.000 | 0.216 | 0.129 | 6.371 | 17.757 | 1115.1 |
| swap | True | ok | 0.124 | 1.018 | 5.257 | 6.275 | 0.000 | 0.220 | 0.130 | 6.892 | 18.908 | 1097.3 |
| alternating | True | ok | 0.112 | 0.767 | 5.419 | 6.185 | 0.332 | 0.209 | 0.129 | 7.092 | 18.914 | 956.3 |

Durées en secondes. ¹ Moteur = exploration + négamax. Construction inclut la préparation des relations échangées ; la normalisation restitue les ensembles en copie 0. Validation et diagnostics sont exécutés après les phases moteur. Aucun comptage de possibilités, `count_nodes` ou affichage intermédiaire ne figure dans ces phases.

Vérification : 6/6 exécutions complètes. Toutes les lignes de couches, totaux négamax et résultats initiaux concordent.

Avec col_tables=False, `swap` : rapport des temps moteur rename/méthode 1.000× ; temps des six phases 6.022 s contre 5.892 s pour rename.

Avec col_tables=False, `alternating` : rapport des temps moteur rename/méthode 1.435× ; temps des six phases 5.307 s contre 5.892 s pour rename.

Avec col_tables=True, `swap` : rapport des temps moteur rename/méthode 0.925× ; temps des six phases 6.750 s contre 6.226 s pour rename.

Avec col_tables=True, `alternating` : rapport des temps moteur rename/méthode 0.939× ; temps des six phases 6.967 s contre 6.226 s pour rename.

Une mesure unique ne permet aucune conclusion statistique sur les faibles écarts. Toute exécution incomplète est signalée et exclue des rapports de temps.

Les appels et temps ROBDD par phase, commandes, limites, version de compilation et sorties brutes sont conservés dans le [JSON](connect4_symbolic.json).

Compilation : `dune build --profile release -j 1 bin/main.exe bench/rss_monitor.exe @runtest` ; SHA-256 du binaire : `391e750179f565e2a974cc7a4641cee427a8af3a7a8f3906f6fb96057669d5c2`.

Date UTC : 2026-11-16T14:49:50.124640+00:00. Temps, CPU cumulé et pic RSS : wait4 via rss_monitor.

[Journal de vérification préalable](connect4_symbolic_verification.log) : suite release, oracle, tests natifs avec 1/4/8/16 workers et AddressSanitizer. La suite globale présente deux échecs préexistants dans les tests d’échecs, reproduits sur HEAD ; les vérifications de cette modification passent.
