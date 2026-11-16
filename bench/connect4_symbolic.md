# Puissance 4 : méthodes symboliques

![Temps par phase](connect4_symbolic-16e98554c902.svg)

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

La fusion des résultats par colonne utilise maintenant `disj` : après un `AndExists` par colonne, le solveur réunit tous les résultats en un seul appel à `multi_and` sur leurs compléments (loi de De Morgan), puis complémente le résultat. Il n’effectue plus un pli de OU binaires. La [campagne précédente avec fusion successive](connect4_symbolic_before_multi_and/connect4_symbolic.md) est conservée séparément ; les chiffres ci-dessous proviennent de la nouvelle campagne.

| Méthode | Colonnes | Statut | Construction | Exploration | Négamax | Moteur¹ | Normalisation | Validation | Diagnostics | Processus | CPU cumulé | RSS Mio |
|---|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| rename | False | ok | 0.073 | 0.555 | 4.310 | 4.865 | 0.000 | 1.093 | 0.132 | 6.303 | 16.544 | 1136.8 |
| swap | False | ok | 0.071 | 0.677 | 4.187 | 4.863 | 0.000 | 1.023 | 0.138 | 6.230 | 16.488 | 1139.5 |
| alternating | False | ok | 0.105 | 0.538 | 2.781 | 3.319 | 0.919 | 1.112 | 0.135 | 5.706 | 15.329 | 944.3 |
| rename | True | ok | 0.076 | 0.717 | 5.493 | 6.210 | 0.000 | 0.229 | 0.127 | 6.780 | 18.357 | 1123.9 |
| swap | True | ok | 0.072 | 0.889 | 5.173 | 6.062 | 0.000 | 0.222 | 0.126 | 6.625 | 18.077 | 1128.4 |
| alternating | True | ok | 0.111 | 0.743 | 4.333 | 5.076 | 0.969 | 0.209 | 0.125 | 6.612 | 18.046 | 982.7 |

Durées en secondes. ¹ Moteur = exploration + négamax. Construction inclut la préparation des relations échangées ; la normalisation restitue les ensembles en copie 0. Validation et diagnostics sont exécutés après les phases moteur. Aucun comptage de possibilités, `count_nodes` ou affichage intermédiaire ne figure dans ces phases.

Vérification : 6/6 exécutions complètes. Toutes les lignes de couches, totaux négamax et résultats initiaux concordent.

Avec col_tables=False, `swap` : rapport des temps moteur rename/méthode 1.000× ; temps des six phases 6.095 s contre 6.164 s pour rename.

Avec col_tables=False, `alternating` : rapport des temps moteur rename/méthode 1.466× ; temps des six phases 5.590 s contre 6.164 s pour rename.

Avec col_tables=True, `swap` : rapport des temps moteur rename/méthode 1.024× ; temps des six phases 6.482 s contre 6.643 s pour rename.

Avec col_tables=True, `alternating` : rapport des temps moteur rename/méthode 1.223× ; temps des six phases 6.490 s contre 6.643 s pour rename.

Une mesure unique ne permet aucune conclusion statistique sur les faibles écarts. Toute exécution incomplète est signalée et exclue des rapports de temps.

Les appels et temps ROBDD par phase, commandes, limites, version de compilation et sorties brutes sont conservés dans le [JSON](connect4_symbolic.json).

Compilation : `dune build --profile release -j 1 bin/main.exe bench/rss_monitor.exe test/test_connect4_encoding.exe test/test_solver.exe test/test_swap_adjacent.exe` ; SHA-256 du binaire : `55898d79a906664b1478a67daa7d3f4ccf020a8b196c89d4a9277c26d71302e5`.

Date UTC : 2026-11-16T15:08:44.022992+00:00. Temps, CPU cumulé et pic RSS : wait4 via rss_monitor.

[Journal de vérification préalable](connect4_symbolic_verification.log) : compilation release, comparaison avec l’oracle, tests du solveur et contrôle des appels de fusion groupée. Le journal de la campagne précédente conserve les vérifications natives et les deux échecs préexistants des tests d’échecs.
