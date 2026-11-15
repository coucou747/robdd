# Vérificateur des règles de finales

```sh
dune exec bin/chessrules.exe -- --output chessrules.md
```

Le registre couvre les 33 identifiants de `regles_finales_echecs_robdd.md`, dans les deux couleurs. `--list-rules` affiche les formulations ; `--rule ID` sélectionne une règle et peut être répété. Les options `--implementation c68|c68mt`, `--workers` (4), `--segments` (256) et `--canonicalization` (auto) suivent les outils existants.

Les tables sont partagées et construites dans l’ordre des dépendances, miroirs compris. Seules les règles ayant besoin des distances déclenchent la passe DTM. Les durées WDL et DTM excluent les dépendances déjà construites. Chaque fin de table et de vérification remplace atomiquement le rapport. Il n’y a pas de limite de durée implicite.

Les hypothèses géométriques sont indépendantes des résultats WDL. La poursuite KPK garde le roi attaquant immobile, autorise le double pas et toutes les réponses légales du roi défenseur, et examine les captures sur tout le trajet. Elle exige une colonne libre du roi attaquant et une promotion dame ou tour protégée contre une capture immédiate et sans pat. Le défenseur sans réponse n’est pas considéré comme une course réussie. L’orientation noire échange les couleurs et inverse les rangées.

Les vérifications utilisent les ensembles physiques développés des tables. Les valeurs relatives au trait sont converties explicitement en victoire du camp nommé. Les coups témoins proviennent d’une seule affectation de la relation, puis leurs deux positions et leur légalité sont contrôlées. Un exemple gagnant sous-optimal ou un témoin du maximum DTM est étiqueté comme exemple.

Le mat vaut zéro demi-coup. Une borne de N coups est vérifiée par `(d+1)/2 <= N`, avec atteinte du maximum, séparément pour les deux traits. Une borne non atteinte est un échec d’existence, accompagné du maximum mesuré ; aucune position n’est présentée comme contre-exemple positionnel à cette existence. La certification est relative aux tables, sans règle des 50 coups. Les compteurs FEN `0 1` sont conventionnels.

Codes de sortie : 0 si les résultats correspondent au registre (y compris les réfutations attendues KPK-09/10), 1 pour une violation inattendue ou un domaine vide, 2 pour une erreur technique. Une erreur arrête le calcul et laisse un rapport partiel. Les hypothèses ne sont pas modifiées pour effacer les réfutations : notamment KPK-08 peut échouer au trait défenseur avec les conditions demandées.

Validation rapide :

```sh
dune exec test/test_chessrules.exe
python3 test/test_chessrules_report.py _build/default/bin/chessrules.exe
```

Le premier test couvre FEN, poursuite, pat, réflexion des couleurs, quantificateurs sur un petit espace exhaustif, captures, promotions, légalité et appartenance des témoins. Le second compare les règles de matériel mineur sur C68 et C68MT et contrôle le rapport.

Validation longue explicite, sans délai imposé :

```sh
dune build @test-chessrules-backends  # KPK, coups témoins, Q/R, maxima 19/31 plis, C68 et C68MT
dune build @test-chessrules-full      # catalogue entier, matériels jusqu’à quatre pièces
```

La deuxième commande peut consommer beaucoup de temps et de mémoire. Elle retourne un échec si une formulation du catalogue est réfutée ; son rapport `chessrules-full.md` reste disponible dans le répertoire de construction des tests. Le rapport `chessrules.md` fourni dans l’espace de travail ne concerne que la sélection explicitement indiquée dans son tableau de règles.
