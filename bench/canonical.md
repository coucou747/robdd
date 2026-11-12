# Canonisation des positions

`./canonical-bench.sh` régénère les comparaisons JSON/SVG, successivement pour
les onze matériels d'échecs jusqu'à trois pièces et pour Puissance 4, 5 × 4,
gravité activée, alignement de quatre. Le graphique matériel historique à
quatre pièces (`material.svg`) est conservé.

Les options communes `--samples`, `--timeout` et `--memory-mib` permettent de
changer le protocole. Les valeurs de référence sont trois processus neufs par
configuration, 600 secondes et 8192 Mio d'espace virtuel. Les configurations
alternent leur ordre entre répétitions ; les processus s'exécutent séquentiellement.
Le profilage est désactivé et les caches AND et AndExists ont chacun une limite
de 500 000 entrées par génération. Le RSS indiqué est le pic résident ; la
limite de mémoire concerne l'espace virtuel. Une configuration interrompue
n'est pas répétée. Ses comptes partiels restent dans le JSON.

Les configurations sont : sans quotient à deux copies, sans quotient à trois
copies (contrôle de l'ordre des variables), puis les trois méthodes canoniques.
La comparaison vérifie les classifications physiques, les comptes connus aux
échecs et les couches complètes à Puissance 4. Trois répétitions complètes et
correctes sont nécessaires pour qualifier une méthode. Le choix proposé est
la médiane la plus faible parmi les méthodes canoniques qualifiées, avec le
RSS médian pour départager une égalité. Sans candidate qualifiée, l'ancien
défaut reste en place. Le programme ne mesure rien pour choisir son mode au
démarrage : les valeurs par défaut sont fixées dans les sources.

## Relations

Les copies 0, 1 et 2 correspondent à S1, S2 et S3. Le schéma entrelacé utilise
`rank = 3 * bit + copy`. Les listes de variables d'une copie gardent leur ordre
logique ; les renommages entre copies respectent donc l'ordre ROBDD. La
canonisation est indépendante de cet ordre de stockage.

* `transition` prépare une relation entre un prédécesseur canonique S3 et son
  successeur canonique S1 : `∃S2 [T(S3,S2) ∧ IsCanonical(S3) ∧ C(S2,S1)]`.
* `project` développe RA(S1) avec `RB(S2) = ∃S1 [C ∧ RA]`, puis calcule
  `RC(S3) = ∃S2 [T ∧ RB]`. Il renomme S3 vers S2 et applique C pour obtenir
  l'ensemble canonique dans S1.
* `filter` effectue la même projection, renomme directement S3 vers S1 et
  intersecte avec `IsCanonical(S1)`.

Toutes les conjonctions suivies de projection utilisent `and_exists`. Le noyau
commun est `Robdds.Quotient`, et les observations géométriques sont fournies
par `Chess.Symetries.Make(B)(Encoding)` ou `Connect4.Canonical.Make(B)`.
La relation C est paresseuse. Les diagnostics séparent sa préparation, la
construction des transitions brutes, la composition de la transition canonique
et l'expansion physique. Ces durées n'incluent pas toutes les autres opérations
du solveur ; le temps total du processus est la mesure principale.

## Symétries et résultats

Aux échecs, le groupe est D4 sans pion, et l'identité avec le miroir des
colonnes dès qu'un pion est possible. Les couleurs et le trait sont conservés.
Un droit de roque possible réduit le groupe à l'identité. Seules les
transformations conservant le domaine des cases sont retenues. La comparaison
physique privilégie les rois blanc et noir, puis Q/R/B/N/P blancs et noirs,
avec les cases a1=0 à h8=63 ; les droits spéciaux viennent ensuite. Les pièces
identiques sont comparées par leurs cases occupées. Les droits de prise en
passant sont transformés avec le plateau.

À Puissance 4 avec gravité, seules l'identité et la réflexion horizontale
s'appliquent. Sans gravité, un rectangle permet quatre transformations et un
carré les huit transformations D4, dédupliquées sur les plateaux dégénérés.
L'ordre physique compare chaque case, ligne par ligne, vide avant les deux
couleurs.

La fermeture du domaine et l'injectivité des observations sont contrôlées à la
construction de C. Les ensembles internes sont canoniques, mais les API
existantes rendent des positions, comptes, distances et coups physiques.
L'expansion utilise C, ce qui respecte les orbites de taille réduite. Les API
`canonical_values` / `canonical_at_most` du solveur matériel,
`canonical_counts` de roi-tour et `canonical_exact_mates` de roi-fou-cavalier
permettent de consulter les ensembles ou comptes internes séparément.

## Vérification

`dune runtest --profile release` comprend les comparaisons exactes des BDD
matériels, l'indépendance de l'ordre des variables, les stabilisateurs et les
droits de prise en passant. `dune exec --profile release
test/test_canonical_games.exe` compare toutes les couches physiques de petits
Puissance 4 avec et sans gravité. L'alias `@test-canonical-games` ajoute les
trois constructions complètes roi-tour. `bench/canonical_special_worker.exe`
qualifie séparément roi-tour et roi-fou-cavalier ; le contrôle complet KBNK
vérifie ses 33 distances de mat et ses comptes de référence.

## Résultats matériels mesurés

Onze matériels, deux rois inclus, trois répétitions complètes et vérifiées :

| Mode | Temps médian | Pic RSS médian |
|---|---:|---:|
| Sans quotient, 2 copies | 7.790 s | 278.9 Mio |
| Sans quotient, 3 copies | 9.391 s | 279.8 Mio |
| Transition canonique | 75.788 s | 363.5 Mio |
| Projection puis C | 127.499 s | 361.3 Mio |
| Projection puis IsCanonical | 96.070 s | 406.4 Mio |

Le défaut matériel retenu est `transition`, la plus rapide des méthodes
canoniques qualifiées. Il reste environ dix fois plus lent que la référence
sans quotient sur cette campagne. La préparation des relations de symétrie
représente environ 49 s du temps médian entrelacé de transition (76 s au total).
Le gain en
nombre de représentants ne compense donc pas ce coût de construction ici.
Les durées détaillées et la dispersion entre répétitions figurent dans le JSON.

## Ordre des bits adapté aux symétries

`coordinates` conserve les copies entrelacées, mais réordonne les six bits de
chaque case de `x0,x1,x2,y0,y1,y2` vers `x0,y0,x1,y1,x2,y2`. Les rotations et
réflexions de l'échiquier échangent ainsi des bits de même poids. Les bits de
prise en passant restent à la fin. Cet ordre est sélectionné avec
`--variable-order coordinates`; il ne change ni les identités des variables
ni les positions calculées.

Pour régénérer les deux ordres et le graphique :

```sh
dune build --profile release bench/material_worker.exe bench/rss_monitor.exe
python3 bench/canonical_order_pair.py --samples 3
```

Le graphique complémentaire compare cet ordre à l'ordre entrelacé actuel sur
les mêmes stratégies canoniques. Chaque configuration repart dans un processus
neuf ; ses comptes sont contrôlés contre ceux de `canonical-chess.json`.
L'ordre peut faciliter la relation de symétrie et rendre les transitions du jeu
plus coûteuses : les deux mesures sont conservées dans le JSON.

Trois processus neufs par ordre, avec le code actuel et onze matériels :

| Stratégie | Entrelacé : temps / RSS | Coordonnées : temps / RSS |
|---|---:|---:|
| Sans canonisation, 3 copies | 9,391 s / 279,8 Mio | 20,297 s / 297,2 Mio |
| Transition | 75,788 s / 363,5 Mio | 16,618 s / 275,6 Mio |
| Project | 127,499 s / 361,3 Mio | 57,446 s / 298,1 Mio |
| Filter | 96,070 s / 406,4 Mio | 47,582 s / 267,9 Mio |

L'ordre coordonnées réduit le temps canonique d'un facteur 2,0 à 4,6 et le
pic RSS de 17 à 34 %. Il ralentit toutefois le contrôle sans canonisation
d'environ 2,2 fois ; l'entrelacement historique reste donc meilleur pour les
transitions ordinaires. Les compteurs expliquent le gain canonique : le temps
médian cumulé de préparation des relations passe d'environ 49–50 s à 2,2–2,7 s
sur les trois stratégies. Les transitions brutes ne s'améliorent pas et
prennent même un peu plus longtemps avec ce nouvel ordre. `transition` reste
environ 1,8 fois plus lent que le calcul sans canonisation entrelacé ; le
défaut du solveur n'est donc pas changé. Les résultats détaillés sont dans
`canonical-chess-orders.json` et le graphique est dans
`canonical-chess-orders.svg`.

## Résultats Puissance 4 mesurés

Plateau 5 × 4 avec gravité, alignement de quatre :

| Mode | Résultat | Pic RSS médian ou de l’essai interrompu |
|---|---:|---:|
| Sans quotient, 2 copies | 18.929 s, 3 essais corrects | 419.1 Mio |
| Sans quotient, 3 copies | 18.963 s, 3 essais corrects | 427.5 Mio |
| Transition canonique | timeout, 600.022 s | 684.2 Mio |
| Projection puis C | timeout, 600.032 s | 666.1 Mio |
| Projection puis IsCanonical | timeout, 600.023 s | 666.1 Mio |

Aucun candidat canonique ne termine sous 600 s. Le défaut Puissance 4 reste
`none`, avec deux copies. Ces timeouts ne constituent pas des résultats
complets et ne qualifient aucune méthode. Les trois variantes passent les
comparaisons exactes sur petits plateaux ; la faisabilité sur ce 5 × 4 reste
à améliorer avant un changement de défaut.

## Qualification des modèles spécialisés

Après le benchmark matériel :

```sh
dune build --profile release bench/canonical_special_worker.exe bench/rss_monitor.exe
python3 bench/canonical_qualify.py
```

Cette qualification mesure séparément les modèles roi-tour et roi-fou-cavalier,
avec une construction complète et leurs comptes physiques de référence. Elle
essaie d'abord la référence sans quotient, puis les candidats dans l'ordre du
benchmark matériel, jusqu'au premier succès. Les limites restent 600 s et
8192 Mio virtuels par processus. Les résultats et la sélection proposée sont
conservés dans `canonical-specialized.json`. Ce fichier ne réécrit pas les
valeurs par défaut du code.

Roi-tour qualifie `transition` : 47,503 s et 1294,0 Mio de pic RSS, contre
5,179 s et 284,7 Mio pour sa référence. Ce choix suit le candidat canonique
retenu pour les finales matérielles ; cette qualification ne prétend pas
classer les trois variantes sur le modèle spécialisé.

Roi-fou-cavalier conserve `none`. Sa référence complète termine en 314,504 s
et 1222,0 Mio, avec les 33 couches blanches et les totaux vérifiés. Les trois
candidats canoniques atteignent chacun 600 s : `transition` à 4122,0 Mio,
`filter` à 4052,0 Mio et `project` à 4051,8 Mio. Ils restent disponibles
explicitement, mais ne sont pas qualifiés pour un nouveau défaut dans ces
limites.
