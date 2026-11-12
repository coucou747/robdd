# AndExists : comparaison avant/après

Trois processus neufs par configuration, exécutés séquentiellement, sans
profilage et sans tests simultanés. Compilation en mode release ; ordre des
variables entrelacé ; cache AND à 500 000 entrées par génération. Après
modification, AndExists dispose d'un cache indépendant au même seuil.
Les exécutables de référence ont été copiés avant les modifications.

| Charge | Temps médian avant → après | Pic RSS médian avant → après |
| --- | ---: | ---: |
| Onze matériels jusqu'à trois pièces, C68 | 25,507 → 16,564 s | 195,4 → 279,1 Mio |
| Puissance 4 5×4, alignement 4, gravité, C68 | 27,353 → 23,701 s | 436,2 → 438,7 Mio |
| Même Puissance 4, C68-noalloc | 26,221 → 19,438 s | 407,8 → 413,7 Mio |

Les médianes de temps diminuent respectivement d'environ 35 %, 13 % et 26 %.
Le pic mémoire du matériel augmente d'environ 43 %, soit 84 Mio. Le nouveau
cache conserve des résultats supplémentaires et leurs graphes : ce gain de
temps ne constitue pas une réduction générale de mémoire.

Les temps individuels restent variables, notamment sur Puissance 4. Les
[données brutes](and_exists_comparison.json) conservent les trois observations
et leurs pics RSS ; le [graphique](and_exists_comparison.svg) affiche leurs
médianes. Le [JSON matériel AndExists](and_exists_material.json) et son
[SVG](and_exists_material.svg) reprennent l'essai après modification dont le
temps total est médian, après validation de tous les comptes. Le jeu de données
principal `material.json`/`material.svg`, déjà calculé jusqu'à quatre pièces,
est conservé.

Tous les matériels ont les mêmes classifications et nombres d'itérations
avant/après, vérifiés également contre les références indépendantes. Pour
Puissance 4, toutes les couches, les comptes finaux gagnants/perdants/nuls et
le gagnant depuis le plateau vide sont identiques entre essais et versions.

Les compteurs cumulatifs de l'essai 3 après modification montrent :

| Charge | Hits new | Hits old / promotions | Misses | Rotations | Changements de variables |
| --- | ---: | ---: | ---: | ---: | ---: |
| Matériel C68 | 1 968 669 | 164 586 | 4 788 855 | 6 | 48 |
| Puissance 4 C68 / C68-noalloc | 1 201 943 | 218 064 | 6 592 493 | 13 | 2 |

Le cache AndExists est invalidé lors d'un changement de l'ensemble quantifié.
Le cache AND reste disponible et sert notamment aux OR des branches
quantifiées. Les deux mécanismes de générations partagent le même code ; les
entrées et compteurs restent indépendants.

## Reproduire

Avant toute modification, compiler puis conserver les exécutables de référence.
Le collecteur prend ensuite ces chemins et les chemins de la nouvelle version :

```sh
dune build --profile release bench/material_worker.exe bin/main.exe bench/rss_monitor.exe
python3 bench/and_exists_benchmark.py --phase before \
  --material-worker /chemin/material_worker_avant --main /chemin/main_avant \
  --monitor _build/default/bench/rss_monitor.exe
python3 bench/and_exists_benchmark.py --phase after \
  --material-worker _build/default/bench/material_worker.exe \
  --main _build/default/bin/main.exe --monitor _build/default/bench/rss_monitor.exe
```

Le collecteur fixe explicitement les deux seuils à 500 000 et enlève
`ROBDD_PROFILE`. Il mesure le processus entier avec `rss_monitor.exe` et
vérifie les résultats avant d'enregistrer une mesure. La limite par processus
est de 1 200 secondes et 8 Gio d'espace virtuel ; aucune mesure n'a atteint
ces limites. Les deux phases et les deux seuils sont consignés dans le JSON.

## Validation

Compilation complète en release et `dune runtest` : réussis. Les contrôles
complets du matériel à trois pièces (distances comprises) et de KBNK
(33 couches, totaux et positions de référence) passent également.
ASan/UBSan passe sur les deux allocateurs, avec oracle exhaustif des
quantifications sur huit variables, rotations à une entrée, promotions,
invalidation du contexte et injections d'échec d'allocation. NOMALLOC dispose
aussi d'un test qui force l'échec du remplissage de sa réserve.

Les tests OCaml comparent AndExists à AND puis quantification sur tous les
backends et vérifient les compléments, les ensembles vides ou absents, la
persistance du contexte sur des opérandes de supports différents, le GC et
les domaines concurrents. Les seuils AndExists 1 et 2 passent ; les valeurs
invalides du nouveau réglage sont rejetées avec le nom de la variable.
