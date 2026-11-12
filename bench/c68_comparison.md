# C68 : khash et cache AND à deux générations

Mesures du 11 novembre 2026, profilage désactivé, seuil par génération 100 000.
Référence : sources de `f7d8eb10d7cea784ca722f7dc38d65d653029c90`, exécutables
conservés avant modification. Les données brutes sont dans
[c68_comparison.json](c68_comparison.json).

Chaque résultat est une mesure unique, sur la même machine ; des validations
ont tourné simultanément. Ces temps ne constituent pas une estimation de
variance ni une comparaison isolée de chaque changement.

| Charge | Avant | Après | Pic RSS avant → après |
| --- | ---: | ---: | ---: |
| 11 matériels, génération et comptage, processus complet C68 | 47,858 s | 27,654 s | 96,98 → 98,22 Mio |
| Puissance 4 5×4, alignement 4, gravité, C68 | 98,286 s | 28,655 s | 415,4 → 342,9 Mio |
| Même solveur, C68-noalloc | 98,188 s | 32,278 s | 379,8 → 316,6 Mio |

Un premier passage après modification donnait respectivement 25,956 s et
25,494 s sur Puissance 4, avec des pics de 344,1 et 315,9 Mio. Le deuxième
passage ajoute les compteurs à la sortie du benchmark. Les deux variantes
renvoient la même victoire du premier joueur et effectuent toujours 12 648
appels OCaml vers C. Sur chacune, le deuxième passage observe 211 rotations,
815 187 promotions, 4 794 325 hits `new` et 20 305 944 misses. Les générations
finales contiennent 21 131 et 98 950 entrées. Le RSS du matériel augmente
légèrement malgré la réduction du temps : les entrées du cache retiennent
des graphes, et le nombre d'entrées ne borne pas leur taille.

Le benchmark natif déterministe construit deux graphes partagés, conserve
les racines et le résultat attendu, puis répète 100 AND :

| Mode, temps total pour 100 appels | Avant C68 | Après C68 | Avant noalloc | Après noalloc |
| --- | ---: | ---: | ---: | ---: |
| Froid : vidage avant chaque appel | 45,873 ms | 77,610 ms | 46,936 ms | 70,831 ms |
| Chaud : un calcul préalable, puis réutilisation | 45,569 ms | 0,010664 ms | 46,086 ms | 0,010492 ms |

Cette charge montre une **régression à froid** et un gain très élevé lorsque
le même couple d'opérandes reste dans le cache. Elle ne représente pas un
solveur entier. L'ancienne implémentation vide ses caches après chaque AND,
y compris dans le mode chaud. La nouvelle conserve ici 2 506 entrées, sans
rotation ; les compteurs du JSON sont cumulatifs et comprennent les calculs
préalables. Les microsecondes à chaud ne permettent pas de comparer finement
les deux allocateurs. Le pic RSS du processus natif passe de 2 720 à 1 944 Kio
pour C68, et de 6 488 à 5 596 Kio pour noalloc.

Le JSON/SVG [material.json](material.json) / [material.svg](material.svg) a été
régénéré après vérification de tous les comptes connus et de la symétrie des
couleurs. Les lignes contiennent aussi les compteurs cumulés du cache AND. Cet artefact
a ensuite été actualisé au seuil de 500 000 décrit ci-dessous ; les mesures
historiques ci-dessus restent au seuil de 100 000.
Les comptes des deux mesures complètes avant/après ont été vérifiés avec
`material_benchmark.validate` et `material_reference.json`.

## Reproduire

```sh
dune build bench/c68_cache_benchmark.exe bench/c68_noalloc_cache_benchmark.exe
_build/default/bench/c68_cache_benchmark.exe
_build/default/bench/c68_noalloc_cache_benchmark.exe

python3 bench/material_benchmark.py _build/default/bench/material_worker.exe \
  bench/material.json --svg bench/material.svg --reference bench/material_reference.json
python3 bench/connect4_benchmark.py _build/default/bin/main.exe \
  _build/default/bench/rss_monitor.exe /tmp/connect4.svg /tmp/connect4.json \
  5 4 4 600 10737418240 c68 c68-noalloc
```

Pour comparer le benchmark natif avec la référence, extraire `robdd_68.c`
depuis la révision ci-dessus, puis compiler le même programme avec
`-DC68_LEGACY -DC68_SOURCE='"/chemin/robdd_68.c"'` et éventuellement
`-DNOMALLOC`. Tous les exécutables natifs de cette comparaison sont compilés
avec `cc -std=gnu11 -O3`. Le superviseur `rss_monitor.exe --exec` mesure le
temps mural et le pic RSS du processus entier ; son interface prend délai,
limite mémoire, descripteurs stdout/stderr, puis l'exécutable.

## Vérification

Compilation vierge avec `dune build --build-dir /tmp/c68-clean @all`,
`dune runtest` dans ce répertoire, sondes natives ASan/UBSan sur les deux
allocateurs, configuration invalide et seuils 1/2/7/100000 : réussis.
Les sondes couvrent notamment unicité, tombstones, compléments, commutativité,
rotations récursives, promotion avec destruction de l'ancien stockage,
réutilisation d'adresses, erreurs d'allocation et épuisement des identifiants.
Les tests OCaml vérifient racines, quantification, comptage, GC et deux domaines
utilisant le même backend pendant les vidages.

Le contrôle complet du matériel à trois pièces, distances incluses, a réussi.
Le contrôle exhaustif KBNK a également réussi : les 33 couches de mat, les
totaux et les positions de référence concordent. Son temps et son pic RSS sont
enregistrés dans `c68_comparison.json`. L'ancien temps de référence documenté
est de 2 h 39 min ; il provient d'une mesure historique distincte, pas de la
campagne avant/après ci-dessus.


## Relèvement du défaut à 500 000 entrées par génération

Après comparaison, le défaut de C68 et C68-noalloc passe à **500 000 entrées
par génération**, soit au plus un million d'entrées entre `new` et `old`.
L'environnement `ROBDD_C68_AND_CACHE_LIMIT` conserve la priorité.
Les données sont dans [c68_cache_limits.json](c68_cache_limits.json).

| Puissance 4 5×4 | 100 000 : temps / pic RSS | 500 000 : temps / pic RSS |
| --- | ---: | ---: |
| C68 | 27,382 s / 344,2 Mio | 28,169 s / 433,5 Mio |
| C68-noalloc | 25,733 s / 312,6 Mio | 26,208 s / 398,4 Mio |

Le temps reste proche, avec environ 86–89 Mio supplémentaires au pic.
Une seule mesure par configuration ne permet pas de conclure sur les petits
écarts de temps ; le benchmark matériel a aussi tourné pendant une partie des
mesures à 100 000. Les résultats du solveur et ses 12 648 appels C sont inchangés.
Cet exécutable n'émettait pas encore les compteurs AND : ces champs sont nuls
dans le JSON de cette campagne, tandis que les compteurs du matériel sont fournis.

Sur les 11 matériels, la génération cumulée mesurée passe de 25,113 s dans
l'artefact précédent à 22,154 s avec 500 000 entrées. Tous les comptes connus
et les symétries sont vérifiés avant régénération du JSON/SVG. Les compteurs
cumulés passent de 222 à 26 rotations et de 20 774 758 à 12 661 142 misses.
Ce gain dépend de la charge ; l'augmentation du seuil ne garantit pas une
accélération sur tous les usages. Les tests C68 ciblés et `dune runtest` passent
avec le nouveau défaut.
