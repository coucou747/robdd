# C68MT — document de référence des métriques

Ce document et son SVG sont les deux supports de suivi. Les relances les mettent à jour au même endroit.

<!-- BEGIN GENERATED METRICS -->

Mise à jour du **2026-11-16T00:48:18Z**. Les compteurs et profils CPU proviennent d’exécutions distinctes des contrôles de production.
| Cas | Date de sa collecte (UTC) | Répétitions de contrôle | Délai (s) |
| --- | --- | --- | --- |
| KBNvK · horizon 5 | 2026-11-16T00:48:18Z | 3 | 90.0 |
| KQvK · point fixe | 2026-11-16T00:48:18Z | 3 | 90.0 |
| Puissance 4 · 5 × 4 · alignement 4 · gravité | 2026-11-16T00:48:18Z | 3 | 90.0 |


![Vue des métriques](c68mt_metrics.svg)

### Conditions et périmètre

OCaml monothread ; un appel C distribue ses sous-tâches. C68 séquentiel, C68MT à un worker (MT1) et à quatre workers (MT4). 256 segments, budget natif identique de 2 Gio, plafond virtuel de 4 Gio et délai de 90.0 s par processus. KBNvK : horizon 5 ; KQvK : point fixe ; Puissance 4 : grille 5 × 4, alignement 4, gravité, résolution complète. Les signatures concordent entre toutes les configurations et campagnes.

Les contrôles utilisent les exécutables de production avec les compteurs détaillés désactivés. La campagne de compteurs utilise une copie temporaire munie des points de collecte ; le profil CPU utilise les exécutables de production avec une bibliothèque de mesure préchargée (`LD_PRELOAD`). Les temps de ces campagnes ne servent pas à annoncer une accélération. MT1 sert ici au diagnostic du coût du moteur concurrent, indépendamment du gain entre workers.

Environnement : `{"machine": "x86_64", "cpu": "Intel(R) Xeon(R) CPU E5-2665 0 @ 2.40GHz", "logical_cpus": 32, "affinity": [8, 9, 10, 11], "cpu_quota": null}`.

Masque CPU hérité par tous les processus mesurés : `8,9,10,11`. Le placement précis des workers figure dans le tableau par socket. Ce masque borne le placement ; il ne réserve pas les cœurs contre les autres processus.

| Source du moteur | SHA-256 au moment de la mesure |
| --- | --- |
| lib/robdd/c/robdd_68.c | `e0bba1e97348bf9f2d3ea787375ad0e7729a2075a4c61325e1fd0c22c1d830f2` |
| lib/robdd/c/robdd_68mt.c | `79f2f1737c73c97d9df62e61e09b830f52d141f24e373e29ff0aeffd56d01225` |
| lib/robdd/c/c68mt_runtime.h | `5afeeecae23854c1879fff145c673cff3427384c5431ddde63a9ced41a479991` |
| lib/robdd/c/c68mt_walk.h | `28788c786dacca35b473077a3b25e748a27c53b78a84b19930f57a37cf1aac84` |
| lib/robdd/c/backend_68mt.c | `24b02ceeba7d0ba7c322d6e2f2866c4ceac0b77175715a6844ffaf17bfab7039` |
| lib/robdd/c/stubs.c | `d403cf77879ccca29d0f44f568a4547d2fd2bf5cf3daa107178a5598f3e60a7a` |
| lib/robdd/c68MT.ml | `a112f7b7b630f83dc533b2c13885d468e98cebfd9d42dc73827eb2c3bab12038` |

### Temps, CPU et mémoire des contrôles

| Jeu | Moteur | Écoulé médian (s) | Min–max (s) | CPU médian (s) | CPU/écoulé | RSS médian des pics (Mio) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.555 | 3.546–3.584 | 3.554 | 1.00 | 354 |
| KBNvK | MT1 | 3.708 | 3.706–3.794 | 3.703 | 1.00 | 287 |
| KBNvK | MT4 | 2.744 | 2.685–3.053 | 6.290 | 2.33 | 286 |
| KQvK | C68 | 15.887 | 15.817–15.928 | 15.882 | 1.00 | 725 |
| KQvK | MT1 | 16.109 | 14.589–16.175 | 16.105 | 1.00 | 1025 |
| KQvK | MT4 | 9.700 | 9.654–9.827 | 23.584 | 2.43 | 1048 |
| P4_5x4 | C68 | 14.669 | 14.648–14.710 | 14.666 | 1.00 | 784 |
| P4_5x4 | MT1 | 14.452 | 14.292–14.532 | 14.447 | 1.00 | 1213 |
| P4_5x4 | MT4 | 10.861 | 10.187–10.866 | 29.441 | 2.72 | 1222 |

### Accélération de MT4

| Jeu | C68 / MT4 | MT1 / MT4 |
| --- | --- | --- |
| KBNvK | 1.30× | 1.35× |
| KQvK | 1.64× | 1.66× |
| P4_5x4 | 1.35× | 1.33× |

Un rapport supérieur à un indique un gain de temps pour MT4. MT1 / MT4 compare les configurations du moteur concurrent ; C68 / MT4 indique si ce gain compense son surcoût face au moteur séquentiel.

CPU/écoulé est le nombre moyen de cœurs consommés par le processus, pas la quantité de travail utile. Le CPU inclut calculs, synchronisations actives et runtime OCaml. Les durées d’attente ci-dessous sont des secondes-thread qui peuvent se chevaucher ; elles ne s’additionnent pas au temps écoulé.

### Puissance 4 : grille 5 × 4, alignement 4, gravité

Cas demandé : `dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity`. La campagne sélectionne explicitement `--implementation c68` ou `--implementation c68mt`, avec 1 ou 4 workers et 256 segments pour C68MT. La résolution est complète, sans limite de plis.

MT4 prend 10.861 s contre 14.669 s pour C68 (0.74×). Le CPU cumulé vaut 29.441 s contre 14.666 s (2.01×). Le temps écoulé est réduit de 26.0 % ; le temps CPU cumulé est augmenté de 100.7 %.

La signature compare les 21 couches (tous les plis, y compris 10–20), le bilan négamax et l’issue du plateau initial entre moteurs et campagnes. Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le premier joueur peut forcer la victoire.

Pour actualiser uniquement ce cas en conservant les mesures d’échecs dont le moteur est identique :

```sh
taskset -c 8,9,10,11 python3 -B bench/c68mt_metrics.py --timeout 90 --repeats 3 --workloads P4_5x4
```

### Internement avec les réserves locales du worker

Après un miss de la table unique, un worker disposant d’un emplacement, d’un UID réservé et d’une table avec assez de place publie le nœud sous le verrou déjà détenu. Chaque publication par ce chemin évite une seconde recherche et une seconde acquisition du mutex de la table unique. Les autres créations utilisent le repli hors verrou. Les compteurs ci-dessous portent sur la campagne actuelle.

| Jeu | Moteur | Tentatives sous verrou | Publications locales = recherches et acquisitions évitées | Part des insertions |
| --- | --- | --- | --- | --- |
| KBNvK | MT1 | 2 817 537 | 2 147 483 | 92.9 % |
| KBNvK | MT4 | 2 901 830 | 2 151 363 | 93.0 % |
| KQvK | MT1 | 7 366 095 | 3 670 562 | 92.9 % |
| KQvK | MT4 | 7 691 177 | 3 666 935 | 93.0 % |
| P4_5x4 | MT1 | 11 734 780 | 5 210 198 | 92.9 % |
| P4_5x4 | MT4 | 11 782 541 | 5 214 979 | 93.0 % |

Le nouveau compteur `local_interned` est privé à chaque worker et activé uniquement dans la campagne de compteurs. Il réutilise le padding existant ; il ne compte ni les hits, ni les créations du thread appelant, ni les replis. Il mesure une acquisition évitée par publication, indépendamment des variations de travail entre deux exécutions. Le sondage des caches de résultats (`mt_gen_pos`) reste présent à la recherche et à l’insertion.

### Hash mémorisés et alignement des caches

Les entrées de 40 octets mémorisent le hash complet. Le préfixe hash/état occupe 16 octets ; une égalité de hash est toujours suivie de la comparaison complète de la clé. Les corps AND, AndExists et polarity_flip réutilisent le hash entre recherche et insertion, et le rehash déplace les entrées avec ce hash. Les conteneurs de caches et leur tableau de segments sont alignés sur 64 octets avec une allocation compatible et un padding comptabilisé.

| Mesure sur cette cible | Valeur actuelle |
| --- | --- |
| Nœud | 32 |
| Clé temporaire | 24 |
| Entrée persistante | 40 |
| Conteneur de cache | 192 |
| Segment | 704 |
| Alignement des conteneurs | 64 |

Les mutex réellement alloués ont été vérifiés alignés. Les caches de résultats restent partagés entre workers.

Validation spécifique : collisions forcées du hash avec comparaison des deux opérandes et des tags, séparation des caches par opération, hash nul avec résultat faux, conservation du hash à travers les agrandissements, références après rehash/promotion, alignement réel des mutex et comptabilité de l’allocation incluant le padding.

### Placement automatique sur un socket

Tous les moteurs héritent du masque CPU de la campagne, affiché dans les conditions ci-dessus. C68MT choisit un socket parmi ces CPU autorisés et épingle chaque worker dès sa création. Il utilise un cœur physique par worker en priorité, puis les frères SMT, et réutilise les CPU du socket si le nombre de workers dépasse leur nombre. Le thread initialisant le moteur est limité aux CPU de ce socket. C68 conserve le masque de la campagne.

| Jeu | Moteur | Socket | Cœurs autorisés du socket | CPU logiques autorisés du socket | CPU des workers |
| --- | --- | --- | --- | --- | --- |
| KBNvK | MT1 | 1 | 4 | 4 | 8 |
| KBNvK | MT4 | 1 | 4 | 4 | 8, 9, 10, 11 |
| KQvK | MT1 | 1 | 4 | 4 | 8 |
| KQvK | MT4 | 1 | 4 | 4 | 8, 9, 10, 11 |
| P4_5x4 | MT1 | 1 | 4 | 4 | 8 |
| P4_5x4 | MT4 | 1 | 4 | 4 | 8, 9, 10, 11 |

Le socket et les CPU sont exposés par les statistiques natives. Les tests interrogent également les masques réels de chaque pthread, leur appartenance au même socket et le respect du masque initial, y compris avec des CPU restreints et de la surallocation de workers.

### Volume de travail exécuté en C

**KBNvK — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 5 239 167 | 5 229 983 | 5 330 800 |
| Entrées du corps AndExists | 382 861 | 301 831 | 307 927 |
| Appels à make | 2 717 018 | 2 702 583 | 2 789 179 |
| Retenues binaires | 9 672 924 | 5 354 822 | 5 523 045 |
| Libérations binaires | 5 037 392 | 4 973 052 | 5 127 414 |
| Prétests MT | 0 | 15 294 | 181 381 |
| Recherches de cache des prétests | 0 | 10 322 | 143 606 |
| Hits de cache des prétests | 0 | 6 382 | 39 790 |
| Nœuds insérés | 2 319 371 | 2 312 776 | 2 314 214 |
| Créations candidates perdues en concurrence | — | 0 | 2 512 |

**KQvK — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 13 855 119 | 13 547 879 | 13 761 642 |
| Entrées du corps AndExists | 18 118 335 | 18 118 263 | 18 349 741 |
| Appels à make | 12 036 691 | 11 896 163 | 12 226 413 |
| Retenues binaires | 27 339 553 | 19 539 002 | 19 964 609 |
| Libérations binaires | 20 945 026 | 16 268 242 | 16 697 846 |
| Prétests MT | 0 | 197 267 | 877 354 |
| Recherches de cache des prétests | 0 | 47 283 | 494 893 |
| Hits de cache des prétests | 0 | 25 687 | 142 236 |
| Nœuds insérés | 4 065 499 | 3 951 375 | 3 941 665 |
| Créations candidates perdues en concurrence | — | 0 | 5 460 |

**P4_5x4 — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 18 305 252 | 17 734 288 | 17 189 817 |
| Entrées du corps AndExists | 11 083 016 | 11 075 714 | 10 596 782 |
| Appels à make | 12 876 732 | 12 591 806 | 12 643 563 |
| Retenues binaires | 36 960 100 | 27 496 618 | 27 580 512 |
| Libérations binaires | 30 402 961 | 21 583 199 | 21 666 680 |
| Prétests MT | 0 | 5 395 | 1 610 411 |
| Recherches de cache des prétests | 0 | 4 931 | 639 405 |
| Hits de cache des prétests | 0 | 4 356 | 148 854 |
| Nœuds insérés | 5 663 789 | 5 607 402 | 5 610 450 |
| Créations candidates perdues en concurrence | — | 0 | 785 |

Les compteurs couvrent tout le lancement, construction des graphes incluse. Une entrée dans un corps récursif n’est pas un sous-problème distinct : des cas triviaux, des hits et des calculs répétés sont compris. Les prétests MT peuvent résoudre un cas avant d’entrer dans ce corps. Les sondages de la table unique sont des comparaisons de slots occupés par tentative d’internement, pas des sondages de cache. `duplicate_creations` ne compte que les candidats de nœuds perdus lors d’une course d’internement.

### Table unique — campagne de compteurs MT

| Jeu | Moteur | Tentatives | Hits | Insertions | Sondages occupés/tentative | Maximum de sondages |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | MT1 | 2 817 537 | 336 652 | 2 312 776 | 2.25 | 157 |
| KBNvK | MT4 | 2 901 830 | 419 259 | 2 314 214 | 2.27 | 191 |
| KQvK | MT1 | 7 366 095 | 3 130 835 | 3 951 375 | 2.20 | 161 |
| KQvK | MT4 | 7 691 177 | 3 466 055 | 3 941 665 | 2.23 | 159 |
| P4_5x4 | MT1 | 11 734 780 | 5 727 102 | 5 607 402 | 2.29 | 187 |
| P4_5x4 | MT4 | 11 782 541 | 5 772 551 | 5 610 450 | 2.29 | 168 |

### Réutilisation des caches

| Jeu | Moteur | Cache | Hits | Misses | Taux de hits | Rotations | Entrées au snapshot |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | and | 1 526 119 | 2 603 704 | 37.0 % | 0 | 2 603 704 |
| KBNvK | C68 | and_exists | 53 578 | 191 424 | 21.9 % | 0 | 191 424 |
| KBNvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT1 | and | 1 523 362 | 2 607 616 | 36.9 % | 0 | 2 603 689 |
| KBNvK | MT1 | and_exists | 38 874 | 150 922 | 20.5 % | 0 | 150 909 |
| KBNvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT4 | and | 1 591 625 | 2 789 751 | 36.3 % | 0 | 2 618 946 |
| KBNvK | MT4 | and_exists | 40 569 | 155 106 | 20.7 % | 0 | 150 909 |
| KBNvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | C68 | and | 3 462 488 | 6 573 811 | 34.5 % | 2 | 4 051 623 |
| KQvK | C68 | and_exists | 1 964 783 | 9 059 104 | 17.8 % | 2 | 2 143 277 |
| KQvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT1 | and | 3 390 518 | 6 455 202 | 34.4 % | 0 | 6 433 661 |
| KQvK | MT1 | and_exists | 1 964 783 | 9 059 159 | 17.8 % | 0 | 2 143 277 |
| KQvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT4 | and | 3 418 023 | 6 912 017 | 33.1 % | 0 | 6 419 954 |
| KQvK | MT4 | and_exists | 1 965 816 | 9 330 223 | 17.4 % | 0 | 2 143 277 |
| KQvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | C68 | and | 3 288 480 | 8 756 345 | 27.3 % | 4 | 2 655 527 |
| P4_5x4 | C68 | and_exists | 1 229 484 | 5 541 468 | 18.2 % | 1 | 4 644 702 |
| P4_5x4 | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT1 | and | 3 230 570 | 8 473 604 | 27.6 % | 0 | 8 473 099 |
| P4_5x4 | MT1 | and_exists | 1 229 163 | 5 537 892 | 18.2 % | 0 | 4 644 182 |
| P4_5x4 | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT4 | and | 3 244 906 | 8 791 171 | 27.0 % | 0 | 8 476 562 |
| P4_5x4 | MT4 | and_exists | 1 231 589 | 5 755 511 | 17.6 % | 0 | 4 644 182 |
| P4_5x4 | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |

Les recherches des prétests sont comprises dans les hits/misses MT : un miss n’est donc pas nécessairement une nouvelle expansion récursive. Les taux doivent être lus avec les compteurs de travail et non isolément.

### Contention séparée par table — MT4

| Jeu | Table | Acquisitions disputées | Attente cumulée (s-thread) | Attente moyenne disputée (µs) | Maximum (µs) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | unique | 16 467 | 0.582565 | 35.38 | 3301.69 |
| KBNvK | and | 41 613 | 0.281048 | 6.75 | 12155.67 |
| KBNvK | and_exists | 2 125 | 0.005805 | 2.73 | 156.94 |
| KBNvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| KQvK | unique | 64 864 | 1.869098 | 28.82 | 5979.72 |
| KQvK | and | 148 641 | 1.316477 | 8.86 | 5565.33 |
| KQvK | and_exists | 207 601 | 1.095165 | 5.28 | 10302.75 |
| KQvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| P4_5x4 | unique | 29 851 | 1.516605 | 50.81 | 12264.63 |
| P4_5x4 | and | 83 322 | 1.769504 | 21.24 | 10074.23 |
| P4_5x4 | and_exists | 47 157 | 0.522554 | 11.08 | 10208.41 |
| P4_5x4 | polarity_flip | 0 | 0.000000 | — | 0.00 |

Une acquisition immédiatement réussie ne déclenche pas d’horloge. Les durées comprennent l’attente avant acquisition, pas la tenue du verrou. Un maximum élevé peut notamment accompagner un rehash, mais ne prouve pas sa cause. Le profil CPU montre aussi le coût des acquisitions non disputées, absent de ces sommes.

### Répartition et jonctions — MT4, campagne de compteurs

| Jeu | Worker | CPU des tâches (s) | Tâches | Jonctions | Attentes sur condition | Attente jonction (s-thread) | Attente pool (s-thread) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 1 | 1.554 | 26 235 | 27 071 | 13 583 | 0.326 | 0.783 |
| KBNvK | 2 | 1.439 | 26 288 | 22 504 | 10 848 | 0.259 | 0.938 |
| KBNvK | 3 | 1.464 | 25 174 | 22 453 | 10 910 | 0.237 | 0.958 |
| KBNvK | 4 | 1.373 | 24 762 | 18 795 | 8 871 | 0.179 | 1.071 |
| KQvK | 1 | 5.309 | 119 111 | 89 367 | 47 651 | 0.758 | 2.766 |
| KQvK | 2 | 5.299 | 92 079 | 82 693 | 47 661 | 0.685 | 3.018 |
| KQvK | 3 | 4.982 | 82 546 | 66 784 | 36 942 | 0.515 | 3.390 |
| KQvK | 4 | 4.976 | 72 143 | 64 100 | 37 284 | 0.623 | 3.354 |
| P4_5x4 | 1 | 7.760 | 160 440 | 160 736 | 152 166 | 2.872 | 0.511 |
| P4_5x4 | 2 | 7.841 | 166 342 | 161 859 | 130 266 | 2.520 | 0.702 |
| P4_5x4 | 3 | 7.755 | 163 267 | 160 673 | 141 383 | 2.688 | 0.635 |
| P4_5x4 | 4 | 7.765 | 161 325 | 166 862 | 143 571 | 2.751 | 0.607 |

Le CPU par worker est mesuré autour des tâches prises dans le pool ; il inclut les aides imbriquées sans les compter deux fois. Les tâches ont des tailles différentes : leur nombre seul ne mesure pas l’équilibre. Les attentes de jonction mesurent la condition, réacquisition du mutex comprise, et excluent le travail effectué en aidant. L’attente du pool inclut l’initialisation et la période ouverte au snapshot. Ces colonnes ne forment pas une partition exacte de la durée du processus : GC, réentrée dans le moteur et ordonnanceur système interviennent aussi.

### Contextes, mémoire et GC — MT4

| Jeu | Opération | Comparaisons à l’entrée | Contextes installés | Entrées libérées | Nettoyage cumulé (ms) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | AndExists | 13 | 1 | 0 | 0.023 |
| KBNvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| KQvK | AndExists | 127 | 14 | 6 915 827 | 187.982 |
| KQvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| P4_5x4 | AndExists | 80 | 2 | 893 640 | 54.884 |
| P4_5x4 | polarity_flip | 0 | 0 | 0 | 0.000 |

Le premier contexte installé est compté. Un même ensemble dans un ordre différent reste le même contexte. Le temps de nettoyage est écoulé : une éventuelle pause GC rencontrée pendant son parcours peut être comprise. Il ne s’ajoute donc pas sans précaution aux pauses GC.

| Jeu | Collections complètes | Purges old | Travail GC (s) | Pause avec rendez-vous (s) | Dont rendez-vous (s) | Mémoire native (Mio) | Caches (Mio) | Slots libres |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 281.3 | 170.0 | 26 |
| KQvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 993.9 | 800.0 | 223 |
| P4_5x4 | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 1204.3 | 960.0 | 558 |

La mémoire native est celle du budget du moteur ; le RSS comprend aussi le runtime et les allocations externes. Avant un GC, le nombre de nœuds résidents peut comprendre des nœuds morts : il ne faut pas l’appeler nombre de nœuds vivants.

### Profil CPU par fonction

Échantillonnage du PC par minuteur CPU de chaque thread, demandé à 250 Hz, sur les exécutables de production via `LD_PRELOAD`, sans réécriture de leur code. Le gestionnaire de signal ne fait ni allocation ni déroulement de pile. Les adresses sont résolues ensuite avec `addr2line`, fonctions inlinées comprises. Les pourcentages représentent une estimation du CPU propre à chaque fonction, pondérée par le CPU mesuré du thread ; ils ne sont ni des temps inclusifs ni des temps bloqués. Le profil inclut le thread appelant, les workers et les éventuels threads du runtime. Ses identifiants suivent la création des threads et ne correspondent pas aux indices des workers dans les compteurs.

**KBNvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 155 | 17.2 |
| `node_hash68` | 95 | 10.6 |
| `hash_mix68` | 66 | 7.3 |
| `operand_equal68` | 62 | 6.9 |
| `findInCacheAnd` | 48 | 5.3 |
| `kh_resize_and68` | 44 | 4.9 |
| `kh_get_and68` | 39 | 4.3 |
| `_int_malloc` | 34 | 3.8 |
| `hash_node68` | 31 | 3.4 |
| `kh_put_and68` | 29 | 3.2 |

**KBNvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_intern` | 114 | 12.8 |
| `mt_gen_pos` | 110 | 12.4 |
| `robdd_low` | 81 | 9.1 |
| `mt_gen_move` | 80 | 9.0 |
| `___pthread_mutex_trylock` | 55 | 6.2 |
| `hash_node68` | 47 | 5.3 |
| `lll_mutex_unlock_optimized` | 34 | 3.9 |
| `robdd_var` | 33 | 3.7 |
| `retain` | 25 | 2.8 |
| `and_body68` | 21 | 2.4 |

**KBNvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `___pthread_mutex_trylock` | 168 | 12.2 |
| `robdd_low` | 104 | 7.5 |
| `mt_gen_pos` | 101 | 7.3 |
| `mt_intern` | 98 | 7.1 |
| `__syscall_cancel_arch` | 85 | 6.3 |
| `mt_gen_move` | 75 | 5.4 |
| `__GI___lll_lock_wake` | 71 | 5.2 |
| `hash_node68` | 71 | 5.1 |
| `lll_mutex_unlock_optimized` | 69 | 5.1 |
| `futex_wait` | 47 | 3.4 |

**KQvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `operand_equal68` | 535 | 13.5 |
| `robdd_var` | 462 | 11.7 |
| `kh_get_and68` | 367 | 9.3 |
| `hash_mix68` | 307 | 7.7 |
| `kh_put_and68` | 282 | 7.1 |
| `node_hash68` | 275 | 6.9 |
| `kh_resize_and68` | 220 | 5.5 |
| `and_exists_rec68` | 141 | 3.6 |
| `findInCacheAnd` | 117 | 3.0 |
| `result_cache_find68` | 114 | 2.9 |

**KQvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 746 | 19.0 |
| `mt_gen_move` | 464 | 11.8 |
| `mt_intern` | 318 | 8.1 |
| `___pthread_mutex_trylock` | 212 | 5.4 |
| `robdd_low` | 180 | 4.6 |
| `robdd_var` | 162 | 4.1 |
| `lll_mutex_unlock_optimized` | 159 | 4.1 |
| `hash_node68` | 126 | 3.2 |
| `and_exists_body68` | 111 | 2.8 |
| `mt_cache_find_hashed` | 93 | 2.4 |

**KQvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 611 | 12.0 |
| `___pthread_mutex_trylock` | 581 | 11.5 |
| `mt_gen_move` | 377 | 7.4 |
| `mt_intern` | 294 | 5.8 |
| `lll_mutex_unlock_optimized` | 273 | 5.4 |
| `__syscall_cancel_arch` | 220 | 4.4 |
| `__GI___lll_lock_wake` | 212 | 4.2 |
| `robdd_low` | 195 | 3.8 |
| `robdd_var` | 166 | 3.3 |
| `futex_wake` | 153 | 3.1 |

**P4_5x4 — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 639 | 13.4 |
| `operand_equal68` | 530 | 11.1 |
| `kh_get_and68` | 386 | 8.1 |
| `node_hash68` | 363 | 7.6 |
| `hash_mix68` | 323 | 6.8 |
| `kh_get_unique68` | 253 | 5.3 |
| `kh_put_and68` | 238 | 5.0 |
| `kh_resize_and68` | 202 | 4.2 |
| `operand_key68` | 156 | 3.3 |
| `findInCacheAnd` | 97 | 2.0 |

**P4_5x4 — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 764 | 16.5 |
| `mt_gen_move` | 472 | 10.2 |
| `mt_intern` | 435 | 9.4 |
| `robdd_var` | 263 | 5.7 |
| `___pthread_mutex_trylock` | 258 | 5.6 |
| `mt_walk_get` | 257 | 5.5 |
| `robdd_low` | 194 | 4.2 |
| `lll_mutex_unlock_optimized` | 142 | 3.1 |
| `retain` | 121 | 2.6 |
| `hash_node68` | 109 | 2.4 |

**P4_5x4 — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 598 | 9.0 |
| `___pthread_mutex_trylock` | 550 | 8.3 |
| `mt_gen_move` | 493 | 7.4 |
| `mt_intern` | 437 | 6.6 |
| `__syscall_cancel_arch` | 322 | 4.8 |
| `mt_walk_get` | 318 | 4.8 |
| `__GI___lll_lock_wake` | 315 | 4.7 |
| `robdd_var` | 258 | 3.9 |
| `robdd_low` | 239 | 3.6 |
| `lll_mutex_unlock_optimized` | 227 | 3.4 |

| Jeu | Moteur | Échantillons reçus | Périodes coalescées | Tampon saturé | CPU des threads observés (s) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 900 | 0 | 0 | 3.604 |
| KBNvK | MT1 | 863 | 63 | 0 | 3.712 |
| KBNvK | MT4 | 1 362 | 369 | 0 | 6.945 |
| KQvK | C68 | 3 964 | 32 | 0 | 15.991 |
| KQvK | MT1 | 3 866 | 160 | 0 | 16.107 |
| KQvK | MT4 | 5 048 | 989 | 0 | 24.174 |
| P4_5x4 | C68 | 4 770 | 27 | 0 | 19.190 |
| P4_5x4 | MT1 | 4 621 | 53 | 0 | 18.708 |
| P4_5x4 | MT4 | 6 662 | 1 474 | 0 | 32.572 |

Les périodes coalescées sont signalées par le noyau : plusieurs échéances peuvent produire une seule interruption. Elles ne sont pas réattribuées artificiellement à une fonction. Un petit pourcentage ou une différence de quelques échantillons n’est pas une mesure précise. Le CPU observé démarre au chargement de la bibliothèque pour le thread principal et au démarrage des autres threads ; une petite partie du démarrage du processus est exclue. Les appels système et les attentes actives peuvent apparaître dans la libc ; une fonction de lecture mémoire peut aussi porter le coût d’un accès au cache matériel.

### Perturbation de la mesure

| Jeu | Moteur | Production médiane (s) | Copie sans compteurs (s) | Copie avec compteurs (s) | Production échantillonnée (s) | Copie/production | Compteurs/copie | Profil/production |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.555 | 2.786 | 3.697 | 3.649 | 0.78× | 1.33× | 1.03× |
| KBNvK | MT1 | 3.708 | 2.879 | 3.816 | 3.766 | 0.78× | 1.33× | 1.02× |
| KBNvK | MT4 | 2.744 | 2.733 | 2.913 | 3.021 | 1.00× | 1.07× | 1.10× |
| KQvK | C68 | 15.887 | 16.182 | 15.886 | 16.085 | 1.02× | 0.98× | 1.01× |
| KQvK | MT1 | 16.109 | 16.425 | 16.410 | 16.284 | 1.02× | 1.00× | 1.01× |
| KQvK | MT4 | 9.700 | 9.578 | 10.093 | 10.056 | 0.99× | 1.05× | 1.04× |
| P4_5x4 | C68 | 14.669 | 19.314 | 19.136 | 19.305 | 1.32× | 0.99× | 1.32× |
| P4_5x4 | MT1 | 14.452 | 19.134 | 18.933 | 18.930 | 1.32× | 0.99× | 1.31× |
| P4_5x4 | MT4 | 10.861 | 11.255 | 11.715 | 12.010 | 1.04× | 1.04× | 1.11× |

Hors référence de production, une seule exécution par case de cette calibration : elle confond encore bruit d’exécution et perturbation. La présence des sondes dans une copie, même désactivées, peut changer le code compilé et sa disposition ; le rapport copie/production expose aussi cet effet et le bruit. Les profils et compteurs orientent le diagnostic ; les contrôles de production répétés établissent les performances. On ne multiplie pas un pourcentage du profil instrumenté par le temps de production pour annoncer un gain garanti.

### Conclusions exploitables et hypothèses à vérifier

- **KBNvK** : MT1 prend 1.04× le temps de C68. MT4 accélère MT1 de 1.35×. Les opérations binaires de référence sont 10 327 874 en MT1 contre 14 710 316 en C68 (0.70×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **KQvK** : MT1 prend 1.01× le temps de C68. MT4 accélère MT1 de 1.66×. Les opérations binaires de référence sont 35 807 244 en MT1 contre 48 284 579 en C68 (0.74×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **P4_5x4** : MT1 prend 0.99× le temps de C68. MT4 accélère MT1 de 1.33×. Les opérations binaires de référence sont 49 079 817 en MT1 contre 67 363 061 en C68 (0.73×). La plus grande somme d’attente disputée de MT4 concerne `and`.

Le coût par opération du moteur concurrent doit donc être examiné en plus de la répartition. Les profils mettent les fonctions exactes en regard des compteurs ; ils ne décomposent pas causalement tout le ralentissement.

Aucune collection native complète n’a eu lieu dans ces campagnes de compteurs MT1/MT4 : les temps observés sur ces cas ne comprennent donc pas de travail de ce collecteur. Cela ne mesure pas séparément le GC OCaml et ne préjuge pas des cas sous pression mémoire. Les workers ont des CPU proches ; ce constat ne prouve pas que leur travail est entièrement utile.

Pistes ciblées pour la suite, dans ce même document :

1. Examiner le sondage dans `mt_gen_pos`, sa densité et la localité mémoire. Les compteurs de sondage actuels concernent la table unique.
2. Distinguer les acquisitions non disputées de leurs attentes : MT1 peut payer le premier coût sans contention.
3. Les parcours sans possibilité de fork utilisent désormais le mémo sans publication de pointeurs de protection ni CAS d’insertion ; les parcours parallèles conservent ces protections. Le bénéfice global reste à lire dans les contrôles ci-dessus.

### Mise à jour du couple document/SVG

```sh
taskset -c 8,9,10,11 python3 -B bench/c68mt_metrics.py --timeout 90 --repeats 3
# Redessiner à partir des données déjà embarquées dans le SVG :
python3 -B bench/c68mt_metrics.py --render-only
```

Les données normalisées sont embarquées dans la balise `metadata` du SVG. Le JSON brut et les copies de compilation restent sous `/tmp`. Les relances remplacent ce même document et ce même SVG ; la partie de notes située hors du bloc généré est conservée.

Les compteurs détaillés du moteur s’activent avec `ROBDD_C68MT_METRICS=1` et sont accessibles via `Robdds.C68MT.stats ()`. Ils sont désactivés par défaut. Les compteurs de contention et de contexte restent disponibles sans cette option. Le profileur à signaux est chargé uniquement pour la campagne CPU ; il ne modifie pas les exécutables et n’est pas lié au moteur.

<!-- END GENERATED METRICS -->

## Analyse de la campagne actuelle

C68MT utilise désormais des nœuds de 32 octets et des entrées de cache persistantes de 40 octets. Les charges utiles des branches restent alignées ; leurs tags sont regroupés dans le nœud. Les deux bits du résultat de cache partagent le mot de contrôle avec l’état du slot. Les valeurs publiques restent à 16 octets, les pointeurs à 64 bits et les cases de la table unique à 8 octets. Aucun tableau supplémentaire ni indirection supplémentaire n’est introduit. C68 séquentiel conserve ses structures et sert de référence indépendante.

Les tags des branches reconstruits par les accesseurs excluent les bits internes du collecteur. Les transferts de génération conservent le hash, les 32 bits des tags de clé, le résultat complémenté et sa référence protégée. Une tombstone ne libère pas la référence transférée. La politique de budget, de rotation et de GC reste identique.

Les mesures de production, les compteurs et les profils CPU proviennent de processus distincts. Le masque commun `8,9,10,11` autorise quatre cœurs du socket 1 ; ces cœurs ne sont pas réservés contre les autres processus. Les différences avec une campagne plus ancienne ne suffisent pas à attribuer un gain au compactage. La comparaison dédiée alterne les exécutables avant/après avec les mêmes arguments, le même masque et le même budget natif de 2 Gio.

Validation : sondes natives, ASan/UBSan et TSan avec 1/2/4/6/8/16 workers ; tests OCaml avec métriques activées et désactivées ; AND/AndExists, comptage, renommage, polarités, GC, refus d’allocation et CLI. Le test du format compact couvre les tables 64 bits, les branches binaires et complémentées, le masquage des bits du GC, les tags de clé complets et les références après transfert et destruction des générations.

### Comparaison appariée du compactage

Comparaison de la version de départ (`2e8136e`, nœuds 40 octets, entrées 48 octets) et de la version compactée (32 et 40 octets). Trois répétitions par configuration, ordre avant/après inversé à chaque répétition, processus de production sans compteurs détaillés. Même masque CPU `8–11`, 256 segments, budget natif de 2 Gio, plafond virtuel de 4 Gio et délai de 90 s. Les signatures sont identiques entre versions et avec les contrôles de référence.

| Jeu | Workers | Écoulé médian avant → après (s) | Évolution du temps | RSS médian des pics avant → après (Mio) | Évolution RSS |
| --- | --- | --- | --- | --- | --- |
| KBNvK | 1 | 4.010 → 3.817 | -4.8 % | 337.6 → 286.8 | -15.1 % |
| KBNvK | 4 | 3.042 → 2.791 | -8.2 % | 337.1 → 286.5 | -15.0 % |
| KQvK | 1 | 17.064 → 16.150 | -5.4 % | 1215.9 → 1024.9 | -15.7 % |
| KQvK | 4 | 10.474 → 9.808 | -6.4 % | 1245.3 → 1052.9 | -15.5 % |
| P4_5x4 | 1 | 19.790 → 18.989 | -4.0 % | 1447.6 → 1212.7 | -16.2 % |
| P4_5x4 | 4 | 12.101 → 11.799 | -2.5 % | 1460.6 → 1222.4 | -16.3 % |

Le gain mémoire se retrouve dans les six configurations. Ces variations de temps portent sur cette comparaison alternée ; elles ne mesurent pas le calcul utilisateur complet sur une grille 6 × 5. Les plages min–max et chaque répétition restent disponibles dans les données brutes.

Pour les opérations natives, le temps ci-dessous est la médiane de `apply_seconds` : huit opérations, construction et validation exclues. AND, multi-AND et AndExists utilisent une largeur de 16 et une profondeur de 40 ; comptage et renommage, une largeur de 8192 et une profondeur de 56. Le pic RSS couvre tout le processus, construction et validation comprises.

Une tentative AND de largeur 1024 a pris 74,561 s sur la version de départ ; la comparaison suivante a été interrompue. Cette tentative figure uniquement dans les données exclues, hors médianes ; aucune conclusion avant/après n’est tirée à cette taille.

| Opération native | Workers | Application avant → après (ms) | Évolution du temps | RSS avant → après (Mio) | Évolution RSS |
| --- | --- | --- | --- | --- | --- |
| and | 1 | 2.347 → 2.188 | -6.8 % | 2.7 → 2.6 | -3.1 % |
| and | 4 | 2.059 → 2.125 | +3.2 % | 2.4 → 2.3 | -2.5 % |
| multi_and | 1 | 24.828 → 21.685 | -12.7 % | 5.6 → 5.6 | -0.6 % |
| multi_and | 4 | 13.903 → 14.305 | +2.9 % | 5.6 → 5.4 | -5.1 % |
| and_exists | 1 | 6.162 → 3.605 | -41.5 % | 2.8 → 2.9 | +2.2 % |
| and_exists | 4 | 3.111 → 2.689 | -13.6 % | 3.1 → 2.9 | -6.3 % |
| count | 1 | 1087.702 → 1039.326 | -4.4 % | 38.4 → 35.3 | -8.1 % |
| count | 4 | 361.582 → 356.547 | -1.4 % | 39.9 → 36.4 | -8.8 % |
| rename | 1 | 3627.886 → 3548.069 | -2.2 % | 50.2 → 45.1 | -10.1 % |
| rename | 4 | 1335.762 → 1299.132 | -2.7 % | 52.3 → 46.6 | -11.0 % |

Les petites sondes MT4 AND et multi-AND prennent respectivement environ 2 et 14 ms pour huit applications. Leur médiane augmente d’environ 3 % ; ces durées courtes ne suffisent pas à conclure à une régression reproductible. Les temps d’application et les temps globaux doivent être distingués.

Les économies de structure sont de 20 % par nœud et de 16,7 % par entrée persistante. La RSS inclut aussi tables uniques, mémos temporaires, racines, runtime et allocateur ; elle ne suit donc pas directement ces pourcentages. Les réservations simultanées des anciens et nouveaux tableaux restent comptabilisées.

Données actuelles : `/tmp/c68mt-compact/current.json` (54 exécutions de référence), `/tmp/c68mt-compact/comparison.json` (96 exécutions appariées), `/tmp/c68mt-compact/provenance.json` (sources et exécutables), et `/tmp/c68mt-compact/compare.py` (commande de comparaison). Les données plus anciennes ne sont pas conservées dans ce document ni dans son SVG. Les 14 tests du collecteur et du rendu passent.
