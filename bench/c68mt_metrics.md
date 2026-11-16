# C68MT — document de référence des métriques

Ce document et son SVG sont les deux supports de suivi. Les relances les mettent à jour au même endroit.

<!-- BEGIN GENERATED METRICS -->

Mise à jour du **2026-11-15T22:20:40Z**. Les compteurs et profils CPU proviennent d’exécutions distinctes des contrôles de production.
| Cas | Date de sa collecte (UTC) | Répétitions de contrôle | Délai (s) |
| --- | --- | --- | --- |
| KBNvK · horizon 5 | 2026-11-15T22:20:40Z | 3 | 90.0 |
| KQvK · point fixe | 2026-11-15T22:20:40Z | 3 | 90.0 |
| Puissance 4 · 5 × 4 · alignement 4 · gravité | 2026-11-15T22:20:40Z | 3 | 90.0 |


![Vue des métriques](c68mt_metrics.svg)

### Conditions et périmètre

OCaml monothread ; un appel C distribue ses sous-tâches. C68 séquentiel, C68MT à un worker (MT1) et à quatre workers (MT4). 256 segments, budget natif identique de 2 Gio, plafond virtuel de 4 Gio et délai de 90.0 s par processus. KBNvK : horizon 5 ; KQvK : point fixe ; Puissance 4 : grille 5 × 4, alignement 4, gravité, résolution complète. Les signatures concordent entre toutes les configurations et campagnes.

Les contrôles utilisent les exécutables de production avec les compteurs détaillés désactivés. La campagne de compteurs utilise une copie temporaire munie des points de collecte ; le profil CPU utilise les exécutables de production avec une bibliothèque de mesure préchargée (`LD_PRELOAD`). Les temps de ces campagnes ne servent pas à annoncer une accélération. MT1 sert ici au diagnostic du coût du moteur concurrent, indépendamment du gain entre workers.

Environnement : `{"machine": "x86_64", "cpu": "Intel(R) Xeon(R) CPU E5-2665 0 @ 2.40GHz", "logical_cpus": 32, "affinity": [8, 9, 10, 11], "cpu_quota": null}`.

Masque CPU hérité par tous les processus mesurés : `8,9,10,11`. Le placement précis des workers figure dans le tableau par socket. Ce masque borne le placement ; il ne réserve pas les cœurs contre les autres processus.

| Source du moteur | SHA-256 au moment de la mesure |
| --- | --- |
| lib/robdd/c/robdd_68.c | `e0bba1e97348bf9f2d3ea787375ad0e7729a2075a4c61325e1fd0c22c1d830f2` |
| lib/robdd/c/robdd_68mt.c | `a11039948db38b2f792d370007a47eb4d91f41cbb2998638dc3518bde610d4cb` |
| lib/robdd/c/c68mt_runtime.h | `0178e35640a1b9129222578434b7ccd5c7f23ebcf82c21deba8d182b807f1d11` |
| lib/robdd/c/c68mt_walk.h | `11b4aed0846e7ef48bdbc783c7a13f4f1aef69dc283c6054e38fb92a56beb457` |
| lib/robdd/c/backend_68mt.c | `451782641288cf1dd40e0d2f3bece5324ab74c98f69d20b43ace712b945b9a69` |
| lib/robdd/c/stubs.c | `d403cf77879ccca29d0f44f568a4547d2fd2bf5cf3daa107178a5598f3e60a7a` |
| lib/robdd/c68MT.ml | `a112f7b7b630f83dc533b2c13885d468e98cebfd9d42dc73827eb2c3bab12038` |

### Temps, CPU et mémoire des contrôles

| Jeu | Moteur | Écoulé médian (s) | Min–max (s) | CPU médian (s) | CPU/écoulé | RSS médian des pics (Mio) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.160 | 2.838–3.297 | 3.159 | 1.00 | 353 |
| KBNvK | MT1 | 3.766 | 2.961–3.810 | 3.762 | 1.00 | 338 |
| KBNvK | MT4 | 3.091 | 2.748–3.119 | 7.354 | 2.38 | 337 |
| KQvK | C68 | 12.550 | 12.305–14.729 | 12.543 | 1.00 | 725 |
| KQvK | MT1 | 15.786 | 13.170–15.909 | 15.777 | 1.00 | 1216 |
| KQvK | MT4 | 9.461 | 9.305–9.628 | 23.365 | 2.47 | 1245 |
| P4_5x4 | C68 | 17.587 | 14.579–17.971 | 17.577 | 1.00 | 784 |
| P4_5x4 | MT1 | 14.999 | 14.837–18.227 | 14.989 | 1.00 | 1448 |
| P4_5x4 | MT4 | 11.854 | 11.641–12.034 | 31.911 | 2.71 | 1463 |

### Accélération de MT4

| Jeu | C68 / MT4 | MT1 / MT4 |
| --- | --- | --- |
| KBNvK | 1.02× | 1.22× |
| KQvK | 1.33× | 1.67× |
| P4_5x4 | 1.48× | 1.27× |

Un rapport supérieur à un indique un gain de temps pour MT4. MT1 / MT4 compare les configurations du moteur concurrent ; C68 / MT4 indique si ce gain compense son surcoût face au moteur séquentiel.

CPU/écoulé est le nombre moyen de cœurs consommés par le processus, pas la quantité de travail utile. Le CPU inclut calculs, synchronisations actives et runtime OCaml. Les durées d’attente ci-dessous sont des secondes-thread qui peuvent se chevaucher ; elles ne s’additionnent pas au temps écoulé.

### Puissance 4 : grille 5 × 4, alignement 4, gravité

Cas demandé : `dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity`. La campagne sélectionne explicitement `--implementation c68` ou `--implementation c68mt`, avec 1 ou 4 workers et 256 segments pour C68MT. La résolution est complète, sans limite de plis.

MT4 prend 11.854 s contre 17.587 s pour C68 (0.67×). Le CPU cumulé vaut 31.911 s contre 17.577 s (1.82×). Le temps écoulé est réduit de 32.6 % ; le temps CPU cumulé est augmenté de 81.6 %.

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
| KBNvK | MT4 | 2 893 847 | 2 151 087 | 93.0 % |
| KQvK | MT1 | 7 366 095 | 3 670 562 | 92.9 % |
| KQvK | MT4 | 7 636 147 | 3 667 635 | 93.0 % |
| P4_5x4 | MT1 | 11 734 780 | 5 210 198 | 92.9 % |
| P4_5x4 | MT4 | 11 781 823 | 5 215 038 | 93.0 % |

Le nouveau compteur `local_interned` est privé à chaque worker et activé uniquement dans la campagne de compteurs. Il réutilise le padding existant ; il ne compte ni les hits, ni les créations du thread appelant, ni les replis. Il mesure une acquisition évitée par publication, indépendamment des variations de travail entre deux exécutions. Le sondage des caches de résultats (`mt_gen_pos`) reste présent à la recherche et à l’insertion.

### Hash mémorisés et alignement des caches

Les entrées de 48 octets mémorisent le hash complet. Le préfixe hash/état occupe 16 octets ; une égalité de hash est toujours suivie de la comparaison complète de la clé. Les corps AND, AndExists et polarity_flip réutilisent le hash entre recherche et insertion, et le rehash déplace les entrées avec ce hash. Les conteneurs de caches et leur tableau de segments sont alignés sur 64 octets avec une allocation compatible et un padding comptabilisé.

| Mesure sur cette cible | Valeur actuelle |
| --- | --- |
| Nœud | 40 |
| Clé temporaire | 24 |
| Entrée persistante | 48 |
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
| Entrées du corps AND | 5 239 167 | 5 229 983 | 5 316 877 |
| Entrées du corps AndExists | 382 861 | 301 831 | 308 561 |
| Appels à make | 2 717 018 | 2 702 583 | 2 781 326 |
| Retenues binaires | 9 672 924 | 5 354 822 | 5 511 066 |
| Libérations binaires | 5 037 392 | 4 973 052 | 5 115 435 |
| Prétests MT | 0 | 15 294 | 178 923 |
| Recherches de cache des prétests | 0 | 10 322 | 141 630 |
| Hits de cache des prétests | 0 | 6 382 | 39 053 |
| Nœuds insérés | 2 319 371 | 2 312 776 | 2 314 214 |
| Créations candidates perdues en concurrence | — | 0 | 2 185 |

**KQvK — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 13 855 119 | 13 547 879 | 13 769 175 |
| Entrées du corps AndExists | 18 118 335 | 18 118 263 | 18 144 910 |
| Appels à make | 12 036 691 | 11 896 163 | 12 171 436 |
| Retenues binaires | 27 339 553 | 19 539 002 | 19 874 601 |
| Libérations binaires | 20 945 026 | 16 268 242 | 16 607 838 |
| Prétests MT | 0 | 197 267 | 902 851 |
| Recherches de cache des prétests | 0 | 47 283 | 506 118 |
| Hits de cache des prétests | 0 | 25 687 | 141 960 |
| Nœuds insérés | 4 065 499 | 3 951 375 | 3 941 665 |
| Créations candidates perdues en concurrence | — | 0 | 6 285 |

**P4_5x4 — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 18 305 252 | 17 734 288 | 17 195 636 |
| Entrées du corps AndExists | 11 083 016 | 11 075 714 | 10 598 328 |
| Appels à make | 12 876 732 | 12 591 806 | 12 643 052 |
| Retenues binaires | 36 960 100 | 27 496 618 | 27 580 412 |
| Libérations binaires | 30 402 961 | 21 583 199 | 21 666 580 |
| Prétests MT | 0 | 5 395 | 1 597 810 |
| Recherches de cache des prétests | 0 | 4 931 | 630 749 |
| Hits de cache des prétests | 0 | 4 356 | 146 407 |
| Nœuds insérés | 5 663 789 | 5 607 402 | 5 610 450 |
| Créations candidates perdues en concurrence | — | 0 | 809 |

Les compteurs couvrent tout le lancement, construction des graphes incluse. Une entrée dans un corps récursif n’est pas un sous-problème distinct : des cas triviaux, des hits et des calculs répétés sont compris. Les prétests MT peuvent résoudre un cas avant d’entrer dans ce corps. Les sondages de la table unique sont des comparaisons de slots occupés par tentative d’internement, pas des sondages de cache. `duplicate_creations` ne compte que les candidats de nœuds perdus lors d’une course d’internement.

### Table unique — campagne de compteurs MT

| Jeu | Moteur | Tentatives | Hits | Insertions | Sondages occupés/tentative | Maximum de sondages |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | MT1 | 2 817 537 | 336 652 | 2 312 776 | 2.25 | 157 |
| KBNvK | MT4 | 2 893 847 | 411 310 | 2 314 214 | 2.29 | 208 |
| KQvK | MT1 | 7 366 095 | 3 130 835 | 3 951 375 | 2.20 | 161 |
| KQvK | MT4 | 7 636 147 | 3 410 899 | 3 941 665 | 2.23 | 208 |
| P4_5x4 | MT1 | 11 734 780 | 5 727 102 | 5 607 402 | 2.29 | 187 |
| P4_5x4 | MT4 | 11 781 823 | 5 771 907 | 5 610 450 | 2.29 | 204 |

### Réutilisation des caches

| Jeu | Moteur | Cache | Hits | Misses | Taux de hits | Rotations | Entrées au snapshot |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | and | 1 526 119 | 2 603 704 | 37.0 % | 0 | 2 603 704 |
| KBNvK | C68 | and_exists | 53 578 | 191 424 | 21.9 % | 0 | 191 424 |
| KBNvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT1 | and | 1 523 362 | 2 607 616 | 36.9 % | 0 | 2 603 689 |
| KBNvK | MT1 | and_exists | 38 874 | 150 922 | 20.5 % | 0 | 150 909 |
| KBNvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT4 | and | 1 587 825 | 2 780 792 | 36.3 % | 0 | 2 618 946 |
| KBNvK | MT4 | and_exists | 40 784 | 155 514 | 20.8 % | 0 | 150 909 |
| KBNvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | C68 | and | 3 462 488 | 6 573 811 | 34.5 % | 2 | 4 051 623 |
| KQvK | C68 | and_exists | 1 964 783 | 9 059 104 | 17.8 % | 2 | 2 143 277 |
| KQvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT1 | and | 3 390 518 | 6 455 202 | 34.4 % | 0 | 6 433 661 |
| KQvK | MT1 | and_exists | 1 964 783 | 9 059 159 | 17.8 % | 0 | 2 143 277 |
| KQvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT4 | and | 3 416 344 | 6 919 859 | 33.1 % | 0 | 6 419 954 |
| KQvK | MT4 | and_exists | 1 965 802 | 9 242 191 | 17.5 % | 0 | 2 143 277 |
| KQvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | C68 | and | 3 288 480 | 8 756 345 | 27.3 % | 4 | 2 655 527 |
| P4_5x4 | C68 | and_exists | 1 229 484 | 5 541 468 | 18.2 % | 1 | 4 644 702 |
| P4_5x4 | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT1 | and | 3 230 570 | 8 473 604 | 27.6 % | 0 | 8 473 099 |
| P4_5x4 | MT1 | and_exists | 1 229 163 | 5 537 892 | 18.2 % | 0 | 4 644 182 |
| P4_5x4 | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT4 | and | 3 244 715 | 8 785 799 | 27.0 % | 0 | 8 476 562 |
| P4_5x4 | MT4 | and_exists | 1 231 935 | 5 755 116 | 17.6 % | 0 | 4 644 182 |
| P4_5x4 | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |

Les recherches des prétests sont comprises dans les hits/misses MT : un miss n’est donc pas nécessairement une nouvelle expansion récursive. Les taux doivent être lus avec les compteurs de travail et non isolément.

### Contention séparée par table — MT4

| Jeu | Table | Acquisitions disputées | Attente cumulée (s-thread) | Attente moyenne disputée (µs) | Maximum (µs) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | unique | 14 600 | 0.627153 | 42.96 | 2706.87 |
| KBNvK | and | 39 560 | 0.342271 | 8.65 | 1917.18 |
| KBNvK | and_exists | 2 155 | 0.006348 | 2.95 | 246.12 |
| KBNvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| KQvK | unique | 62 429 | 1.843912 | 29.54 | 5758.48 |
| KQvK | and | 149 696 | 1.612452 | 10.77 | 4271.25 |
| KQvK | and_exists | 150 686 | 1.079661 | 7.16 | 3396.52 |
| KQvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| P4_5x4 | unique | 30 359 | 1.498814 | 49.37 | 9943.50 |
| P4_5x4 | and | 83 626 | 1.988158 | 23.77 | 9725.86 |
| P4_5x4 | and_exists | 47 222 | 0.587587 | 12.44 | 3168.22 |
| P4_5x4 | polarity_flip | 0 | 0.000000 | — | 0.00 |

Une acquisition immédiatement réussie ne déclenche pas d’horloge. Les durées comprennent l’attente avant acquisition, pas la tenue du verrou. Un maximum élevé peut notamment accompagner un rehash, mais ne prouve pas sa cause. Le profil CPU montre aussi le coût des acquisitions non disputées, absent de ces sommes.

### Répartition et jonctions — MT4, campagne de compteurs

| Jeu | Worker | CPU des tâches (s) | Tâches | Jonctions | Attentes sur condition | Attente jonction (s-thread) | Attente pool (s-thread) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 1 | 1.586 | 26 300 | 26 072 | 13 939 | 0.314 | 0.788 |
| KBNvK | 2 | 1.490 | 25 788 | 22 028 | 10 914 | 0.252 | 0.877 |
| KBNvK | 3 | 1.482 | 25 009 | 22 581 | 11 609 | 0.247 | 0.917 |
| KBNvK | 4 | 1.402 | 24 243 | 19 023 | 9 176 | 0.187 | 1.031 |
| KQvK | 1 | 5.000 | 120 581 | 89 327 | 49 016 | 0.629 | 2.279 |
| KQvK | 2 | 4.868 | 93 915 | 84 636 | 47 169 | 0.656 | 2.434 |
| KQvK | 3 | 4.837 | 84 129 | 69 156 | 39 680 | 0.517 | 2.661 |
| KQvK | 4 | 4.816 | 74 313 | 66 884 | 39 321 | 0.500 | 2.755 |
| P4_5x4 | 1 | 7.517 | 159 828 | 159 105 | 152 804 | 2.739 | 0.520 |
| P4_5x4 | 2 | 7.551 | 162 311 | 160 390 | 129 541 | 2.484 | 0.672 |
| P4_5x4 | 3 | 7.351 | 158 217 | 155 838 | 145 670 | 2.851 | 0.471 |
| P4_5x4 | 4 | 7.631 | 157 921 | 161 700 | 143 301 | 2.752 | 0.457 |

Le CPU par worker est mesuré autour des tâches prises dans le pool ; il inclut les aides imbriquées sans les compter deux fois. Les tâches ont des tailles différentes : leur nombre seul ne mesure pas l’équilibre. Les attentes de jonction mesurent la condition, réacquisition du mutex comprise, et excluent le travail effectué en aidant. L’attente du pool inclut l’initialisation et la période ouverte au snapshot. Ces colonnes ne forment pas une partition exacte de la durée du processus : GC, réentrée dans le moteur et ordonnanceur système interviennent aussi.

### Contextes, mémoire et GC — MT4

| Jeu | Opération | Comparaisons à l’entrée | Contextes installés | Entrées libérées | Nettoyage cumulé (ms) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | AndExists | 13 | 1 | 0 | 0.023 |
| KBNvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| KQvK | AndExists | 127 | 14 | 6 915 827 | 178.163 |
| KQvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| P4_5x4 | AndExists | 80 | 2 | 893 640 | 47.977 |
| P4_5x4 | polarity_flip | 0 | 0 | 0 | 0.000 |

Le premier contexte installé est compté. Un même ensemble dans un ordre différent reste le même contexte. Le temps de nettoyage est écoulé : une éventuelle pause GC rencontrée pendant son parcours peut être comprise. Il ne s’ajoute donc pas sans précaution aux pauses GC.

| Jeu | Collections complètes | Purges old | Travail GC (s) | Pause avec rendez-vous (s) | Dont rendez-vous (s) | Mémoire native (Mio) | Caches (Mio) | Slots libres |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 333.0 | 204.0 | 282 |
| KQvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 1184.0 | 960.0 | 223 |
| P4_5x4 | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 1439.1 | 1152.0 | 46 |

La mémoire native est celle du budget du moteur ; le RSS comprend aussi le runtime et les allocations externes. Avant un GC, le nombre de nœuds résidents peut comprendre des nœuds morts : il ne faut pas l’appeler nombre de nœuds vivants.

### Profil CPU par fonction

Échantillonnage du PC par minuteur CPU de chaque thread, demandé à 250 Hz, sur les exécutables de production via `LD_PRELOAD`, sans réécriture de leur code. Le gestionnaire de signal ne fait ni allocation ni déroulement de pile. Les adresses sont résolues ensuite avec `addr2line`, fonctions inlinées comprises. Les pourcentages représentent une estimation du CPU propre à chaque fonction, pondérée par le CPU mesuré du thread ; ils ne sont ni des temps inclusifs ni des temps bloqués. Le profil inclut le thread appelant, les workers et les éventuels threads du runtime. Ses identifiants suivent la création des threads et ne correspondent pas aux indices des workers dans les compteurs.

**KBNvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 126 | 18.9 |
| `node_hash68` | 76 | 11.4 |
| `hash_mix68` | 57 | 8.5 |
| `findInCacheAnd` | 49 | 7.3 |
| `operand_equal68` | 48 | 7.2 |
| `kh_resize_and68` | 29 | 4.3 |
| `kh_put_and68` | 29 | 4.3 |
| `kh_get_and68` | 29 | 4.3 |
| `_int_malloc` | 26 | 3.9 |
| `hash_node68` | 18 | 2.7 |

**KBNvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_intern` | 117 | 16.3 |
| `mt_gen_pos` | 111 | 15.4 |
| `mt_gen_move` | 72 | 10.0 |
| `robdd_var` | 63 | 8.8 |
| `___pthread_mutex_trylock` | 46 | 6.4 |
| `hash_node68` | 44 | 6.1 |
| `lll_mutex_unlock_optimized` | 29 | 4.1 |
| `retain` | 19 | 2.6 |
| `and_body68` | 16 | 2.2 |
| `mt_identity` | 12 | 1.7 |

**KBNvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_intern` | 147 | 11.1 |
| `___pthread_mutex_trylock` | 135 | 10.1 |
| `mt_gen_pos` | 134 | 10.1 |
| `robdd_var` | 107 | 8.1 |
| `mt_gen_move` | 84 | 6.3 |
| `lll_mutex_unlock_optimized` | 72 | 5.4 |
| `__syscall_cancel_arch` | 68 | 5.1 |
| `hash_node68` | 61 | 4.6 |
| `__GI___lll_lock_wake` | 52 | 3.9 |
| `futex_wake` | 51 | 3.9 |

**KQvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `operand_equal68` | 461 | 13.9 |
| `robdd_var` | 361 | 10.9 |
| `hash_mix68` | 279 | 8.4 |
| `node_hash68` | 251 | 7.6 |
| `kh_put_and68` | 249 | 7.5 |
| `kh_get_and68` | 234 | 7.1 |
| `kh_resize_and68` | 188 | 5.7 |
| `result_cache_find68` | 112 | 3.4 |
| `and_exists_rec68` | 105 | 3.2 |
| `findInCacheAnd` | 102 | 3.1 |

**KQvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 609 | 19.4 |
| `mt_gen_move` | 444 | 14.1 |
| `mt_intern` | 277 | 8.8 |
| `robdd_var` | 241 | 7.7 |
| `___pthread_mutex_trylock` | 198 | 6.3 |
| `lll_mutex_unlock_optimized` | 122 | 3.9 |
| `hash_node68` | 104 | 3.3 |
| `mt_cache_find_hashed` | 75 | 2.4 |
| `retain` | 70 | 2.2 |
| `and_exists_body68` | 68 | 2.2 |

**KQvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 598 | 12.3 |
| `___pthread_mutex_trylock` | 556 | 11.5 |
| `mt_gen_move` | 503 | 10.4 |
| `robdd_var` | 315 | 6.5 |
| `lll_mutex_unlock_optimized` | 289 | 6.0 |
| `mt_intern` | 254 | 5.2 |
| `__GI___lll_lock_wake` | 193 | 4.0 |
| `__syscall_cancel_arch` | 179 | 3.7 |
| `__memset_sse2_unaligned_erms` | 145 | 3.0 |
| `futex_wait` | 135 | 2.8 |

**P4_5x4 — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 561 | 15.1 |
| `operand_equal68` | 435 | 11.7 |
| `node_hash68` | 300 | 8.1 |
| `hash_mix68` | 246 | 6.6 |
| `kh_get_and68` | 211 | 5.7 |
| `kh_put_and68` | 204 | 5.5 |
| `kh_resize_and68` | 157 | 4.2 |
| `kh_get_unique68` | 143 | 3.8 |
| `operand_key68` | 120 | 3.2 |
| `result_cache_find68` | 101 | 2.7 |

**P4_5x4 — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 681 | 16.7 |
| `mt_gen_move` | 458 | 11.2 |
| `mt_intern` | 422 | 10.3 |
| `robdd_var` | 350 | 8.6 |
| `___pthread_mutex_trylock` | 206 | 5.0 |
| `mt_walk_get` | 176 | 4.3 |
| `hash_node68` | 131 | 3.2 |
| `lll_mutex_unlock_optimized` | 122 | 3.0 |
| `retain` | 106 | 2.6 |
| `mt_walk_callback` | 90 | 2.2 |

**P4_5x4 — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 601 | 9.4 |
| `___pthread_mutex_trylock` | 561 | 8.8 |
| `mt_gen_move` | 553 | 8.7 |
| `mt_intern` | 411 | 6.5 |
| `robdd_var` | 404 | 6.3 |
| `__syscall_cancel_arch` | 301 | 4.7 |
| `__GI___lll_lock_wake` | 286 | 4.5 |
| `lll_mutex_unlock_optimized` | 280 | 4.4 |
| `mt_walk_get` | 275 | 4.3 |
| `futex_wake` | 215 | 3.4 |

| Jeu | Moteur | Échantillons reçus | Périodes coalescées | Tampon saturé | CPU des threads observés (s) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 668 | 2 | 0 | 2.685 |
| KBNvK | MT1 | 698 | 41 | 0 | 2.964 |
| KBNvK | MT4 | 1 322 | 358 | 0 | 6.734 |
| KQvK | C68 | 3 317 | 2 | 0 | 13.281 |
| KQvK | MT1 | 3 083 | 137 | 0 | 12.891 |
| KQvK | MT4 | 4 805 | 811 | 0 | 22.510 |
| P4_5x4 | C68 | 3 721 | 1 | 0 | 14.894 |
| P4_5x4 | MT1 | 4 070 | 46 | 0 | 16.473 |
| P4_5x4 | MT4 | 6 360 | 1 285 | 0 | 30.607 |

Les périodes coalescées sont signalées par le noyau : plusieurs échéances peuvent produire une seule interruption. Elles ne sont pas réattribuées artificiellement à une fonction. Un petit pourcentage ou une différence de quelques échantillons n’est pas une mesure précise. Le CPU observé démarre au chargement de la bibliothèque pour le thread principal et au démarrage des autres threads ; une petite partie du démarrage du processus est exclue. Les appels système et les attentes actives peuvent apparaître dans la libc ; une fonction de lecture mémoire peut aussi porter le coût d’un accès au cache matériel.

### Perturbation de la mesure

| Jeu | Moteur | Production médiane (s) | Copie sans compteurs (s) | Copie avec compteurs (s) | Production échantillonnée (s) | Copie/production | Compteurs/copie | Profil/production |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.160 | 2.750 | 2.677 | 2.714 | 0.87× | 0.97× | 0.86× |
| KBNvK | MT1 | 3.766 | 3.048 | 3.013 | 3.007 | 0.81× | 0.99× | 0.80× |
| KBNvK | MT4 | 3.091 | 2.978 | 2.942 | 2.912 | 0.96× | 0.99× | 0.94× |
| KQvK | C68 | 12.550 | 14.861 | 12.597 | 13.355 | 1.18× | 0.85× | 1.06× |
| KQvK | MT1 | 15.786 | 15.792 | 13.300 | 13.052 | 1.00× | 0.84× | 0.83× |
| KQvK | MT4 | 9.461 | 9.771 | 9.214 | 9.212 | 1.03× | 0.94× | 0.97× |
| P4_5x4 | C68 | 17.587 | 16.420 | 15.137 | 14.990 | 0.93× | 0.92× | 0.85× |
| P4_5x4 | MT1 | 14.999 | 18.329 | 15.146 | 16.659 | 1.22× | 0.83× | 1.11× |
| P4_5x4 | MT4 | 11.854 | 11.089 | 11.432 | 11.421 | 0.94× | 1.03× | 0.96× |

Hors référence de production, une seule exécution par case de cette calibration : elle confond encore bruit d’exécution et perturbation. La présence des sondes dans une copie, même désactivées, peut changer le code compilé et sa disposition ; le rapport copie/production expose aussi cet effet et le bruit. Les profils et compteurs orientent le diagnostic ; les contrôles de production répétés établissent les performances. On ne multiplie pas un pourcentage du profil instrumenté par le temps de production pour annoncer un gain garanti.

### Conclusions exploitables et hypothèses à vérifier

- **KBNvK** : MT1 prend 1.19× le temps de C68. MT4 accélère MT1 de 1.22×. Les opérations binaires de référence sont 10 327 874 en MT1 contre 14 710 316 en C68 (0.70×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **KQvK** : MT1 prend 1.26× le temps de C68. MT4 accélère MT1 de 1.67×. Les opérations binaires de référence sont 35 807 244 en MT1 contre 48 284 579 en C68 (0.74×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **P4_5x4** : MT1 prend 0.85× le temps de C68. MT4 accélère MT1 de 1.27×. Les opérations binaires de référence sont 49 079 817 en MT1 contre 67 363 061 en C68 (0.73×). La plus grande somme d’attente disputée de MT4 concerne `and`.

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

Le rapport MT1 / MT4 compare les configurations à un et quatre workers du même moteur. Le rapport C68 / MT4 indique si cette accélération compense les coûts du moteur concurrent. Les différences de placement et de charge extérieure restent possibles ; le CPU cumulé et les plages min–max complètent le temps mural.

Les profils désignent les sondages des caches de résultats, l’internement et la synchronisation comme coûts à examiner. Les attentes cumulées des threads ne s’additionnent pas au temps mural et les profils ne démontrent pas à eux seuls une cause précise.

Le masque commun de cette campagne est `8,9,10,11`, quatre cœurs du socket 1. Il évite les cœurs du premier socket observés chargés pendant le diagnostic. Tous les moteurs héritent du même masque ; les commandes de reproduction le conservent. Ces cœurs ne sont pas réservés exclusivement. Les contrôles MT1 consomment environ un cœur en moyenne, ce qui rend la comparaison avec C68 plus exploitable. Une reprise ou une fusion avec un masque CPU différent est refusée afin de ne pas mélanger les conditions.

Les profils de cette campagne de référence désignent les sondages des caches de résultats et l’internement. Les compteurs de sondage détaillés disponibles portent sur la table unique ; ils ne distinguent pas encore le coût des longues chaînes de sondage dans les caches de résultats de celui du grand nombre d’accès.

Une correction issue de cette analyse supprime la publication des pointeurs de protection et le CAS d’insertion des mémos temporaires lorsqu’un appel ne peut pas créer de sous-tâche : un seul worker, support sous le seuil de parallélisation, ou réentrée locale. Ces mémos ont alors un seul mutateur ; le GC ne modifie pas leurs slots. Les parcours réellement parallèles gardent le protocole de protection partagé. Le pool, le budget mémoire, les pins des résultats et la récupération après refus d’allocation restent actifs.

Validation de cette correction : sondes natives, ASan/UBSan et TSan à 1/2/4/6/8/16 workers, incluant arêtes complémentaires, renommage, domaines de comptage, GC, échecs d’allocation et forks récursifs effectifs. Les mesures complètes publiées ci-dessus portent sur ce code.


La capture utilisateur actuelle de 15 secondes du PID `1444523` (`/tmp/fourinarow-new.perf.data`, build ID `8f262982b6e834722c07b2d1077ac2ca4988c332`) contient 4142 échantillons et aucun échantillon dont la pile comporte `mt_recover`, `mt_drop_generation` ou `mt_walk_callback`. Le build ID correspond au binaire analysé. La fenêtre couvre surtout AndExists : 80,39 % des cycles ont `and_exists_body68` dans leur pile. Cette part inclut les appels imbriqués et ne se somme pas aux parts propres des fonctions. Ces échantillons utilisateur ne sont pas mélangés aux contrôles de référence.

Les parts de CPU propre échantillonné sont 25,29 % pour `mt_gen_pos`, 11,94 % pour `make`, 7,87 % pour `pthread_mutex_trylock`, 5,09 % pour la libération du mutex et 3,87 % pour `memset`. Les recherches de cache représentent environ 38 % en incluant leurs appels. Les quatre workers portent respectivement environ 23,43 %, 23,34 %, 25,53 % et 27,70 % des cycles échantillonnés ; cette répartition ne mesure pas leur taux d’occupation en temps mural.

Environ 20,66 % des cycles totaux sont attribués au premier chargement du champ d’état d’une case dans `mt_gen_pos`, contre 2,65 % au chargement dans la boucle de sondage. Le principal appelant de ce chemin est la recherche dans la génération récente (24,03 points de pourcentage). Ces instructions orientent vers la localité des métadonnées ; elles ne fournissent ni le nombre moyen de sondages ni le taux de défauts de cache matériel. Les 12,96 % de CPU propre des prises/libérations de mutex ne constituent pas une mesure du temps d’attente en contention.

Dans `make`, le chargement d’une case de la table unique porte 6,38 % des cycles et la lecture de l’en-tête d’un nœud 1,98 %. Le désassemblage confirme le filtre de trois bits avant cette lecture. Les phases diffèrent de celles des autres captures ; les pourcentages seuls ne quantifient donc pas le gain global du filtre. Les 3,87 % de mise à zéro proviennent de l’allocation de tableaux par l’insertion de cache et ne dominent pas la fenêtre.

La piste prioritaire est de mesurer la densité, les hits et les sondages des caches de résultats, puis de tester des métadonnées d’état plus compactes pour limiter les lectures d’entrées de 48 octets. Cette capture ne démontre pas un nouveau défaut de synchronisation et ne justifie pas à elle seule de changer le nombre de workers.

La table unique stocke désormais une empreinte de trois bits dans les bits d’alignement de chaque pointeur. Cela évite de lire certains nœuds lors des collisions, sans agrandir les cases de 8 octets ni les nœuds de 40 octets. L’égalité canonique repose toujours sur la comparaison complète de la variable et des branches. Les tests couvrent les huit empreintes, une collision entre empreintes identiques, les agrandissements, le GC et les créations concurrentes.

Les rendez-vous de purge des générations `old` restent conditionnés à la présence d’un ancien tableau libérable. La validation sous pression inclut des demandes concurrentes, des tableaux vides avec tombstones, la conservation des entrées récentes, l’exactitude d’AND/AndExists malgré les refus de mémorisation, et le GC complet sans génération ancienne.


Validation courante : les 54 exécutions de référence ont des signatures concordantes. Les sondes natives, ASan/UBSan et TSan passent avec 1/2/4/6/8/16 workers ; les tests OCaml C68MT passent avec métriques activées et désactivées, ainsi que la CLI et les 14 tests du collecteur/rendu. Les comparaisons appariées du filtre sont conservées uniquement sous `/tmp/c68mt-fingerprint/native.json` et `/tmp/c68mt-fingerprint/p4.json`. Elles indiquent un bénéfice surtout sur le grand graphe ; un petit graphe monothread peut payer davantage de tests que de lectures évitées. Ces essais ne prédisent pas l’accélération du calcul utilisateur complet. Données de référence actuelles : `/tmp/c68mt-fingerprint/current.json`.
