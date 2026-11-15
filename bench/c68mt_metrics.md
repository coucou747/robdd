# C68MT — document de référence des métriques

Ce document et son SVG sont les deux supports de suivi. Les relances les mettent à jour au même endroit.

<!-- BEGIN GENERATED METRICS -->

Mise à jour du **2026-11-14T15:38:22Z**. Les compteurs et profils CPU proviennent d’exécutions distinctes des contrôles de production.
| Cas | Date de sa collecte (UTC) | Répétitions de contrôle | Délai (s) |
| --- | --- | --- | --- |
| KBNvK · horizon 5 | 2026-11-14T15:38:22Z | 3 | 45 |
| KQvK · point fixe | 2026-11-14T15:38:22Z | 3 | 45 |
| Puissance 4 · 5 × 4 · alignement 4 · gravité | 2026-11-14T15:38:22Z | 3 | 45 |


![Vue des métriques](c68mt_metrics.svg)

### Conditions et périmètre

OCaml monothread ; un appel C distribue ses sous-tâches. C68 séquentiel, C68MT à un worker (MT1) et à quatre workers (MT4). 256 segments, budget natif identique de 2 Gio, plafond virtuel de 4 Gio et délai de 45 s par processus. KBNvK : horizon 5 ; KQvK : point fixe ; Puissance 4 : grille 5 × 4, alignement 4, gravité, résolution complète. Les signatures concordent entre toutes les configurations et campagnes.

Les contrôles utilisent les exécutables de production avec les compteurs détaillés désactivés. La campagne de compteurs utilise une copie temporaire munie des points de collecte ; le profil CPU utilise les exécutables de production avec une bibliothèque de mesure préchargée (`LD_PRELOAD`). Les temps de ces campagnes ne servent pas à annoncer une accélération. MT1 sert ici au diagnostic du coût du moteur concurrent, indépendamment du gain entre workers.

Environnement : `{"machine": "x86_64", "cpu": "Intel(R) Xeon(R) CPU E5-2665 0 @ 2.40GHz", "logical_cpus": 32, "affinity": [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31], "cpu_quota": null}`.

| Source du moteur | SHA-256 au moment de la mesure |
| --- | --- |
| lib/robdd/c/robdd_68.c | `e0bba1e97348bf9f2d3ea787375ad0e7729a2075a4c61325e1fd0c22c1d830f2` |
| lib/robdd/c/robdd_68mt.c | `a11039948db38b2f792d370007a47eb4d91f41cbb2998638dc3518bde610d4cb` |
| lib/robdd/c/c68mt_runtime.h | `47e0dd90b7737e85be2f5ca5b470a7260cd567249ea17c335408f00ca9f00ec3` |
| lib/robdd/c/backend_68mt.c | `fd7b376a682280820d5ea9ae29af1b62ca0962882a827c8de6f55ef8d70aeb99` |
| lib/robdd/c/stubs.c | `d403cf77879ccca29d0f44f568a4547d2fd2bf5cf3daa107178a5598f3e60a7a` |
| lib/robdd/c68MT.ml | `a112f7b7b630f83dc533b2c13885d468e98cebfd9d42dc73827eb2c3bab12038` |

### Temps, CPU et mémoire des contrôles

| Jeu | Moteur | Écoulé médian (s) | Min–max (s) | CPU médian (s) | CPU/écoulé | RSS médian des pics (Mio) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.453 | 3.371–3.866 | 3.451 | 1.00 | 353 |
| KBNvK | MT1 | 3.988 | 3.933–4.010 | 3.984 | 1.00 | 340 |
| KBNvK | MT4 | 2.929 | 2.928–2.959 | 6.900 | 2.35 | 339 |
| KQvK | C68 | 15.579 | 15.456–15.617 | 15.568 | 1.00 | 724 |
| KQvK | MT1 | 16.817 | 16.693–16.913 | 16.808 | 1.00 | 1218 |
| KQvK | MT4 | 10.661 | 10.478–10.885 | 25.960 | 2.44 | 1242 |
| P4_5x4 | C68 | 18.134 | 17.861–18.166 | 18.124 | 1.00 | 784 |
| P4_5x4 | MT1 | 18.068 | 17.765–18.196 | 18.059 | 1.00 | 1466 |
| P4_5x4 | MT4 | 12.340 | 12.310–12.379 | 26.569 | 2.15 | 1480 |

CPU/écoulé est le nombre moyen de cœurs consommés par le processus, pas la quantité de travail utile. Le CPU inclut calculs, synchronisations actives et runtime OCaml. Les durées d’attente ci-dessous sont des secondes-thread qui peuvent se chevaucher ; elles ne s’additionnent pas au temps écoulé.

### Puissance 4 : grille 5 × 4, alignement 4, gravité

Cas demandé : `dune exec bin/main.exe -- --width 5 --height 4 --align 4 --gravity`. La campagne sélectionne explicitement `--implementation c68` ou `--implementation c68mt`, avec 1 ou 4 workers et 256 segments pour C68MT. La résolution est complète, sans limite de plis.

MT4 prend 12.340 s contre 18.134 s pour C68 (0.68×). Le CPU cumulé vaut 26.569 s contre 18.124 s (1.47×). Le temps écoulé est réduit de 32.0 % ; le temps CPU cumulé est augmenté de 46.6 %.

La signature compare les 21 couches (tous les plis, y compris 10–20), le bilan négamax et l’issue du plateau initial entre moteurs et campagnes. Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : le premier joueur peut forcer la victoire.

Pour actualiser uniquement ce cas en conservant les mesures d’échecs dont le moteur est identique :

```sh
python3 -B bench/c68mt_metrics.py --workloads P4_5x4
```

### Internement avec les réserves locales du worker

Après un miss de la table unique, un worker qui possède un emplacement libre, un UID réservé et une table avec assez de place initialise puis publie le nœud sous le verrou déjà détenu. Chaque publication par ce chemin évite exactement une seconde recherche et une seconde acquisition du mutex de la table unique. Les allocations, réservations globales et croissances utilisent le repli existant hors verrou. Les hits existants restent canoniques. Aucun changement de taille des nœuds (40 octets), des entrées (48 octets) ou des segments (704 octets).

Comparaison avec la campagne immédiatement précédente : trois contrôles de production par configuration, même budget et même politique de placement. Les campagnes sont successives ; les variations de charge et de fréquence ne sont pas isolées. C68 sert de témoin séquentiel.

| Jeu | Moteur | Avant (s) | Après (s) | Après/avant | CPU avant (s) | CPU après (s) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.411 | 3.453 | 1.012× | 3.410 | 3.451 |
| KBNvK | MT1 | 4.045 | 3.988 | 0.986× | 4.040 | 3.984 |
| KBNvK | MT4 | 2.951 | 2.929 | 0.993× | 6.956 | 6.900 |
| KQvK | C68 | 15.293 | 15.579 | 1.019× | 15.290 | 15.568 |
| KQvK | MT1 | 16.643 | 16.817 | 1.010× | 16.631 | 16.808 |
| KQvK | MT4 | 10.462 | 10.661 | 1.019× | 25.739 | 25.960 |
| P4_5x4 | C68 | 17.765 | 18.134 | 1.021× | 17.763 | 18.124 |
| P4_5x4 | MT1 | 17.444 | 18.068 | 1.036× | 17.435 | 18.059 |
| P4_5x4 | MT4 | 13.191 | 12.340 | 0.935× | 28.337 | 26.569 |

| Jeu | Moteur | Tentatives sous verrou | Publications locales = recherches et acquisitions évitées | Part des insertions |
| --- | --- | --- | --- | --- |
| KBNvK | MT1 | 2 828 866 | 2 136 240 | 92.4 % |
| KBNvK | MT4 | 2 908 972 | 2 139 879 | 92.5 % |
| KQvK | MT1 | 7 381 731 | 3 655 304 | 92.5 % |
| KQvK | MT4 | 7 637 069 | 3 652 026 | 92.7 % |
| P4_5x4 | MT1 | 12 452 433 | 4 492 545 | 80.1 % |
| P4_5x4 | MT4 | 12 493 272 | 4 495 075 | 80.1 % |

Le nouveau compteur `local_interned` est privé à chaque worker et activé uniquement dans la campagne de compteurs. Il réutilise le padding existant ; il ne compte ni les hits, ni les créations du thread appelant, ni les replis. Il mesure une acquisition évitée par publication, indépendamment des variations de travail entre deux exécutions. Le sondage des caches de résultats (`mt_gen_pos`) reste présent à la recherche et à l’insertion.

### Hash mémorisés et alignement des caches

Les entrées mémorisent le hash complet sans changer leur taille. Le préfixe hash/état occupe 16 octets ; une égalité de hash est toujours suivie de la comparaison complète de la clé. Les corps AND, AndExists et polarity_flip réutilisent le hash entre recherche et insertion, et le rehash déplace les entrées avec ce hash. Les conteneurs de caches et leur tableau de segments sont alignés sur 64 octets avec une allocation compatible et un padding comptabilisé.

| Mesure sur cette cible | Avant | Après |
| --- | --- | --- |
| Nœud | 40 | 40 |
| Clé temporaire | 24 | 24 |
| Entrée persistante | 48 | 48 |
| Conteneur de cache | 160 | 192 |
| Segment | 608 | 704 |
| Alignement des conteneurs | 8 | 64 |

Les mutex réellement alloués ont été vérifiés alignés. Le surcoût fixe est d’environ 24 Kio pour 256 segments, padding compris dans le budget natif. Le cache reste partagé entre workers ; les générations, la politique mémoire et le seuil de parallélisation sont conservés.

**Avant / après ces deux changements**, trois répétitions par configuration, avec le même placement automatique sur un socket dans les deux campagnes. Les variations de charge et de fréquence restent possibles.

| Jeu | Moteur | Avant (s) | Après (s) | Après/avant | CPU avant (s) | CPU après (s) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.322 | 3.411 | 1.027× | 3.322 | 3.410 |
| KBNvK | MT1 | 4.122 | 4.045 | 0.981× | 4.119 | 4.040 |
| KBNvK | MT4 | 3.598 | 2.951 | 0.820× | 8.536 | 6.956 |
| KQvK | C68 | 15.019 | 15.293 | 1.018× | 15.014 | 15.290 |
| KQvK | MT1 | 17.075 | 16.643 | 0.975× | 17.064 | 16.631 |
| KQvK | MT4 | 11.188 | 10.462 | 0.935× | 27.658 | 25.739 |

Validation spécifique : collisions forcées du hash avec comparaison des deux opérandes et des tags, séparation des caches par opération, hash nul avec résultat faux, conservation du hash à travers les agrandissements, références après rehash/promotion, alignement réel des mutex et comptabilité de l’allocation incluant le padding.

### Placement automatique sur un socket

Le lanceur ne fixe aucune affinité externe. C68MT choisit un socket parmi les CPU autorisés et épingle chaque worker dès sa création. Il utilise un cœur physique par worker en priorité, puis les frères SMT, et réutilise les CPU du socket si le nombre de workers dépasse leur nombre. Le thread initialisant le moteur est limité aux mêmes CPU pour ses appels et allocations natives. C68 conserve son placement habituel.

| Jeu | Moteur | Socket | Cœurs autorisés du socket | CPU logiques autorisés du socket | CPU des workers |
| --- | --- | --- | --- | --- | --- |
| KBNvK | MT1 | 0 | 8 | 16 | 0 |
| KBNvK | MT4 | 0 | 8 | 16 | 0, 1, 2, 3 |
| KQvK | MT1 | 0 | 8 | 16 | 0 |
| KQvK | MT4 | 0 | 8 | 16 | 0, 1, 2, 3 |
| P4_5x4 | MT1 | 0 | 8 | 16 | 0 |
| P4_5x4 | MT4 | 0 | 8 | 16 | 0, 1, 2, 3 |

**Comparaison historique avant / après le placement automatique**, trois répétitions de production par configuration, sans `taskset` dans les deux campagnes. La référence avant placement possède déjà les quatre optimisations précédentes. Les campagnes sont successives ; les variations de charge et de fréquence restent possibles.

| Jeu | Moteur | Avant placement (s) | Placement automatique (s) | Après/avant | CPU avant (s) | CPU après (s) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.636 | 3.322 | 0.914× | 3.634 | 3.322 |
| KBNvK | MT1 | 4.646 | 4.122 | 0.887× | 4.579 | 4.119 |
| KBNvK | MT4 | 5.464 | 3.598 | 0.659× | 13.472 | 8.536 |
| KQvK | C68 | 15.225 | 15.019 | 0.986× | 15.222 | 15.014 |
| KQvK | MT1 | 18.993 | 17.075 | 0.899× | 18.997 | 17.064 |
| KQvK | MT4 | 16.977 | 11.188 | 0.659× | 42.177 | 27.658 |

Le socket et les CPU sont exposés par les statistiques natives. Les tests interrogent également les masques réels de chaque pthread, leur appartenance au même socket et le respect du masque initial, y compris avec des CPU restreints et de la surallocation de workers.

### Historique des quatre optimisations

La version actuelle inclut des changements ultérieurs. Les tableaux historiques ci-dessous conservent les résultats des étapes correspondantes. Optimisations précédentes : placement par décalage, transfert des références au rehash et aux promotions, notifications ciblées, et maintien du worker comme participant au GC entre tâches disponibles. Le seuil de variable > 30, les formats de nœuds/entrées et les budgets sont conservés.

La référence avant les quatre optimisations et la version après ces quatre changements ont chacune trois répétitions de production. Elles proviennent de campagnes successives ; les variations de charge et de fréquence restent possibles. Les temps ci-dessous portent sur tout le processus.

| Jeu | Moteur | Avant médian (s) | Après médian (s) | Après/avant | CPU avant (s) | CPU après (s) |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.569 | 3.636 | 1.019× | 3.560 | 3.634 |
| KBNvK | MT1 | 5.402 | 4.646 | 0.860× | 5.332 | 4.579 |
| KBNvK | MT4 | 4.545 | 5.464 | 1.202× | 10.826 | 13.472 |
| KQvK | C68 | 15.414 | 15.225 | 0.988× | 15.400 | 15.222 |
| KQvK | MT1 | 22.262 | 18.993 | 0.853× | 22.246 | 18.997 |
| KQvK | MT4 | 15.838 | 16.977 | 1.072× | 38.230 | 42.177 |

**Essais intermédiaires KQvK : une seule exécution par étape et moteur.** Ils suivent les changements cumulés et ne suffisent pas à isoler précisément leur gain individuel. C68, inchangé, vaut 15.263 s dans le contrôle initial de cette session.

| Étape cumulative | MT1 écoulé / CPU (s) | MT4 écoulé / CPU (s) |
| --- | --- | --- |
| Avant, contrôle dans cette session | 21.970 / 22.026 | 19.020 / 46.743 |
| 1. Décalages | 21.755 / 21.719 | 16.975 / 41.253 |
| 2. + transfert des références | 19.275 / 19.285 | 16.721 / 41.965 |
| 3. + notifications ciblées | 18.905 / 18.948 | 15.543 / 38.860 |
| 4. + enchaînement des tâches | 19.589 / 19.604 | 14.705 / 36.087 |

**Opérations binaires de référence sur KQvK, campagnes de compteurs distinctes.**

| Moteur | Avant : retenues + libérations | Après : retenues + libérations |
| --- | --- | --- |
| C68 | 48 284 579 | 48 284 579 |
| MT1 | 68 479 604 | 35 808 502 |
| MT4 | 69 302 203 | 36 373 581 |

**Contrôle supplémentaire avec affinité CPU fixe.** Les processus sont bornés aux CPU logiques 0–3, quatre cœurs physiques distincts du socket et nœud NUMA 0 de cette machine. Les exécutables avant/après sont compilés sans sondes supplémentaires, avec les mêmes budgets et limites. Les trois configurations sont alternées sur trois répétitions. Ce contrôle est distinct des mesures sans affinité ci-dessus : il ne les remplace pas.

| Jeu | Configuration, affinité 0–3 | Écoulé médian (s) | Min–max (s) | CPU médian (s) |
| --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.453 | 3.390–3.559 | 3.443 |
| KBNvK | MT4 avant | 3.246 | 3.159–3.311 | 7.225 |
| KBNvK | MT4 après | 2.887 | 2.836–2.944 | 6.601 |
| KQvK | C68 | 15.271 | 15.081–15.285 | 15.259 |
| KQvK | MT4 avant | 12.504 | 12.235–12.782 | 30.180 |
| KQvK | MT4 après | 10.695 | 10.640–10.787 | 26.306 |

Les résultats dépendent fortement du placement des threads. Le contrôle à affinité fixe réduit ce facteur ; il ne mesure pas isolément la part du NUMA, des fréquences ou de la charge extérieure. Ce contrôle historique utilisait le moteur avant placement automatique. Le tableau principal montre la version actuelle et sa politique de placement.

| KBNvK MT4, affinité 0–3, essai unique | Écoulé (s) | CPU (s) |
| --- | --- | --- |
| 1. Décalages | 3.060 | 6.897 |
| 2. + transfert des références | 2.779 | 6.455 |
| 3. + notifications ciblées | 2.813 | 6.493 |

Les tests vérifient le transfert sans opérations de référence supplémentaires, les réveils de parents distincts, les notifications de travail admissible, le GC pendant les jonctions garées et une seule entrée/sortie du monde GC pour un lot de quatre tâches.

### Volume de travail exécuté en C

**KBNvK — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 5 239 167 | 5 229 983 | 5 328 069 |
| Entrées du corps AndExists | 382 861 | 301 831 | 307 574 |
| Appels à make | 2 717 018 | 2 702 798 | 2 785 268 |
| Retenues binaires | 9 672 924 | 5 354 923 | 5 514 982 |
| Libérations binaires | 5 037 392 | 4 973 153 | 5 119 351 |
| Prétests MT | 0 | 15 294 | 178 068 |
| Recherches de cache des prétests | 0 | 10 322 | 141 038 |
| Hits de cache des prétests | 0 | 6 382 | 39 174 |
| Nœuds insérés | 2 319 371 | 2 312 776 | 2 314 214 |
| Créations candidates perdues en concurrence | — | 0 | 2 272 |

**KQvK — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 13 855 119 | 13 547 879 | 13 752 826 |
| Entrées du corps AndExists | 18 118 335 | 18 118 263 | 18 137 454 |
| Appels à make | 12 036 691 | 11 896 541 | 12 157 068 |
| Retenues binaires | 27 339 553 | 19 539 631 | 19 854 139 |
| Libérations binaires | 20 945 026 | 16 268 871 | 16 587 376 |
| Prétests MT | 0 | 197 267 | 899 731 |
| Recherches de cache des prétests | 0 | 47 283 | 506 233 |
| Hits de cache des prétests | 0 | 25 687 | 143 685 |
| Nœuds insérés | 4 065 499 | 3 951 375 | 3 941 665 |
| Créations candidates perdues en concurrence | — | 0 | 5 897 |

**P4_5x4 — campagne de compteurs.**

| Mesure | C68 | MT1 | MT4 |
| --- | --- | --- | --- |
| Entrées du corps AND | 18 305 252 | 17 734 288 | 17 205 033 |
| Entrées du corps AndExists | 11 083 016 | 11 075 714 | 10 597 857 |
| Appels à make | 12 876 732 | 12 591 861 | 12 633 703 |
| Retenues binaires | 36 960 100 | 27 496 618 | 27 560 198 |
| Libérations binaires | 30 402 961 | 21 583 199 | 21 646 366 |
| Prétests MT | 0 | 5 395 | 1 598 274 |
| Recherches de cache des prétests | 0 | 4 931 | 635 209 |
| Hits de cache des prétests | 0 | 4 356 | 147 292 |
| Nœuds insérés | 5 663 789 | 5 607 402 | 5 610 450 |
| Créations candidates perdues en concurrence | — | 0 | 787 |

Les compteurs couvrent tout le lancement, construction des graphes incluse. Une entrée dans un corps récursif n’est pas un sous-problème distinct : des cas triviaux, des hits et des calculs répétés sont compris. Les prétests MT peuvent résoudre un cas avant d’entrer dans ce corps. Les sondages de la table unique sont des comparaisons de slots occupés par tentative d’internement, pas des sondages de cache. `duplicate_creations` ne compte que les candidats de nœuds perdus lors d’une course d’internement.

### Table unique — campagne de compteurs MT

| Jeu | Moteur | Tentatives | Hits | Insertions | Sondages occupés/tentative | Maximum de sondages |
| --- | --- | --- | --- | --- | --- | --- |
| KBNvK | MT1 | 2 828 866 | 336 738 | 2 312 776 | 2.25 | 157 |
| KBNvK | MT4 | 2 908 972 | 415 163 | 2 314 214 | 2.27 | 161 |
| KQvK | MT1 | 7 381 731 | 3 131 213 | 3 951 375 | 2.20 | 161 |
| KQvK | MT4 | 7 637 069 | 3 396 641 | 3 941 665 | 2.21 | 196 |
| P4_5x4 | MT1 | 12 452 433 | 5 727 102 | 5 607 402 | 2.30 | 179 |
| P4_5x4 | MT4 | 12 493 272 | 5 763 413 | 5 610 450 | 2.29 | 181 |

### Réutilisation des caches

| Jeu | Moteur | Cache | Hits | Misses | Taux de hits | Rotations | Entrées au snapshot |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | and | 1 526 119 | 2 603 704 | 37.0 % | 0 | 2 603 704 |
| KBNvK | C68 | and_exists | 53 578 | 191 424 | 21.9 % | 0 | 191 424 |
| KBNvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT1 | and | 1 523 362 | 2 607 616 | 36.9 % | 0 | 2 603 689 |
| KBNvK | MT1 | and_exists | 38 874 | 150 922 | 20.5 % | 0 | 150 909 |
| KBNvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KBNvK | MT4 | and | 1 590 882 | 2 785 732 | 36.3 % | 0 | 2 618 946 |
| KBNvK | MT4 | and_exists | 40 537 | 154 919 | 20.7 % | 0 | 150 909 |
| KBNvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | C68 | and | 3 462 488 | 6 573 811 | 34.5 % | 2 | 4 051 623 |
| KQvK | C68 | and_exists | 1 964 783 | 9 059 104 | 17.8 % | 2 | 2 143 277 |
| KQvK | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT1 | and | 3 390 518 | 6 455 202 | 34.4 % | 0 | 6 433 661 |
| KQvK | MT1 | and_exists | 1 964 783 | 9 059 159 | 17.8 % | 0 | 2 143 277 |
| KQvK | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| KQvK | MT4 | and | 3 416 838 | 6 916 050 | 33.1 % | 0 | 6 419 954 |
| KQvK | MT4 | and_exists | 1 965 967 | 9 231 762 | 17.6 % | 0 | 2 143 277 |
| KQvK | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | C68 | and | 3 288 480 | 8 756 345 | 27.3 % | 4 | 2 655 527 |
| P4_5x4 | C68 | and_exists | 1 229 484 | 5 541 468 | 18.2 % | 1 | 4 644 702 |
| P4_5x4 | C68 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT1 | and | 3 230 570 | 8 473 604 | 27.6 % | 0 | 8 473 099 |
| P4_5x4 | MT1 | and_exists | 1 229 163 | 5 537 892 | 18.2 % | 0 | 4 644 182 |
| P4_5x4 | MT1 | polarity_flip | 0 | 0 | — | 0 | 0 |
| P4_5x4 | MT4 | and | 3 245 552 | 8 788 118 | 27.0 % | 0 | 8 476 562 |
| P4_5x4 | MT4 | and_exists | 1 232 243 | 5 759 150 | 17.6 % | 0 | 4 644 182 |
| P4_5x4 | MT4 | polarity_flip | 0 | 0 | — | 0 | 0 |

Les recherches des prétests sont comprises dans les hits/misses MT : un miss n’est donc pas nécessairement une nouvelle expansion récursive. Les taux doivent être lus avec les compteurs de travail et non isolément.

### Contention séparée par table — MT4

| Jeu | Table | Acquisitions disputées | Attente cumulée (s-thread) | Attente moyenne disputée (µs) | Maximum (µs) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | unique | 19 284 | 0.560713 | 29.08 | 3998.77 |
| KBNvK | and | 40 088 | 0.329220 | 8.21 | 10537.66 |
| KBNvK | and_exists | 1 976 | 0.006611 | 3.35 | 159.42 |
| KBNvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| KQvK | unique | 69 133 | 1.751342 | 25.33 | 6219.68 |
| KQvK | and | 137 987 | 1.521047 | 11.02 | 5216.15 |
| KQvK | and_exists | 150 259 | 1.185284 | 7.89 | 3879.68 |
| KQvK | polarity_flip | 0 | 0.000000 | — | 0.00 |
| P4_5x4 | unique | 27 999 | 1.003930 | 35.86 | 17342.47 |
| P4_5x4 | and | 81 250 | 1.900502 | 23.39 | 22623.90 |
| P4_5x4 | and_exists | 46 128 | 0.701379 | 15.21 | 4465.31 |
| P4_5x4 | polarity_flip | 0 | 0.000000 | — | 0.00 |

Une acquisition immédiatement réussie ne déclenche pas d’horloge. Les durées comprennent l’attente avant acquisition, pas la tenue du verrou. Un maximum élevé peut notamment accompagner un rehash, mais ne prouve pas sa cause. Le profil CPU montre aussi le coût des acquisitions non disputées, absent de ces sommes.

### Répartition et jonctions — MT4, campagne de compteurs

| Jeu | Worker | CPU des tâches (s) | Tâches | Jonctions | Attentes sur condition | Attente jonction (s-thread) | Attente pool (s-thread) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 1 | 1.581 | 25 426 | 27 111 | 14 897 | 0.344 | 0.830 |
| KBNvK | 2 | 1.472 | 26 013 | 21 062 | 10 427 | 0.236 | 0.978 |
| KBNvK | 3 | 1.419 | 26 826 | 20 147 | 9 821 | 0.209 | 1.035 |
| KBNvK | 4 | 1.445 | 26 499 | 19 753 | 9 880 | 0.210 | 1.048 |
| KQvK | 1 | 5.296 | 103 897 | 80 615 | 50 888 | 0.830 | 2.972 |
| KQvK | 2 | 5.304 | 101 482 | 69 677 | 37 921 | 0.577 | 3.240 |
| KQvK | 3 | 5.383 | 97 529 | 71 168 | 40 654 | 0.626 | 3.206 |
| KQvK | 4 | 5.374 | 96 933 | 70 739 | 41 319 | 0.679 | 3.172 |
| P4_5x4 | 1 | 5.983 | 106 486 | 105 772 | 92 431 | 2.325 | 4.272 |
| P4_5x4 | 2 | 5.981 | 105 771 | 105 437 | 89 537 | 2.256 | 4.367 |
| P4_5x4 | 3 | 5.975 | 105 175 | 105 460 | 93 720 | 2.397 | 4.250 |
| P4_5x4 | 4 | 6.037 | 106 990 | 106 633 | 92 574 | 2.247 | 4.293 |

Le CPU par worker est mesuré autour des tâches prises dans le pool ; il inclut les aides imbriquées sans les compter deux fois. Les tâches ont des tailles différentes : leur nombre seul ne mesure pas l’équilibre. Les attentes de jonction mesurent la condition, réacquisition du mutex comprise, et excluent le travail effectué en aidant. L’attente du pool inclut l’initialisation et la période ouverte au snapshot. Ces colonnes ne forment pas une partition exacte de la durée du processus : GC, réentrée dans le moteur et ordonnanceur système interviennent aussi.

### Contextes, mémoire et GC — MT4

| Jeu | Opération | Comparaisons à l’entrée | Contextes installés | Entrées libérées | Nettoyage cumulé (ms) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | AndExists | 13 | 1 | 0 | 0.021 |
| KBNvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| KQvK | AndExists | 127 | 14 | 6 915 827 | 188.441 |
| KQvK | polarity_flip | 0 | 0 | 0 | 0.000 |
| P4_5x4 | AndExists | 80 | 2 | 893 640 | 90.281 |
| P4_5x4 | polarity_flip | 0 | 0 | 0 | 0.000 |

Le premier contexte installé est compté. Un même ensemble dans un ordre différent reste le même contexte. Le temps de nettoyage est écoulé : une éventuelle pause GC rencontrée pendant son parcours peut être comprise. Il ne s’ajoute donc pas sans précaution aux pauses GC.

| Jeu | Collections complètes | Purges old | Travail GC (s) | Pause avec rendez-vous (s) | Dont rendez-vous (s) | Mémoire native (Mio) | Caches (Mio) | Slots libres |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 333.0 | 204.0 | 538 |
| KQvK | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 1182.5 | 958.5 | 479 |
| P4_5x4 | 0 | 0 | 0.000000 | 0.000000 | 0.000000 | 1439.1 | 1152.0 | 46 |

La mémoire native est celle du budget du moteur ; le RSS comprend aussi le runtime et les allocations externes. Avant un GC, le nombre de nœuds résidents peut comprendre des nœuds morts : il ne faut pas l’appeler nombre de nœuds vivants.

### Profil CPU par fonction

Échantillonnage du PC par minuteur CPU de chaque thread, demandé à 250 Hz, sur les exécutables de production via `LD_PRELOAD`, sans réécriture de leur code. Le gestionnaire de signal ne fait ni allocation ni déroulement de pile. Les adresses sont résolues ensuite avec `addr2line`, fonctions inlinées comprises. Les pourcentages représentent une estimation du CPU propre à chaque fonction, pondérée par le CPU mesuré du thread ; ils ne sont ni des temps inclusifs ni des temps bloqués. Le profil inclut le thread appelant, les workers et les éventuels threads du runtime. Ses identifiants suivent la création des threads et ne correspondent pas aux indices des workers dans les compteurs.

**KBNvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 130 | 15.9 |
| `node_hash68` | 94 | 11.5 |
| `operand_equal68` | 75 | 9.2 |
| `hash_mix68` | 69 | 8.4 |
| `findInCacheAnd` | 55 | 6.7 |
| `kh_resize_and68` | 44 | 5.4 |
| `kh_get_and68` | 35 | 4.3 |
| `kh_put_and68` | 34 | 4.2 |
| `_int_malloc` | 25 | 3.1 |
| `kh_resize_unique68` | 22 | 2.7 |

**KBNvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 141 | 15.3 |
| `mt_intern` | 123 | 13.4 |
| `robdd_var` | 116 | 12.6 |
| `mt_gen_move` | 79 | 8.6 |
| `hash_node68` | 71 | 7.7 |
| `___pthread_mutex_trylock` | 44 | 4.8 |
| `lll_mutex_unlock_optimized` | 34 | 3.8 |
| `retain` | 27 | 3.0 |
| `and_body68` | 26 | 2.8 |
| `mt_identity` | 18 | 2.0 |

**KBNvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 137 | 9.1 |
| `___pthread_mutex_trylock` | 136 | 9.0 |
| `mt_intern` | 132 | 8.7 |
| `mt_gen_pos` | 109 | 7.2 |
| `mt_gen_move` | 95 | 6.3 |
| `hash_node68` | 82 | 5.4 |
| `__syscall_cancel_arch` | 80 | 5.3 |
| `lll_mutex_unlock_optimized` | 74 | 4.9 |
| `__GI___lll_lock_wake` | 55 | 3.6 |
| `futex_wake` | 52 | 3.5 |

**KQvK — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `operand_equal68` | 525 | 14.1 |
| `robdd_var` | 436 | 11.7 |
| `hash_mix68` | 328 | 8.8 |
| `node_hash68` | 294 | 7.9 |
| `kh_put_and68` | 278 | 7.5 |
| `kh_get_and68` | 254 | 6.8 |
| `kh_resize_and68` | 202 | 5.4 |
| `and_exists_rec68` | 134 | 3.6 |
| `result_cache_find68` | 116 | 3.1 |
| `kh_get_unique68` | 97 | 2.6 |

**KQvK — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 735 | 19.0 |
| `mt_gen_move` | 523 | 13.5 |
| `robdd_var` | 378 | 9.8 |
| `mt_intern` | 294 | 7.6 |
| `___pthread_mutex_trylock` | 199 | 5.1 |
| `lll_mutex_unlock_optimized` | 156 | 4.1 |
| `hash_node68` | 122 | 3.2 |
| `and_exists_body68` | 98 | 2.5 |
| `retain` | 94 | 2.4 |
| `mt_cache_insert_hashed` | 84 | 2.2 |

**KQvK — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `___pthread_mutex_trylock` | 597 | 11.4 |
| `mt_gen_pos` | 597 | 11.4 |
| `mt_gen_move` | 511 | 9.7 |
| `robdd_var` | 370 | 7.0 |
| `lll_mutex_unlock_optimized` | 300 | 5.7 |
| `mt_intern` | 278 | 5.3 |
| `__GI___lll_lock_wake` | 247 | 4.7 |
| `__syscall_cancel_arch` | 236 | 4.6 |
| `futex_wait` | 170 | 3.2 |
| `__memset_sse2_unaligned_erms` | 163 | 3.1 |

**P4_5x4 — C68, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `robdd_var` | 635 | 14.5 |
| `operand_equal68` | 542 | 12.3 |
| `node_hash68` | 386 | 8.8 |
| `kh_get_and68` | 322 | 7.3 |
| `hash_mix68` | 298 | 6.8 |
| `kh_put_and68` | 221 | 5.0 |
| `kh_get_unique68` | 199 | 4.5 |
| `kh_resize_and68` | 174 | 4.0 |
| `operand_key68` | 147 | 3.3 |
| `result_cache_find68` | 107 | 2.4 |

**P4_5x4 — MT1, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 800 | 18.7 |
| `robdd_var` | 600 | 14.1 |
| `mt_intern` | 413 | 9.7 |
| `mt_gen_move` | 365 | 8.5 |
| `___pthread_mutex_trylock` | 261 | 6.1 |
| `lll_mutex_unlock_optimized` | 148 | 3.5 |
| `hash_node68` | 124 | 2.9 |
| `retain` | 117 | 2.7 |
| `and_body68` | 93 | 2.2 |
| `mt_identity` | 91 | 2.1 |

**P4_5x4 — MT4, fonctions les plus échantillonnées.**

| Fonction | Échantillons | CPU propre estimé (%) |
| --- | --- | --- |
| `mt_gen_pos` | 689 | 11.8 |
| `mt_gen_move` | 621 | 10.6 |
| `___pthread_mutex_trylock` | 590 | 10.0 |
| `robdd_var` | 557 | 9.1 |
| `mt_intern` | 455 | 7.6 |
| `lll_mutex_unlock_optimized` | 252 | 4.3 |
| `__GI___lll_lock_wake` | 240 | 4.1 |
| `__syscall_cancel_arch` | 202 | 3.4 |
| `futex_wake` | 162 | 2.8 |
| `futex_wait` | 152 | 2.6 |

| Jeu | Moteur | Échantillons reçus | Périodes coalescées | Tampon saturé | CPU des threads observés (s) |
| --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 817 | 0 | 0 | 3.269 |
| KBNvK | MT1 | 904 | 61 | 0 | 3.870 |
| KBNvK | MT4 | 1 504 | 449 | 0 | 7.827 |
| KQvK | C68 | 3 715 | 2 | 0 | 14.871 |
| KQvK | MT1 | 3 814 | 178 | 0 | 15.976 |
| KQvK | MT4 | 5 210 | 1 020 | 0 | 24.946 |
| P4_5x4 | C68 | 4 391 | 1 | 0 | 17.573 |
| P4_5x4 | MT1 | 4 267 | 58 | 0 | 17.312 |
| P4_5x4 | MT4 | 5 986 | 1 034 | 0 | 28.091 |

Les périodes coalescées sont signalées par le noyau : plusieurs échéances peuvent produire une seule interruption. Elles ne sont pas réattribuées artificiellement à une fonction. Un petit pourcentage ou une différence de quelques échantillons n’est pas une mesure précise. Le CPU observé démarre au chargement de la bibliothèque pour le thread principal et au démarrage des autres threads ; une petite partie du démarrage du processus est exclue. Les appels système et les attentes actives peuvent apparaître dans la libc ; une fonction de lecture mémoire peut aussi porter le coût d’un accès au cache matériel.

### Perturbation de la mesure

| Jeu | Moteur | Production médiane (s) | Copie sans compteurs (s) | Copie avec compteurs (s) | Production échantillonnée (s) | Copie/production | Compteurs/copie | Profil/production |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| KBNvK | C68 | 3.453 | 3.923 | 3.972 | 3.308 | 1.14× | 1.01× | 0.96× |
| KBNvK | MT1 | 3.988 | 3.885 | 4.062 | 3.927 | 0.97× | 1.05× | 0.98× |
| KBNvK | MT4 | 2.929 | 2.987 | 2.994 | 3.375 | 1.02× | 1.00× | 1.15× |
| KQvK | C68 | 15.579 | 15.086 | 16.118 | 14.961 | 0.97× | 1.07× | 0.96× |
| KQvK | MT1 | 16.817 | 16.436 | 16.724 | 16.175 | 0.98× | 1.02× | 0.96× |
| KQvK | MT4 | 10.661 | 10.410 | 10.489 | 10.190 | 0.98× | 1.01× | 0.96× |
| P4_5x4 | C68 | 18.134 | 17.445 | 17.984 | 17.674 | 0.96× | 1.03× | 0.97× |
| P4_5x4 | MT1 | 18.068 | 18.283 | 17.634 | 17.551 | 1.01× | 0.96× | 0.97× |
| P4_5x4 | MT4 | 12.340 | 12.744 | 13.306 | 13.275 | 1.03× | 1.04× | 1.08× |

Hors référence de production, une seule exécution par case de cette calibration : elle confond encore bruit d’exécution et perturbation. La présence des sondes dans une copie, même désactivées, peut changer le code compilé et sa disposition ; le rapport copie/production expose aussi cet effet et le bruit. Les profils et compteurs orientent le diagnostic ; les contrôles de production répétés établissent les performances. On ne multiplie pas un pourcentage du profil instrumenté par le temps de production pour annoncer un gain garanti.

### Conclusions exploitables et hypothèses à vérifier

- **KBNvK** : MT1 prend 1.15× le temps de C68. MT4 accélère MT1 de 1.36×. Les opérations binaires de référence sont 10 328 076 en MT1 contre 14 710 316 en C68 (0.70×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **KQvK** : MT1 prend 1.08× le temps de C68. MT4 accélère MT1 de 1.58×. Les opérations binaires de référence sont 35 808 502 en MT1 contre 48 284 579 en C68 (0.74×). La plus grande somme d’attente disputée de MT4 concerne `unique`.
- **P4_5x4** : MT1 prend 1.00× le temps de C68. MT4 accélère MT1 de 1.46×. Les opérations binaires de référence sont 49 079 817 en MT1 contre 67 363 061 en C68 (0.73×). La plus grande somme d’attente disputée de MT4 concerne `and`.

Le coût par opération du moteur concurrent doit donc être examiné en plus de la répartition. Les profils mettent les fonctions exactes en regard des compteurs ; ils ne décomposent pas causalement tout le ralentissement.

Aucune collection native complète n’a eu lieu dans ces campagnes de compteurs MT1/MT4 : les temps observés sur ces cas ne comprennent donc pas de travail de ce collecteur. Cela ne mesure pas séparément le GC OCaml et ne préjuge pas des cas sous pression mémoire. Les workers ont des CPU proches ; ce constat ne prouve pas que leur travail est entièrement utile.

Pistes ciblées pour la suite, dans ce même document :

1. Le transfert de références est implémenté ; vérifier le coût des références restantes et des acquisitions non disputées.
2. Examiner le sondage dans `mt_gen_pos`, sa densité et la localité mémoire. Les compteurs de sondage exposés actuellement concernent uniquement la table unique.
3. Distinguer le coût des verrous non disputés de leurs attentes : MT1 peut payer le premier avec zéro seconde d’attente.

### Mise à jour du couple document/SVG

```sh
python3 -B bench/c68mt_metrics.py
# Redessiner à partir des données déjà embarquées dans le SVG :
python3 -B bench/c68mt_metrics.py --render-only
```

Les données normalisées sont embarquées dans la balise `metadata` du SVG. Le JSON brut et les copies de compilation restent sous `/tmp`. Les relances remplacent ce même document et ce même SVG ; la partie de notes située hors du bloc généré est conservée.

Les compteurs détaillés du moteur s’activent avec `ROBDD_C68MT_METRICS=1` et sont accessibles via `Robdds.C68MT.stats ()`. Ils sont désactivés par défaut. Les compteurs de contention et de contexte restent disponibles sans cette option. Le profileur à signaux est chargé uniquement pour la campagne CPU ; il ne modifie pas les exécutables et n’est pas lié au moteur.

<!-- END GENERATED METRICS -->

## Notes de travail

Cette zone est conservée lors des mises à jour automatiques. Les prochaines analyses et décisions seront ajoutées ici, sans créer de nouveaux rapports.

Validation initiale du 14 novembre 2026 : compilation `dune build @all`, tests C68MT avec compteurs activés/désactivés, quatre tests du collecteur/profileur, sondes natives ASan/UBSan et TSan à 1, 2, 4, 8 et 16 workers, plus contrôle désactivé à 4 workers. Tous passent. Le SVG a été rendu et inspecté ; sa régénération est stable et préserve les notes.

La suite complète `dune runtest --force` conserve les deux échecs préexistants : assertion de `test/test_material_oracle.ml:90` et `test_black_promotion_and_optimal_line` dans `test_chess_solve.py` (`option is None`). Ils ne sont pas comptés comme des validations réussies.

Expérience proposée avant cette modification, maintenant réalisée : mesurer le transfert des références lors du rehash des caches. Comparer aux mêmes cas, budgets et références ci-dessus, puis remplacer les données de ce couple document/SVG. La campagne initiale n’avait pas modifié l’algorithme ; les quatre optimisations sont décrites dans la section de comparaison actuelle.


**Analyse des attentes KQvK avant les quatre optimisations — 14 novembre 2026.** Les contrôles donnent 38,230 s de CPU cumulé pour 15,838 s écoulées, soit environ 2,41 cœurs occupés. Répartir le même CPU sur quatre cœurs entièrement occupés donnerait 9,56 s, sous les 15,414 s de C68. C’est un scénario optimiste à travail et coût CPU constants, pas une prédiction : les dépendances, les phases séquentielles et la contention peuvent empêcher cette occupation ou modifier le CPU nécessaire. La moyenne des CPU par worker ne mesure pas le coût d’un calcul complet exécuté par un seul worker.

Dans la campagne distincte de compteurs MT4, les attentes cumulées sont de 21,61 s-thread dans le pool, 5,72 s-thread dans les jonctions et 8,90 s-thread pour les mutex des tables. Elles se chevauchent et ne sont pas des secondes écoulées directement récupérables. Le pool inclut également les phases où l’appelant travaille sans soumettre de tâche ; ses attentes ne prouvent pas à elles seules un défaut de distribution.

La lecture du code établit les règles suivantes : avant de dormir dans une jonction, le worker cherche sa branche en file, puis une tâche récursive du même contexte. Il vérifie à nouveau le prédicat sous le mutex du pool avant l’attente. Les racines du multi-AND restent affectées à leur worker ; l’aide conserve une marge de pile. Le seuil strictement supérieur à 30 empêche de redistribuer un gros sous-arbre une fois descendu sous ce seuil. Les transformations natives séquentielles et le travail OCaml laissent également le pool au repos. Aucune attente avec une tâche admissible en file n’est démontrée par les compteurs actuels.

Deux coûts évitables restent plausibles. D’abord, les acquisitions disputées des tables bloquent le worker sans aide sur une autre tâche ; le cache AND concentre 4,82 des 8,90 s-thread mesurées. Le rehash copie et retient les résultats sous son mutex, ce qui peut allonger ces acquisitions. Ensuite, chaque soumission récursive et chaque terminaison réveillent tous les joiners présents : les réveils suivis d’une nouvelle attente peuvent créer du travail de synchronisation sans faire avancer le calcul. Leur fréquence inutile n’est pas encore mesurée.

Pour trancher avant de changer la politique : distinguer le repos du pool hors opération parallèle du repos pendant une opération, classer les jonctions selon file vide/tâches inadmissibles/marge de pile, compter les réveils sans tâche prise ni résultat attendu disponible, puis mesurer la tenue des mutex en séparant le rehash. La première expérience doit viser l’alimentation des workers pendant un appel et le coût du cache AND ; maintenir artificiellement les threads actifs ne suffirait pas.


**Relecture du code avant les quatre optimisations — 14 novembre 2026.** Cette liste conserve les constats qui ont motivé les changements ; leur implémentation et leurs mesures figurent désormais dans la section de comparaison.

1. **Remplacer les divisions de placement par des décalages.** `mt_gen_pos` calcule `(h / mt.segments) & (cap - 1)` alors que l’initialisation impose une puissance de deux. Le désassemblage de `material_worker.exe`, dans `mt_gen_pos.isra.0`, contient effectivement `div %rcx`. Mémoriser `log2(segments)` à l’initialisation permet de garder exactement les mêmes placements avec un décalage. La table unique et ses rehashs emploient aussi cette division. Les 20,9 % de CPU attribués à `mt_gen_pos` en KQvK MT1 comprennent tout le sondage ; ce pourcentage n’est pas le gain attendu de ce remplacement.

2. **Transférer les références lors du rehash du cache.** L’agrandissement réinsère chaque entrée via `mt_gen_add`, qui retient son résultat, puis `mt_drop_generation` libère chaque résultat de l’ancien stockage. La nouvelle table peut reprendre les références déjà détenues par l’ancienne, puis libérer seulement son stockage. Cela évite une paire d’opérations atomiques par résultat binaire déplacé, dont la retenue est actuellement sous le mutex du cache. Le transfert doit être publié sans double libération et rester protégé vis-à-vis du GC. La même idée s’applique aux promotions old vers new, mais les campagnes présentes n’ont pas de rotations MT : le rehash est la première cible.

3. **Supprimer les notifications sans destinataire utile et cibler les réveils.** `mt_leave` fait systématiquement un broadcast sur `world_cond`, même sans GC ni snapshot ; une notification conditionnée par la collecte en cours est une simplification locale. Pour les jonctions, les broadcasts de soumission/terminaison sont plus coûteux à remplacer : les waiters n’attendent pas tous la même tâche. Un simple remplacement par `signal` pourrait réveiller le mauvais parent et laisser dormir celui dont le résultat est prêt. Prévoir une notification du parent concerné et un mécanisme distinct pour annoncer du travail disponible.

4. **Réduire les passages par le verrou global entre tâches disponibles.** La boucle du worker prend une tâche, entre dans le monde GC, l’exécute, quitte ce monde, puis recommence même si d’autres tâches sont déjà disponibles. Enchaîner les tâches tout en restant participant, avec un point sûr entre elles et une sortie avant le sommeil, peut économiser des acquisitions de `world_lock`. Conserver les garanties de snapshot, les racines des intermédiaires et les mesures de CPU. Cette modification est plus délicate que les deux premières.

5. **Étudier ensuite les sondages et les prétests.** Une empreinte de hash dans les métadonnées existantes pourrait éviter certaines comparaisons complètes sans augmenter les entrées de 48 octets. Le prétest précédant une soumission manquée peut également être suivi immédiatement d’une deuxième recherche du même cache. En revanche, une tâche qui a attendu dans la file bénéficie potentiellement d’une nouvelle recherche : un autre worker peut avoir rempli le cache entre-temps. Mesurer ces cas avant de supprimer les recherches.

Ordre proposé pour les expériences : décalages, transfert de références, notifications, puis enchaînement des tâches. Comparer chaque changement séparément sur MT1 et MT4 avec les références existantes. Le seuil supérieur à 30 reste celui demandé ; ses effets sur l’occupation doivent être mesurés avant toute proposition de modification.


**Implémentation des quatre optimisations — 14 novembre 2026.** Les quatre points sont appliqués. Les divisions de placement sont devenues des décalages dans les caches et la table unique ; le désassemblage de `mt_gen_pos.isra.0` confirme `shr` à la place de `div`. Les références sont transférées lors du rehash et des promotions. Chaque jonction garée a sa condition, enregistrée et retirée sous le mutex du pool : les terminaisons ciblent le parent concerné et les nouvelles tâches notifient au plus un joiner admissible en plus du signal au pool. Un worker reste participant au GC entre tâches disponibles, vérifie un point sûr entre elles et se retire avant le sommeil, avec une seconde vérification de la file.

Les sondes vérifient les références exactes après rehash et promotion, leur survie à la collecte, deux parents garés de contextes différents et leur réveil sélectif, les critères d’aide à l’arrivée de travail, et au plus deux acquisitions du verrou du monde pour quatre tâches prépubliées. Une hypothèse de test a été corrigée : la terminaison d’une tâche précède le retour du worker dans le pool ; l’assertion exigeant une nouvelle soumission attend maintenant une demande de travail effective.

Validation : compilation complète, tests C68MT, ASan/UBSan et TSan à 1/2/4/8/16 workers avec compteurs, contrôle sans compteurs à 4 workers, ainsi que les modes internes de comparaison 0 et 4. La suite complète conserve les deux échecs préexistants documentés plus haut. Les essais intermédiaires restent sous `/tmp` et leurs résultats normalisés sont embarqués dans ce même SVG avec la comparaison finale.


**Résultats historiques après les quatre optimisations, avant placement automatique.** Sur les médianes de production sans affinité, MT1 gagne environ 14 % sur KBNvK et 15 % sur KQvK par rapport à la référence précédente. MT4 ne confirme pas ce gain dans cette campagne : 5,464 s et 16,977 s, contre 4,545 s et 15,838 s auparavant. Cette régression reste affichée dans les tableaux et le SVG ; elle interdit de présenter un gain MT4 général sur les mesures sans contrainte de placement.

Le contrôle alterné sur quatre cœurs physiques du même socket réduit la différence de placement entre les deux versions. Sur ses trois répétitions, MT4 passe de 3,246 à 2,887 s sur KBNvK (−11 %) et de 12,504 à 10,695 s sur KQvK (−14 %). C68 y mesure 3,453 et 15,271 s. Le CPU cumulé MT4 baisse aussi, de 7,225 à 6,601 s et de 30,180 à 26,306 s. Ce sont des résultats de cette configuration matérielle ; le moteur ne fixe pas l’affinité des threads. La sensibilité au placement est un axe distinct pour la suite, sans attribuer à ce seul facteur toute variation entre campagnes.

Dans les campagnes de compteurs, les opérations binaires de référence de KQvK MT1 passent de 68 479 604 à 35 808 502, avec les mêmes volumes récursifs. Pour MT4, les attentes disputées des tables passent de 8,90 à 5,87 s-thread et les attentes sur condition de jonction de 254 155 à 184 276. Les phases instrumentées et les contrôles de production restent séparés ; ces baisses éclairent le mécanisme sans constituer une décomposition causale de tous les temps.


**Placement automatique sur un socket — 14 novembre 2026.** C68MT impose maintenant cette politique à l’initialisation. Il sélectionne le socket offrant le plus de cœurs physiques dans le masque reçu, puis le plus de CPU logiques, avec l’identifiant de socket comme dernier critère de départage. Un worker est épinglé à chaque CPU sélectionné dès sa création ; la sélection parcourt les cœurs physiques avant les frères SMT et partage les CPU du même socket si les workers sont plus nombreux. Le thread OCaml initialisant le moteur est limité au même ensemble pour ses appels et allocations natives. Les threads existants sans rapport avec le pool ne sont pas modifiés.

Le masque reçu, y compris des CPU non contigus, est respecté. Les masques Linux peuvent croître au-delà de 1023 CPU. Une topologie inaccessible ou un placement impossible fait échouer l’initialisation explicitement ; l’affinité initiale est restaurée après un échec. Les statistiques exposent maintenant le socket et le CPU attribué à chaque worker.

Les sondes interrogent les masques réels des pthreads, vérifient la priorité des cœurs physiques et la restauration après chaque panne injectée. ASan/UBSan et TSan passent à 1/2/4/8/16 workers, avec et sans compteurs, ainsi qu’avec des restrictions sur le socket 1, sur des CPU de deux sockets et sur un seul CPU. La suite complète conserve uniquement les deux échecs préexistants décrits plus haut. La campagne actuelle est lancée sans `taskset` : son placement vient du moteur.


**Résultats du placement automatique, sans affinité externe.** Les trois répétitions donnent KBNvK MT4 à 3,598 s contre 5,464 s avant placement, et KQvK MT4 à 11,188 s contre 16,977 s. C68 mesure 3,322 et 15,019 s dans cette campagne : KQvK MT4 passe devant C68, tandis que KBNvK MT4 reste légèrement plus lent. Les statistiques natives indiquent le socket 0 et les CPU 0, 1, 2, 3 pour MT4, sans `taskset`. Les chiffres historiques du contrôle imposé par le lanceur restent identifiés séparément dans ce document et le SVG.


**Granularité du verrou du cache AND — lecture du code après placement automatique.** Une recherche acquiert systématiquement le mutex du cache AND du segment choisi par le hash de la paire d’opérandes. Il y a 256 mutex AND dans cette configuration ; AndExists, polarity_flip et la table unique ont leurs propres mutex. Le verrou est rendu avant l’expansion récursive. Des morceaux distincts de la BDD peuvent donc être calculés en parallèle ; deux paires distinctes dont les hash choisissent le même segment sérialisent toutefois leur accès au cache. L’identité géométrique des sous-graphes ne détermine pas le verrou.

Sur KQvK MT4, la campagne de compteurs enregistre 10 328 123 recherches du cache AND et 128 304 acquisitions disputées de ce cache, recherches et insertions confondues. Puisque les insertions ajoutent encore des acquisitions, la part disputée de l’ensemble des acquisitions AND est au plus 1,25 %. Elle cumule néanmoins 2,114 s-thread d’attente, avec un maximum de 9,915 ms. La faible fréquence de contention ne rend pas le verrou gratuit : chaque accès l’acquiert et le libère, et un rehash conserve le mutex pendant son parcours. Ces compteurs ne séparent pas encore la contention des seules lectures de celle des insertions ou agrandissements.


**Pistes pour réduire le coût des accès au cache — relecture après placement sur un socket.** Le moteur reste inchangé dans cette analyse.

1. Mémoriser le hash complet dans chaque entrée et réutiliser celui de la recherche lors de l’insertion. L’opération est déjà implicite dans le cache choisi : en retirant sa copie de l’entrée et en réorganisant les champs avec le bourrage actuel, le format `{a, b, hash, résultat, tags, état}` reste à 48 octets sur cette cible, vérifié par compilation. Le sondage peut rejeter un slot sur son hash avant la comparaison complète ; le rehash peut réutiliser ce hash au lieu de recalculer ses trois mélanges. Les collisions de hash doivent toujours être départagées par la clé complète. Le gain reste à mesurer.

2. Aligner les caches et leur stockage sur les lignes de cache. La compilation mesure `sizeof(mt_cache)=160`, alignement 8, et `sizeof(mt_shard)=608`, alignement 8. Des champs de caches indépendants peuvent donc partager une ligne matérielle. Une allocation et des structures alignées peuvent réduire ces invalidations entre threads, même sans contention de mutex. Préserver les entrées de 48 octets et les nœuds de 40 octets ; comptabiliser le léger surcoût des structures et du stockage aligné dans le budget.

3. Transformer le rehash monolithique sous mutex en migration progressive par petits lots de slots. Les recherches doivent trouver les résultats dans les tables concernées pendant la transition ; le GC, les références et le budget doivent couvrir cette transition. Cela vise surtout les pics de tenue du mutex et d’attente, sans garantir une réduction du CPU total.

4. Tester ensuite un petit cache privé par worker devant le cache partagé. Un hit local éviterait le mutex partagé tout en protégeant le résultat retourné. Ce cache devrait être borné et comptabilisé, vidé correctement par le GC et invalidé lors des changements de variables d’AndExists. Cette invalidation se ferait à la frontière des appels, en conservant l’absence de comparaison de variables dans la récursion. Son intérêt dépend de la localité réelle des réutilisations par worker ; le travail ajouté aux misses doit être mesuré.

Les deux premières pistes modifient le chemin courant avec un risque plus limité. La migration progressive et le cache local nécessitent davantage de protocole et des tests spécifiques. Les pourcentages CPU du sondage ne représentent pas les gains garantis de ces changements.


**Implémentation des points 1 et 2 sur le coût des accès.** Le hash complet est mémorisé dans les entrées sans modifier leur taille de 48 octets. L’opération reste portée par la requête et le cache choisi ; elle n’est plus stockée dans chaque entrée. Le hash et l’état sont regroupés dans les 16 premiers octets. AND, AndExists et polarity_flip conservent le hash entre recherche et insertion ; les rehashs et promotions déplacent les entrées et leurs références avec le hash déjà calculé. La clé complète reste comparée après le hash.

Les caches sont alignés sur 64 octets et le tableau des segments possède une allocation réellement compatible. Son bloc original est conservé pour la libération ; toute la marge d’alignement est comptabilisée. Sur cette cible, les caches occupent 192 octets et les segments 704, contre 160 et 608 auparavant, soit environ 24 Kio fixes supplémentaires pour 256 segments. Les nœuds restent à 40 octets et les requêtes à 24.

Les tests couvrent les collisions forcées sur les deux opérandes et les tags, la séparation entre opérations, un hash nul associé à un résultat faux, le passage par un rehash, les références après promotion et la libération du bloc d’origine lors des échecs d’initialisation. Ils vérifient les adresses des mutex, les limites de l’allocation alignée et la comptabilité exacte du padding. ASan/UBSan et TSan passent de 1 à 16 workers ; un alignement de 128 octets a aussi été vérifié avec ASan/UBSan. La suite complète retrouve uniquement les deux échecs préexistants. Les sept tests du collecteur/rendu passent et les signatures des 36 captures concordent.

Les médianes de production MT4 passent de 3,598 à 2,951 s sur KBNvK (−18 %) et de 11,188 à 10,462 s sur KQvK (−6,5 %), avec le même placement automatique sur un socket. C68 mesure 3,411 et 15,293 s dans la campagne actuelle. Le CPU MT4 passe de 8,536 à 6,956 s et de 27,658 à 25,739 s. Ces comparaisons mesurent les deux changements ensemble ; elles n’attribuent pas séparément leurs gains.


**Ajout du Puissance 4 demandé : 5 colonnes, 4 lignes, alignement 4 et gravité.** Le cas `P4_5x4` utilise `bin/main.exe` avec ces paramètres exacts, en sélectionnant C68, MT1 puis MT4. Le contrôle conserve le budget natif de 2 Gio, la limite virtuelle de 4 Gio et le délai de 45 s des autres métriques. Les résultats d’échecs existants sont conservés avec leur date de collecte ; les sources du moteur ont été vérifiées identiques avant la fusion.

Sur les trois répétitions, C68 mesure 17,765 s écoulées / 17,763 s CPU, MT1 17,444 / 17,435 s et MT4 13,191 / 28,337 s. Dans cette campagne, MT4 réduit donc le temps écoulé d’environ 26 %, tout en consommant environ 60 % de CPU cumulé supplémentaire. Cela ne confirme pas un ralentissement mural dans les conditions du document. Le programme classe le plateau vide comme gagnant pour le premier joueur ; les 21 couches, le bilan négamax et ce résultat initial concordent entre les trois moteurs et les quatre campagnes.

Dans la campagne de compteurs MT4, aucune collection native complète n’a lieu. Les attentes cumulées aux tables sont de 3,408 s-thread et celles des jonctions de 8,535 s-thread ; elles ne s’additionnent pas au temps écoulé. Les compteurs et profils complets figurent dans les tableaux et le SVG. La nouvelle ligne n’est pas ajoutée aux comparaisons historiques qui ne mesuraient pas ce jeu. Aucun changement du moteur n’a été effectué pour cette mesure.


**UID et hash : distinction après relecture.** Les nœuds binaires sont identifiés par leur UID non recyclé ; les feuilles-table utilisent directement leurs 64 bits. `mt_identity` extrait cette identité sans hash. Les clés d’AND contiennent les identités et polarités des deux opérandes. Leur hash choisit le segment et le slot : il ne parcourt pas la BDD. La table unique est recherchée par variable et enfants, car l’UID du nœud canonique recherché n’est pas encore connu. Le mémo de comptage conserve quant à lui des clés pointeur + sens du comptage, comme C68.

Les hash des entrées des caches de résultats sont déjà conservés pour l’insertion et le rehash. La table unique recalcule encore ses hash structuraux lors de ses rehashs et reconstructions GC. `mt_bdd_hash` est présent dans le fichier mais n’est appelé nulle part. Un allègement exact envisageable est de précalculer les 32 valeurs possibles de `mt_mix(tags + 8 * op)` : il supprimerait un mélange par calcul de hash de cache sans changer le hash produit. Un combineur plus léger pour les deux identités doit en revanche être évalué sur les collisions et le temps de sondage sous mutex. Aucun changement du moteur n’est réalisé dans cette analyse.


**Pourquoi `mt_gen_pos` et `trylock` sont si présents — analyse historique avant internement local.** Les profils indiquent une part de CPU échantillonnée, pas un nombre d’appels. Le volume peut néanmoins être estimé à partir des compteurs et des chemins C. Sur KQvK MT4, les caches AND/AndExists totalisent 21 551 558 recherches et 16 168 422 misses. Les prétests représentent 383 026 de ces misses ; les autres correspondent à environ 15 785 396 insertions après calcul. Il n’y a aucun refus d’allocation dans cette campagne. Une recherche de cache prend son mutex et une insertion le reprend ; la table unique compte en plus 11 308 696 tentatives sous son propre mutex. Cela représente au moins 48 645 650 appels à `trylock`, auxquels s’ajoutent les reprises de verrou des croissances et les nettoyages de contexte. Sur P4_5x4 MT4, le même calcul donne au moins 50 073 467 appels. Ce ne sont pas des nombres de conflits.

`mt_gen_pos` est appelé pour chercher un résultat puis pour retrouver sa place à l’insertion, soit environ 37,3 millions d’appels sur KQvK (hors tables encore vides et insertions différées). Il ne calcule plus le hash : il reçoit celui-ci et parcourt les slots par sondage linéaire. Les tables de résultats de KQvK occupent 960 Mio au snapshot ; les accès dispersés et les collisions peuvent coûter des lectures mémoire. Le cache grandit à 75 % de remplissage, sans que ce soit sa densité permanente : au snapshot, AND est à 38,3 % et AndExists à 51,1 %. Les nombres de slots parcourus et les misses de cache matériel ne sont pas encore mesurés pour ces caches.

Deux surcoûts sont visibles dans le code. Les prétests de soumission peuvent être suivis d’une nouvelle recherche par le worker ; cette seconde recherche peut toutefois récupérer un résultat publié entre-temps. Surtout, `mt_intern` relâche systématiquement le verrou après un premier miss pour prendre un candidat, puis recherche à nouveau. Cela arrive même lorsque le worker dispose déjà d’un emplacement libre local et d’un UID réservé. Un chemin borné pourrait dans ce cas prélever et initialiser le nœud sous le verrou déjà détenu, si la table a de la place, puis le publier sans seconde recherche. Les allocations, réservations globales et agrandissements garderaient leur chemin hors verrou. Cette observation précède l’implémentation du chemin local ; son résultat et le nouveau compteur sont maintenant suivis dans la section « Internement avec les réserves locales du worker ».

La part CPU de `trylock` ne mesure pas le sommeil : une acquisition immédiatement réussie paie encore la synchronisation et le transfert éventuel de sa ligne de cache entre cœurs. KQvK MT1 attribue déjà environ 5,8 % du CPU à `trylock` sans contention des tables. Avant de changer le protocole, les compteurs utiles suivants seraient : nombre total d’acquisitions par table, appels/slots parcourus par `mt_gen_pos`, et reprises d’internement classées selon leur cause.


**Implémentation de l’internement avec réserve locale.** Le chemin proposé ci-dessus est maintenant actif dans `mt_intern`. Après un premier miss et sous le mutex du segment, il consomme un emplacement et un UID déjà réservés uniquement si la table reste sous son seuil de croissance. Il initialise les enfants et la référence, attribue l’UID, puis publie le nœud avant de relâcher ce même mutex. Aucune allocation, réservation globale ou coopération GC n’a lieu dans cette section. Les hits conservent leur résultat canonique et les autres cas suivent le chemin de repli existant.

La sonde utilise de vrais jobs du worker : création sans réserve, publication locale avec toutes les allocations injectées en échec, hit après suppression du résultat du cache AND, bloc d’UID épuisé, réserve locale vide et table atteignant son seuil de croissance. Elle vérifie respectivement une, deux ou trois tentatives de table unique selon le chemin, puis conserve les racines créées à travers une collecte. Le compteur optionnel `local_interned` mesure les publications rapides, donc exactement autant de secondes recherches et acquisitions de mutex évitées. Il occupe le padding des métriques existantes ; les nœuds, tables et réserves ne grossissent pas.


La campagne après modification comporte 54 exécutions avec signatures identiques entre moteurs. En MT4, KBNvK passe de 2,951 à 2,929 s et KQvK de 10,462 à 10,661 s : aucun gain net n’est établi sur ces deux cas, le témoin C68 KQvK ralentissant lui aussi d’environ 1,9 %. Le Puissance 4 passe de 13,191 à 12,340 s, soit 6,5 % de temps écoulé en moins, avec un CPU médian de 28,337 à 26,569 s. Les 2,14 / 3,65 / 4,50 millions de publications locales mesurées en MT4 (KBNvK / KQvK / P4) prouvent la suppression des reprises ; elles ne garantissent pas un gain proportionnel au temps total. Les caches de résultats continuent leurs propres recherches et insertions sous leurs mutex.

Validation : compilation, tests C68MT avec compteurs activés et désactivés, sondes natives avec 1/2/4/8/16 workers sous AddressSanitizer/UBSan et ThreadSanitizer, et 13 tests du collecteur/rendu. La suite générale retrouve les deux échecs déjà connus : `test_material_oracle.ml:90` et `test_chess_solve.py::test_black_promotion_and_optimal_line` (`option is None`).

**15 novembre 2026 — multi-AND sans partitions vides et notifications par worker.**

Le lanceur conserve les partitions sur leurs workers désignés et notifie leurs conditions dédiées, alignées et comptabilisées. Les lots courts utilisent un descripteur sur la pile, sans copies et buffers intermédiaires ; un opérande unique est retenu directement. Les tâches vides sont supprimées. La réduction finale reste sur un worker pour conserver ses réserves locales de nœuds et d’UID.

Contrôle natif avant/après : 7 répétitions alternées, 16 workers, 256 segments, budget de 2 Gio, largeur 32, profondeur 20. Les temps ci-dessous sont les médianes des 8 applications, hors construction et comptage ; les signatures sont identiques. Les résultats bruts sont dans `/tmp/c68mt-multi-review/native-final.json`.

| Opérandes | Avant (ms) | Après (ms) | Tâches par appel avant → après |
| --- | ---: | ---: | ---: |
| 2 | 3.798 | 3.448 | 16 → 1 |
| 4 | 29.282 | 25.640 | 17 → 3 |
| 32 | 96.800 | 97.757 | 31 → 31 |

Le gain mesuré sur le petit lot de quatre opérandes est d’environ 12 %. Le cas de 32 opérandes reste proche du contrôle. Ces microbenchmarks ne démontrent pas un gain de ×2 sur les jeux complets.

Validation : tests OCaml C68MT et CLI, compteurs activés/désactivés, notifications limitées aux workers destinataires, nombres exacts de tâches, survie des résultats après GC, alignement et budget des conditions, échecs de chaque initialisation de condition, échecs partiels du pool ; sondes ASan/UBSan et TSan avec 1/2/4/8/16 workers.

**15 novembre 2026 — croissance des mémos de renommage sous pression mémoire.**

Le profil fourni sur le Puissance 4 6×5, gravité, 6 workers place presque tous les échantillons sous `mt_rename_native → collect_support → key_set_insert → kh_resize_seen68 → memset`, directement ou via `mt_try_alloc`. Ce profil identifie le chemin coûteux ; le scénario de refus d’allocation a été reproduit séparément avec une table pleine et un budget contraint.

Les tables `seen`/`memo` utilisaient `mt_try_alloc`, sans purge des caches de résultats en cas de refus. Le resize pouvait initialiser ses nouveaux flags, échouer ensuite sur les clés/valeurs, puis recommencer à l’insertion suivante. La correction passe par la récupération standard : purge des générations `old`, nouvelle tentative et récupération complète si nécessaire. Un échec persistant termine la transformation avec une erreur mémoire ; les insertions suivantes sur cette table échouent immédiatement sans nouvelle tentative. Le contenu déjà mémorisé reste valide pour les lectures et le nettoyage.

Les flags khash et buffers de réallocation sont maintenant alloués sans mise à zéro préalable inutile. Les flags sont remplis par khash ; les anciennes clés/valeurs sont copiées dans les nouveaux buffers, et les slots inutilisés ne sont lus que si les flags les déclarent occupés. Les métadonnées conservent leur initialisation à zéro. `seen` est libéré après collecte du support, avant construction du mémo de transformation. Tous les octets, y compris les buffers ancien/nouveau simultanément présents, restent comptabilisés.

Validation : reproduction en mémoire réduite ; succès d’une croissance après purge des `old` d’AND/AndExists, avec conservation des générations récentes ; refus définitif de `seen` et `memo`, puis 100 insertions supplémentaires sans allocation ni GC ; vérification des allocations non initialisées ; échecs ponctuels et persistants à 30 points des transformations, résultats et entrées inchangés ; tests OCaml/CLI et ASan/UBSan/TSan à 1/2/4/6/8/16 workers. Aucun benchmark lourd n’a été lancé en parallèle du calcul de l’utilisateur.
