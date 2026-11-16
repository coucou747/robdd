# Puissance 4 : Classic et Böck

![Comparaison des encodages Classic et Böck](connect4_encoding_comparison.svg)

5×4, alignement 4, gravité. Une exécution par configuration, sans échauffement.

Deux copies entrelacées, ordre Morton, aucune canonisation ; 256 segments pour C68MT, quatre workers. C68 est séquentiel et ne possède pas de réglage de segmentation. Chaque commande reçoit `--segments 256`. Affinité CPU 8–11, budget natif 2 Gio, plafond virtuel 4 Gio, délai mural 90 s par processus.

| Encodage | Backend | Variables état / total | Statut | Temps (s) | CPU cumulé (s) | Pic RSS (Mio) |
|---|---|---:|---|---:|---:|---:|
| classic | c68 | 40 / 80 | ok | 19.565 | 19.562 | 654.6 |
| bock | c68 | 25 / 50 | ok | 25.018 | 25.012 | 763.0 |
| classic | c68mt | 40 / 80 | ok | 12.084 | 33.074 | 1241.9 |
| bock | c68mt | 25 / 50 | ok | 12.273 | 34.264 | 1317.3 |

Vérification : `{"complete_runs": 4, "all_four_complete": true, "complete_results_equal": true, "comparison": "every layer row, all three negamax totals, and initial result"}`.

Les exécutions incomplètes ne permettent pas de comparer les résultats finaux. Les sorties complètes, les erreurs et les commandes sont conservées dans le JSON. Une mesure unique ne permet aucune conclusion statistique sur les écarts faibles.

Totaux négamax W/D/L (premier joueur, positions non terminales) : 903526 / 1266302 / 930551.

Résultat depuis la position initiale (plateau vide, premier joueur aux traits) : la partie est nulle avec un jeu optimal.

| Pli | Non terminales | Gagnées dernier coup | Gagnées adversaire | Nulles |
|---:|---:|---:|---:|---:|
| 20 | 0 | 26434 | 0 | 37334 |
| 19 | 127232 | 94848 | 0 | 0 |
| 18 | 270770 | 114414 | 0 | 0 |
| 17 | 386960 | 172563 | 0 | 0 |
| 16 | 501734 | 117858 | 0 | 0 |
| 15 | 489525 | 130812 | 0 | 0 |
| 14 | 449532 | 59842 | 0 | 0 |
| 13 | 333439 | 54728 | 0 | 0 |
| 12 | 240187 | 17185 | 0 | 0 |
| 11 | 143234 | 13971 | 0 | 0 |
| 10 | 83638 | 2782 | 0 | 0 |
| 9 | 41335 | 2170 | 0 | 0 |
| 8 | 19867 | 221 | 0 | 0 |
| 7 | 8155 | 170 | 0 | 0 |
| 6 | 3230 | 0 | 0 | 0 |
| 5 | 1070 | 0 | 0 | 0 |
| 4 | 345 | 0 | 0 | 0 |
| 3 | 95 | 0 | 0 | 0 |
| 2 | 25 | 0 | 0 | 0 |
| 1 | 5 | 0 | 0 | 0 |
| 0 | 1 | 0 | 0 | 0 |

Conditions de campagne : Nouvelle campagne séquentielle après la fin des vérifications et de la compilation. Aucun test, compilation ou autre calcul lancé par cet agent pendant les quatre mesures. Les autres activités de la machine et les fréquences CPU ne sont pas contrôlées.

[Ancienne campagne avec charge concurrente, conservée pour traçabilité](../connect4_encoding_contended/connect4_encoding_comparison.md).

Activité des CPU 8–11 avant la campagne (observation de deux secondes, sans calcul du solveur) : cpu8 : 10.7 %, cpu9 : 7.9 %, cpu10 : 10.5 %, cpu11 : 10.1 %. Les compteurs CPU par exécution figurent dans le JSON. Cette observation ne garantit pas une machine exclusivement réservée.

Machine : Linux-6.12.113+deb13-amd64-x86_64-with-glibc2.41. CPU : Intel(R) Xeon(R) CPU E5-2665 0 @ 2.40GHz.
Date UTC : 2026-11-16T02:00:57.416606+00:00. Temps et RSS : wait4 via rss_monitor.
