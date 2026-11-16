# Puissance 4 : Classic, Böck Morton et Böck par colonnes

![Comparaison de Classic, Böck Morton et Böck par colonnes](connect4_encoding_comparison.svg)

5×4, alignement 4, gravité. Une exécution par configuration, sans échauffement.

`classic` utilise deux bits par case et l’ordre Morton ; `bock` utilise un bit par case et un bit supplémentaire par colonne, avec l’ordre Morton ; `bock-columns` utilise les mêmes bits que `bock`, ordonnés par colonne, puis par hauteur, sentinelle comprise.

Deux copies entrelacées, aucune canonisation ; 256 segments pour C68MT, quatre workers. C68 est séquentiel et ne possède pas de réglage de segmentation. Chaque commande reçoit `--segments 256`. Affinité CPU 8–11, budget natif 2 Gio, plafond virtuel 4 Gio, délai mural 90 s par processus.

| Encodage | Backend | Variables état / total | Statut | Temps (s) | CPU cumulé (s) | Pic RSS (Mio) |
|---|---|---:|---|---:|---:|---:|
| classic | c68 | 40 / 80 | ok | 19.793 | 19.788 | 654.4 |
| bock | c68 | 25 / 50 | ok | 25.135 | 25.130 | 763.2 |
| bock-columns | c68 | 25 / 50 | ok | 11.538 | 11.535 | 617.0 |
| classic | c68mt | 40 / 80 | ok | 11.779 | 32.848 | 1245.4 |
| bock | c68mt | 25 / 50 | ok | 12.504 | 34.395 | 1319.8 |
| bock-columns | c68mt | 25 / 50 | ok | 5.717 | 16.448 | 705.6 |

Vérification : 6 exécutions complètes sur 6. Toutes les lignes de couches, les trois totaux négamax et le résultat initial sont identiques.

Les sorties complètes, les erreurs, les commandes et les compteurs CPU sont conservés dans le [JSON](connect4_encoding_comparison.json). Une mesure unique ne permet aucune conclusion statistique sur les écarts faibles.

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

Conditions de campagne : Six exécutions séquentielles après la fin de la compilation et des vérifications du générateur. Aucun test, compilation ou autre calcul lancé par cet agent en parallèle des mesures. Les autres activités de la machine et les fréquences CPU ne sont pas contrôlées.

[Campagne précédente, conservée pour traçabilité](archive/connect4_encoding_morton_only/connect4_encoding_comparison.md).

Activité des CPU 8–11 avant la campagne (observation de deux secondes, sans calcul du solveur) : cpu8 : 10.2 %, cpu9 : 10.3 %, cpu10 : 10.7 %, cpu11 : 16.2 %. Les compteurs CPU par exécution figurent dans le JSON. Cette observation ne garantit pas une machine exclusivement réservée.

Machine : Linux-6.12.113+deb13-amd64-x86_64-with-glibc2.41. CPU : Intel(R) Xeon(R) CPU E5-2665 0 @ 2.40GHz.
Date UTC : 2026-11-16T02:28:11.570094+00:00. Temps et RSS : wait4 via rss_monitor.
