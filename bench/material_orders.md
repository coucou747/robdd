# Ordre des deux échiquiers dans C68

Le modèle matériel entrelaçait déjà les copies courante et suivante. Cette
comparaison oppose cet ordre à deux blocs séparés, sur les onze matériels
jusqu'à trois pièces, deux rois inclus.

Pour une largeur `W = 6 * max_pieces + 4`, une variable conserve son identité
`(bit, copie)`. Son rang est `2 * bit + copie` en mode `interleaved`, et
`copie * W + bit` en mode `separated`. Dans les deux cas, `compare` trie les
rangs croissants et l'indice C vaut `2 * W - 1 - rang`. L'ordre des bits à
l'intérieur d'une copie est identique ; les renommages courant/suivant
préservent donc l'ordre des variables actives.

Le choix est effectué à la construction du modèle :

```ocaml
module V = Chess.Material_endgames.Variables_with_order(Config)(struct
  let order = Chess.Material_endgames.Boards_separated
end)
module B = Robdds.C68.Make(V)
module G = Chess.Material_endgames.Make(B)(Config)
```

Le module historique `Variables(Config)` garde l'ordre entrelacé. Aucune
modification de C68 n'est nécessaire pour cette permutation.

## Protocole

Chaque ordre démarre dans un processus neuf. Les matériels sont traités dans
le même ordre, avec les mêmes dépendances et un cache AND persistant de
500 000 entrées par génération. Le profilage est désactivé. Les générations
sont chronométrées individuellement ; le temps total et le pic RSS du worker
entier sont mesurés par `rss_monitor.exe`.

Les limites sont de 600 secondes et 8 Gio d'espace virtuel par processus.
Les comptes sont comparés aux références indépendantes pour les onze
matériels, puis entre les deux ordres. Les comptes partiels d'un processus
interrompu sont comparés au processus complet avant d'être affichés. Les
mesures interrompues ne sont pas présentées comme des temps complets.

Les tests vérifient la bijection des indices, leur cohérence avec `compare`,
les renommages, les images/préimages, et les classifications de KvK sur un
sous-plateau pour les deux ordres. Les tests du collecteur vérifient également
le passage du paramètre et le traitement des résultats interrompus.

## Reproduire

```sh
dune build --profile release bench/material_worker.exe bench/rss_monitor.exe
python3 bench/material_order_benchmark.py _build/default/bench/material_worker.exe \
  _build/default/bench/rss_monitor.exe bench/material_orders.json \
  --svg bench/material_orders.svg --reference bench/material_reference.json --samples 1
```

`--samples` vaut 3 par défaut ; les ordres sont alternés entre les tours de
mesure. Après un dépassement de limite, cet ordre n'est pas relancé dans les
tours suivants. Les options `--timeout`, `--memory-mib` et `--cache-limit`
permettent de changer les limites. Les données brutes et le graphique sont
[material_orders.json](material_orders.json) et
[material_orders.svg](material_orders.svg).

## Mesure du 12 novembre 2026

Un essai par ordre, avec les limites et le cache ci-dessus :

| Ordre | Matériels terminés | Temps du processus | Pic RSS |
| --- | ---: | ---: | ---: |
| Entrelacé, ordre actuel | 11/11 | 25,065 s | 196,0 Mio |
| Deux blocs séparés | 2/11 | interrompu après 600,027 s | 856,7 Mio |

L'ordre séparé a terminé KvK et KQvK, puis a atteint la limite de temps pendant
KRvK. Son temps affiché ne correspond donc pas au calcul des onze matériels.
Les classifications et nombres d'itérations des deux matériels terminés
concordent avec ceux de l'ordre entrelacé, dont les onze recensements sont
vérifiés avec les références.

| Matériel terminé dans les deux ordres | Entrelacé | Séparé |
| --- | ---: | ---: |
| KvK | 0,118 s | 0,440 s |
| KQvK | 6,113 s | 371,645 s |

Sur KQvK, le temps de génération est ainsi environ 61 fois plus élevé avec
les deux blocs séparés dans cet essai. L'ordre entrelacé reste le défaut.
Cette mesure unique ne caractérise pas la variance ; la suite de tests a aussi
tourné brièvement pendant l'essai séparé. La borne de temps, les résultats
partiels et les comptes exacts sont conservés dans le JSON.
