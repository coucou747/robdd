# ROBDD et puissance 4

Le projet est organisé en bibliothèques OCaml construites avec Dune :

- `lib/robdd/intf.mli` définit les interfaces des variables et des ROBDD.
- `lib/robdd/plain.ml` implémente les ROBDD à deux terminaux ;
  `complemented.ml` utilise des liens complémentés ; `table.ml` ajoute une
  représentation par table de vérité `int64` pour les fonctions d'au plus six
  variables et utilise des graphes pour les autres.
- `lib/connect4/case.ml` définit les variables d'un plateau ;
  `solver.ml` fournit un foncteur paramétré par une implémentation ROBDD.
- `test/` contient des foncteurs de test appliqués aux trois implémentations,
  ainsi que des tests du calcul des plateaux avec et sans gravité.
- `bin/main.ml` instancie le solveur et affiche les résultats.

Construire et tester :

```sh
dune build
dune runtest
```

Exécuter par exemple un petit plateau :

```sh
dune exec bin/main.exe -- --width 2 --height 2 --align 2 --implementation table
```

Les options `--width`, `--height`, `--align`, `--gravity` et
`--implementation` permettent de choisir le plateau et la représentation
(`plain`, `complemented` ou `table`). Par défaut, le programme calcule le
plateau 4 × 4 sans gravité comme la version d'origine. Le coût en temps et en
mémoire augmente rapidement avec les dimensions.
