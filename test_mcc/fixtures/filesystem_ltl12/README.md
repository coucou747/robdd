# FileSystem — LTLCardinality, propriété 12

Reproducteur isolé de la propriété historiquement résolue à `true` en
0,141 seconde, **après préparation du contexte**. Ce temps ne comprenait pas
la préparation ni les preuves précédentes. L'ancien verdict est l'oracle de
non-régression ; ce n'est pas une nouvelle validation par référence MCC.

```sh
opam exec -- dune build @test_mcc/runtest-filesystem-ltl12 --no-buffer
```

L'alias est volontairement séparé de `runtest` : il reproduit actuellement une
régression connue et **échoue** au budget de dix secondes. Il doit passer quand
la régression sera corrigée, puis pourra rejoindre les tests ordinaires. Le
test distingue les budgets de préparation (60 s par défaut) et de point fixe (10 s),
attend explicitement le verdict `true` et publie le dernier profil en cas
d'échec. Le budget natif est de 3 Gio par défaut, avec quatre workers ;
`ROBDD_C68MT_MEMORY_LIMIT` permet de reprendre le budget d'une ancienne campagne.

## Données figées

- `model.pnml` : modèle original, 561 places, empreinte SHA-256
  `4822af7e4abab75f75bab61461f164cb88df6fda819b2477741f8d0e228e5589`.
  Le test applique la suppression structurelle des constantes et vérifie
  qu'il reste 551 places, comme dans le contexte du service.
- `properties.xml` : uniquement `FileSystem-PT-N05I10B10-LTLCardinality-12`.
- `automaton.json` : atomes et automate de Büchi à deux états, reconstruits
  depuis les artefacts Spot de l'ancien essai
  `357193e0-f75a-49c3-9c92-92c283bffcda`, dossier
  `ltl/6e77713ced79a873`. Spot 2.14.4, binaire SHA-256
  `138fca31ec4857c617f112c9a25be006c70973c1068d38726e77555bfe6a9935`.
- `mcc_ltl.py` : transmet cet automate figé au protocole du moteur. Il ne
  lance aucun convertisseur et ne produit aucun verdict.

Le test appelle directement les bibliothèques de préparation et de Büchi.
Il est autonome : aucun corpus installé, Spot, service MCC ou ancien journal
n'est requis. Il ne rejoue pas les quinze autres propriétés ni tous les
certificats du contexte parent ; la campagne reste nécessaire pour valider
la résolution complète.

## Diagnostic du 21 décembre 2026

La préparation actuelle termine en environ deux secondes. Le moteur reste
dans la première préimage du point fixe, avant de terminer son premier tour.
Les mesures séparées montrent que les 520 préimages de transitions prennent
environ 0,16 seconde, tandis que leur union globale et le calcul des blocages
sur le domaine élargi dépassent chacun un budget de trois secondes. L'échec
se reproduit avec Table, sans quantification bornée, et avec les préimages
gardées : ce n'est donc pas uniquement le cache natif corrigé sur PGCD.

La comparaison des préparations identifie un changement concret dans
`feeb9ae` : la complétion d'invariants certifie désormais `idle <= 5`, qui
n'était auparavant qu'un plancher d'encodage. Le moteur devient admissible
au chemin LTL à la volée et à son domaine relâché, qui omet des contraintes
de reconstruction. Les groupes et reconstructions du modèle complet restent
identiques dans cette comparaison, mais l'univers sur lequel le produit
travaille change. Cette bascule est une piste causale importante ; elle ne
prouve pas encore à elle seule toute la chaîne des 0,14 seconde historiques.

Les essais de disposition intercalée, de domaine strict et de restriction
du calcul de blocage n'ont pas donné de correctif validé. Ils n'ont pas été
conservés dans le moteur. Les sondes et leurs sorties sont dans
`/tmp/fs-unit-*.log` pour cette session.

## Bissection de la décision de stratégie

La bissection dans une copie indépendante du dépôt donne
**`feeb9aedc8824d27fa6c6391e8bb138b8453834f`** comme premier commit du
mode `on-the-fly`, avec son parent `fba79a8` en mode `forward-reachable`.
Le journal est dans [strategy-bisect.log](strategy-bisect.log), et les
mesures des deux extrémités dans [strategy-boundary.json](strategy-boundary.json).
Le test de décision constate exactement les mêmes 551 places, 88 variables,
groupes et reconstructions. La borne d'`idle` vaut toujours 5 ; seul son
statut devient certifié grâce aux invariants complétés.

Avant cette bascule, `Solver` calcule l'ensemble atteignable par exploration
avant, puis transmet cet ensemble à Büchi. Ensuite, il peut utiliser directement
le domaine d'encodage comme surapproximation et omettre l'exploration initiale.
Les 0,141 seconde historiques concernent seulement la vérification Büchi,
pas les calculs qui fournissaient auparavant son ensemble d'états.

Pour reproduire la bissection sans modifier l'arbre courant :

```sh
bash scripts/bisect_filesystem_strategy.sh
```

Le script vérifie les deux extrémités, construit les révisions dans un clone
temporaire, conserve les résultats JSON et ignore les révisions non compilables.
Le prédicat est explicitement **la décision de stratégie**, pas la réussite
temporelle du test complet. On ne peut pas attribuer honnêtement le timeout
entier à un commit par ce seul prédicat : l'ancien exécutable était modifié
et le test isolé n'a pas encore une extrémité historique complète validée.

Le test d'exécution sur `feeb9ae` confirme cependant l'échec : préparation en
3,45 secondes puis dépassement du budget de dix secondes dans Büchi, voir
[feeb-runtime.log](feeb-runtime.log). Pour ce portage ancien, seuls le chemin
du fournisseur d'automate figé et le lecteur mémoire ont été normalisés :
le test mesure le RSS plutôt qu'un cgroup parent partagé. Les calculs de
réduction, la sélection et les algorithmes de résolution sont ceux du commit.

La calibration complète du parent `fba79a8` n'a pas terminé la préparation
avec un budget de 1 800 secondes et 9 Gio natifs ; elle n'a donc pas atteint
Büchi, voir [fba-calibration.log](fba-calibration.log). Sur le code actuel,
forcer le parcours avant n'a pas non plus terminé la préparation dans le
budget de 300 secondes, voir
[current-forward-calibration.log](current-forward-calibration.log).
Ces observations ne constituent aucune borne « bonne » ou « mauvaise » du
verdict de Büchi. Le reproducteur renvoie désormais **125** si sa préparation
est interrompue, afin que `git bisect run` ignore ce cas au lieu de déclarer
une régression de résolution.

Le reproducteur suit désormais la décision réelle du solveur. Sa première
version imposait `on_the_fly=true`, y compris aux anciennes révisions : elle
ne pouvait donc pas servir telle quelle à bisecter le succès historique.
Les arguments facultatifs permettent une comparaison contrôlée :

```sh
# Même révision, mais parcours historique avec un budget de préparation accru.
ROBDD_C68MT_MEMORY_LIMIT=9663676416 MCC_SCRIPT_DIR="$PWD/scripts" \
  opam exec -- dune exec test_mcc/test_filesystem_ltl_regression.exe -- \
  "$PWD/test_mcc/fixtures/filesystem_ltl12" forward 300
```

Le deuxième argument vaut `auto`, `forward` ou `on-the-fly` ; le troisième
est le budget de préparation, exploration comprise. Le budget du point fixe
reste dix secondes. L'exploration avant doit terminer avant de comparer ce
dernier temps : son interruption n'est pas une réfutation du verdict.
