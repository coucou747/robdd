# MCC library structure

`Solver` exposes solving and strategy inspection. Its private implementation
follows this dependency direction:

- `Solver_common` and `Solver_serialization`: restart utilities, direct initial
  proofs, PNML and property XML writers.
- `Solver_components`, `Solver_temporal`, `Solver_inspection`: independent
  component results, cooperative temporal contexts and strategy inspection.
- `Solver_symbolic` and `Solver_backend`: model compilation, exploration,
  property evaluation and backend setup.
- `Solver_adaptive`, `Solver_pt_pipeline`, `Solver_colored`: adaptive retries,
  P/T request routing and colored-input orchestration.

The recursive P/T entry point is passed explicitly as `pt_runner`; implementation
modules do not depend on the public `Solver` module.

## Symbolic models

`Symbolic.Make(B)` exposes shared types and these operation groups:

| Group | Responsibility |
| --- | --- |
| `Model` | Fields, events, roots, token reconstruction and replacement seeds |
| `Compile` | Prepared layout compilation |
| `Arithmetic` | Shared ROBDD boolean and exact integer operations |
| `Image` | Images, preimages, deadlocks and resumable predecessor work |
| `Explore` | Reachability strategies, overflow checks and block checkpoints |
| `Phase` | Phase specialization, certificates, compaction and population closure |
| `Witness` | Replayable paths in original Petri coordinates |
| `Diagnostics` | Metrics, timings and exploration profiles |

The corresponding implementation modules are private. `Symbolic_model` owns
shared model types; the arithmetic, compilation, image and relation modules use
those applicative types. Phase types are shared by certificate, population and
orchestration modules. Their internal exceptions have a common runtime identity.

A model's roots belong to its supplied backend. Refactoring these operations does
not create another backend manager. The Table manager and committed checkpoints
are allocated outside the adaptive attempt function and survive bound extensions.
Compilation and attempt-local caches keep their previous lifetimes.

Population contexts explicitly share roots, encodings, counters, memory readers,
partial jobs and budget callbacks. A completed or beneficial partial result is
committed through the same callbacks as before. Quotient roots must be interpreted
through their restoration/counting operations; they are not original markings.

## Early proofs and interface exploration

`Early_proofs` is a public facade over concrete walks and budgets, CTL probes,
LTL witnesses, LTL orchestration and global/StateSpace proofs. Its budget and
finished exceptions are aliases of the common implementation exceptions.

`Interface_space` is a public facade over partition validation and diagram
exploration. Diagram types are shared with local closure operations. A
polymorphic memoization record shares the original per-solve caches and eviction
policy across diagram operations with different key and value types.

## Interfaces and validation

Every library compilation unit has an `.mli`. Mutable request interning and
reachability feedback are abstract. Dependency and monotone plans expose private
records where callers need read access. Petri incidence, configuration records
and property/request AST constructors remain available to their callers.

Initial signatures were inferred with `opam exec -- ocamlc -i`, using the include
paths reported by `opam exec -- dune ocaml dump-dot-merlin lib_mcc` and the
project's `-strict-sequence` setting. Public operation groups and implementation
contracts are narrowed from those inferred types. Use Merlin's JSON type and
reference queries when changing them.

The single `test_mcc` executable calls thematic test groups in their original
order. `Mcc_test_common` initializes the native manager's memory override once
and supplies the shared manager, symbolic modules and fixtures.

Run:

```sh
opam switch show
opam exec -- dune build @all
opam exec -- dune runtest test_mcc
```

Catalogue benchmark campaigns remain separate from unit tests and use the local
`mcc-bench` service described in `../data_mcc/README.md`.

## Contrats de résultat et ressources

En mode normal, `StateSpace` fournit quatre mesures exactes : `states`,
`transitions` (tirs), `max_token_per_marking` (maximum total) et
`max_token_in_place` (maximum par place). Avec `--diagnostics true`, une
exploration complète fournit aussi les comptes d’états pour les examens de
propriétés, les blocages et les nœuds ROBDD lorsque la représentation le permet.
Les champs optionnels non calculés valent `null`, jamais un zéro implicite.
Le comptage séparé des nœuds porte `nodes_source: "count_nodes"` ; son temps
`timings.count_nodes` est distinct de `timings.count_exact`. Les sous-temps de
`counting` totalisent `count_exact`. Les réponses exactes déjà acquises restent
disponibles après interruption. Une preuve de non-bornitude rend
`state_space_finite: false` et conserve les métriques finies à `null`.

La vivacité colorée porte sur les transitions d’origine : chacune doit pouvoir
redevenir tirable depuis tout marquage atteignable, pour au moins une de ses
liaisons. Une transition sans liaison possible est non vivante ; un réseau
sans transition satisfait la conjonction vide. Les réductions doivent conserver
ces obligations originales.

Le budget mémoire utilise le RSS du processus. Un lanceur qui entre réellement
dans un cgroup dédié transmet son chemin par `MCC_MEMORY_CGROUP` ; dans ce cas
seulement, le lecteur prend aussi en compte `memory.current`. Un groupe parent
partagé n’est pas imputé au solveur. Sous `RLIMIT_AS`, un échec du chargeur à
mapper une bibliothèque est classé `OUT_OF_MEMORY` ; une bibliothèque absente
reste une erreur interne.

Les scripts internes sont résolus dans `MCC_SCRIPT_DIR` lorsqu’il est défini,
sinon dans `../scripts` par rapport au répertoire de l’exécutable. Les ressources
sont déclarées dans Dune ; les workers peuvent être lancés hors du dépôt avec
des chemins d’entrée absolus. Le maximum total évite une addition ROBDD globale
si le marquage initial atteint la somme de bornes individuellement certifiées ;
les planchers d’encodage ne sont pas des certificats.

### Tranches temporelles coopératives

Les calculs CTL/LTL utilisent des contextes dans le processus du solveur.
Chaque propriété restante reçoit d’abord un essai d’au plus cinq secondes,
dans une enveloppe limitée à 15 % du temps restant. Les preuves obtenues
alimentent immédiatement la simplification certifiée. Les propriétés compatibles
partagent ensuite une préparation ROBDD et leurs points fixes reprenables ;
les tranches internes commencent à cinq secondes puis augmentent progressivement.
La phase partagée conserve une réserve pour les replis individuels. Un timeout
court reste indécidé et ne bloque pas les nouvelles tentatives, notamment après
une nouvelle génération de preuves.

La simplification du modèle intervient aux frontières de passes, après le
nettoyage des opérations interrompues. Les verdicts et contraintes certifiées
survivent aux changements de génération. Les checkpoints ROBDD restent locaux
au contexte et respectent les limites de rétention existantes ; une nouvelle
préparation n’importe pas de racines d’un encodage incompatible.

Le backend natif reçoit une échéance par tranche, partagée par ses workers,
et remonte un timeout distinct d’un échec mémoire. Le convertisseur d’automates
LTL conserve son processus auxiliaire, avec une lecture interruptible et un
nettoyage de son groupe de processus. Les anciens jobs `--ltl-worker` restent
lisibles pour l’interopérabilité ; l’ordonnanceur normal ne les lance plus.
