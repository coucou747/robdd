# MCC library structure

`Solver` exposes solving and strategy inspection. Its private implementation
follows this dependency direction:

- `Solver_common` and `Solver_serialization`: restart utilities, direct initial
  proofs, PNML and property XML writers.
- `Solver_components`, `Solver_temporal`, `Solver_inspection`: independent
  component results, isolated temporal workers and strategy inspection.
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
