# lean_c

LeanC aims to generate portable C from Lean 4 with machine-checked guarantees about results, memory use and resource bounds. The current milestone on `expressions` is **expression verification**. The long-term goal is for a paper that describes a constructive algorithm to ship its formal statement, proofs and reproducible production code together.

One input-dependent program now has a Lean proof across types, expressions, allocation, complexity and whole-program emission. It allocates one byte per command-line argument, writes and reads the first byte, and frees the block. The proof covers zero arguments and allocator failure. It validates the actual C text, the value returned by `main`, an eight-instruction upper bound and zero live payload bytes at return. [Program, assumptions and proof](doc/scoped_allocation.md)

These commands check the theorem and print the certified C.

```bash
lake build Examples.ScopedAllocation
lake -q exe emitScopedAllocation
```

The wider language remains at the expression-verification milestone. The certified entry point for this fragment is `C99.emitCertifiedMain`. The prototype `emitProgram` checks its existing program-structure and modeled-cost obligations. [Module guide](doc/modules.md)

## Project guide

- [Roadmap and acceptance criteria](doc/roadmap.md) covers all nine stages, their dependencies and the current milestone.
- [Expression constructor inventory](doc/expression_hardening.md) lists what a client can construct today and the hardening cases for each public path.
- [Allocation contract](doc/allocation_contract.md) explains how to allocate from computed expressions, handle failure and carry live blocks between states.
- [Complexity and publication plan](doc/complexity_extensibility.md) evaluates the existing cost library and the extensions required for results across computational complexity.
- [Module guide](doc/modules.md) maps these responsibilities to the source. [Design notes](doc/ideas.md) record the original motivations.

## Testing and examples

Build the default target and run all six suites from the repository root.

```bash
lake build
./.lake/build/bin/test
```

The runner stops at the first failure. The tests under `Tests/` also serve as usage examples. `TestEmit` invokes a system C compiler and runs the generated arithmetic demo. A second C99 harness checks observable arithmetic, cast and table-index results. [Runner](test.lean) · [C smoke test](Tests/TestEmit.lean)

To add a suite, define `test : IO UInt32` in its namespace in `Tests/MyExample.lean`, import the module in `test.lean`, and add `MyExample.test` to the list passed to `runAll`. Return zero for success.
