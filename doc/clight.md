# Machine-checked Clight allocation program

The verification target is CompCert’s own `Clight.program`. The Rocq constructor `checked_allocation` returns a dependent pair of type `{ p : Clight.program | AllocationCorrect output p }`. Its first projection is the AST. Its second projection proves the execution, memory lifetime, return value and transition-count contract for that same AST. The constructor accepts any certified count expression that computes the input and any certified payload whose specified value lies in 0 through 126 on the admissible inputs. [Constructor and contract](../Clight/AllocationProof.v)

The checked expression interface covers signed-I32 temporaries, literals and remainder. Each constructor establishes its result for every environment satisfying its preconditions. A temporary needs an initialized binding. A literal needs a range proof. A remainder needs a nonzero divisor and a representable signed division. The constructor derives the remainder’s range. On the Rocq side the stored term is a CompCert expression and its proof uses `Clight.eval_expr` directly. On the Lean side the stored term has an `I32EvaluatesIn` proof. [Lean constructors](../LeanC/Clight.lean) · [CompCert constructors](../Clight/CertifiedExpr.v)

For this example, Lean checks that the operand declarations in the shared module agree with its certified terms. Rocq checks `published_correct` by definitional equality between the public program and the data projection of `certified_example`. Both checks use version-controlled inputs. A new Lean-to-Rocq translation for arbitrary `CExpr` terms would still need a general preservation theorem. [Lean correspondence](../Examples/ClightAllocation.lean) · [Standalone program](../Clight/AllocationProgram.v) · [Target certificate](../Clight/AllocationProof.v)

## Build the proofs

Use the repository’s Lean toolchain and put `rocq` with CompCert on `PATH` for the initial target build. The checked configuration is Rocq 9.1.0, CompCert 3.17, AArch64 with 64-bit pointers. These two commands check the Lean construction and the Rocq library independently. Both can run before the exporter has even been built. [Rocq Platform release](https://github.com/rocq-prover/platform/releases/tag/2026.07.0)

```bash
lake build Examples.ClightAllocation
sh Clight/check.sh
```

The second command checks the library with the active Rocq installation and prints the compiled library directory. A Rocq client using `-Q <directory> LeanCProof` can obtain the program and its proof directly.

```coq
From LeanCProof Require Import AllocationProof.
Definition program := proj1_sig certified_example.
Definition guarantee : AllocationCorrect byte_value program := proj2_sig certified_example.
```

## Export the checked program

```bash
lake -q exe emitClightAllocation
```

Export copies the certified standalone module to `.lake/build/AllocationArtifact.v`. It reuses the library for the same proof sources and builds the static library on a cache miss. The executable checks that its embedded source matches the snapshot being exported. The published file still defines `prog` and imports only upstream libraries. [Build and export driver](../Clight/check.sh)

## Input and results

There is one fixed `main(void)`. A volatile 32-bit read supplies `n` in `0 .. 2³¹−1`. For a positive count, a second volatile read supplies the admission decision, encoded as 0 or 1. These reads are observable Clight events. CompCert’s formal startup calls `main` with an empty argument list. Its built-in malloc rule produces a fresh pointer, so denial is a branch before the allocation call. The experiment’s earlier hosted `argc` and fallible allocator model has a different contract. [Clight startup](https://compcert.org/doc/html/compcert.cfrontend.Clight.html) · [CompCert external calls](https://compcert.org/doc/html/compcert.common.Events.html) · [Earlier experiment](scoped_allocation.md)

| Input | Return | Clight transitions | Peak new heap payload |
|---|---:|---:|---:|
| Zero count | 0 | 6 | 0 bytes |
| Positive count, denied | 127 | 10 | 0 bytes |
| Positive count, admitted | `n % 127` | 26 | `n` bytes |

## What is proved

- **Types and expressions.** The Lean reference requires the signed I32 declaration at slot zero. The `payload.evaluates` field gives the source result for every admissible initialized input. `eval_byte` proves its counterpart for the exact target term under a matching Clight temporary environment. The remainder fits in an unsigned byte, so the cast and load preserve the value.
- **Dynamic allocation.** `heap_operations` proves that the actual malloc, store, load and free operations can execute for every admitted positive size. `payload_extent` identifies exactly which nonnegative byte offsets have permission in the fresh block. `released` proves that all payload permissions are gone after free. The zero and denied paths preserve the initial memory.
- **Complexity.** `program_execution`, `all_returns` and `transition_bound` establish exact path lengths and a uniform bound of 26 CompCert transitions. The allocation calls, control flow, function entry and return count. The peak refers to newly allocated client payload. CompCert’s private header, global storage, native allocator work and machine cycles are outside that measure.
- **Whole program.** `program_execution` starts from CompCert’s initialized globals and ends in its formal final state. `all_prefixes` proves that every reachable prefix compatible with the supplied events can finish with the specified result in exactly the remaining number of steps. `all_returns` shows that any terminating execution with those events has the prescribed return value and transition count. [Whole-program proofs](../Clight/AllocationProof.v) · [Trace and determinacy lemmas](../Clight/Execution.v)

These statements use the upstream CompCert and Rocq library assumptions. The general determinacy lemma uses CompCert’s existing external-call determinacy contract. The program itself invokes only volatile loads, malloc and free. The proof build uses the Rocq compiler and the imported CompCert library. Assembly generation, source-to-binary resource transfer and the remaining expression families are separate roadmap items. [Roadmap](roadmap.md) · [Expression inventory](expression_hardening.md)
