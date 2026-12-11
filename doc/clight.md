# Machine-checked Clight arithmetic and allocation

The verification target is CompCert’s own `Clight.program`. The Rocq constructor `checked_allocation` returns a dependent pair of type `{ p : Clight.program | AllocationCorrect output p }`. Its first projection is the AST. Its second projection proves the execution, memory lifetime, return value and transition-count contract for that same AST. The constructor accepts any certified count expression that computes the input and any certified payload whose specified value lies in 0 through 126 on the admissible inputs. [Constructor and contract](../Clight/AllocationProof.v)

## The signed-I32 theorem

Every expression built from initialized signed-I32 variables, in-range literals, negation, addition, subtraction, multiplication, division and remainder has a certified lowering on its defined inputs. Every intermediate must fit in signed I32. Division and remainder require a nonzero divisor and a representable quotient, and use truncation toward zero. These are obligations on the input domain. A client using `CheckedI32` supplies the obligations when constructing the expression. [Lean constructors and source theorem](../LeanC/Clight.lean)

The two kernels check the following statements about the same ASCII word.

| Kernel | Statement |
|---|---|
| Lean | `i32Word_correct` identifies the exact tree encoded by a source `CExpr` with an `I32EvaluatesIn` derivation. The same word works for every environment in which the expression is defined. `certifiedI32Word` returns that word with its all-input value proof. `decode_word` proves structural round-trip, including operand order, slot numbers and signs. [Source proof](../LeanC/Clight.lean) · [Encoding proof](../LeanC/Clight/Model.lean) |
| Rocq | `compileWord_correct` proves that the decoded tree lowers to an expression of Clight type `tint`. For every matching temporary environment and every memory, if the shared evaluator gives `z`, the Clight expression evaluates to `Vint (Int.repr z)` and every evaluation gives that value. `certifyWord` packages the AST and this theorem before export. [Target proof](../Clight/I32Lowering.v) |

The decoder and partial integer evaluator have one source. Lean reads and elaborates their Gallina function bodies, and Rocq compiles those same bodies. Each kernel supplies its native integers, options, lists and characters. The interchange uses ASCII bytes, zero-based slots, mathematical integers and truncating quotient and remainder. A matching Clight temporary environment represents source slot `i` at positive identifier `i + 1`. The proofs compose at this interface across two kernels. [Shared definitions](../Clight/I32Model.v) · [Lean elaborator](../LeanC/Clight/Shared.lean)

In the checked toolchain, Lean reports `propext` and `Quot.sound` for the source result. Rocq reports the upstream assumptions `Classical_Prop.classic`, dependent functional extensionality, and the two `ClassicalDedekindReals` decision principles (`sig_not_dec` and `sig_forall_dec`) for `compileWord_correct`. The arithmetic modules introduce no project axioms. Use `#print axioms LeanC.Clight.i32Word_correct` in Lean and `Print Assumptions compileWord_correct.` in Rocq to inspect these dependencies.

For example, the word `v1v-` denotes slot zero minus slot one. A Rocq client can construct its AST and conditional proof directly.

```coq
From Stdlib Require Import String.
From LeanCProof Require Import I32Lowering.
Definition difference := certifyWord "v1v-"%string.
```

An application claiming a result for *every* input in its own domain must also establish definedness throughout that domain. `CheckedI32.word_correct` supplies that fact on the Lean side. `checkedWord` accepts the corresponding binding and value contract for clients stating it in Rocq. The allocation program uses this constructor for its count and payload. Lean checks their exact words in the standalone module, and Rocq checks that the published AST is definitionally equal to the certified program. Casts, other widths, pointer reads and calls still require their own lowering proofs. [Lean allocation operands](../Examples/ClightAllocation.lean) · [Published program](../Clight/AllocationProgram.v) · [Allocation proof](../Clight/AllocationProof.v)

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

Export copies the certified standalone module to `.lake/build/AllocationArtifact.v`. It reuses the library for the same proof sources and builds the static library on a cache miss. The executable checks both the embedded program and the shared arithmetic model against the proof snapshot. The published file still defines `prog` and imports only upstream libraries. [Build and export driver](../Clight/check.sh)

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
