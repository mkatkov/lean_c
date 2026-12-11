# Machine-checked Clight allocation program

The verification target is the generated CompCert `Clight.program`. Lean constructs a scoped signed-I32 input and the expression `n % 127`. Rocq elaborates those operands into the program and checks theorems over CompCert’s own `Clight.eval_expr`, `Clight.step1`, and `Mem` definitions. This is per-program translation validation. A general preservation theorem for the Lean emitter remains open. [Lean terms and source theorem](../LeanC/Clight.lean) · [Program](../Clight/AllocationProgram.v) · [Target theorems](../Clight/AllocationProof.v)

## Check and generate

Use the repository’s Lean toolchain and put `rocq` with CompCert on `PATH`. The checked configuration is Rocq 9.1.0, CompCert 3.17, AArch64 with 64-bit pointers, from Rocq Platform 2026.07.0. From the repository root run the command below. It builds the Lean emitter, assembles the Clight module in a temporary directory, checks the target proofs and publishes `.lake/build/AllocationArtifact.v` on success. The resulting file defines `prog` and can be imported with CompCert alone. [Proof driver](../Clight/check.sh) · [Rocq Platform release](https://github.com/rocq-prover/platform/releases/tag/2026.07.0)

```bash
lake -q exe emitClightAllocation
```

## Input and results

There is one fixed `main(void)`. A volatile 32-bit read supplies `n` in `0 .. 2³¹−1`. For a positive count, a second volatile read supplies the admission decision, encoded as 0 or 1. These reads are observable Clight events. CompCert’s formal startup calls `main` with an empty argument list. Its built-in malloc rule produces a fresh pointer, so denial is a branch before the allocation call. The experiment’s earlier hosted `argc` and fallible allocator model has a different contract. [Clight startup](https://compcert.org/doc/html/compcert.cfrontend.Clight.html) · [CompCert external calls](https://compcert.org/doc/html/compcert.common.Events.html) · [Earlier experiment](scoped_allocation.md)

| Input | Return | Clight transitions | Peak new heap payload |
|---|---:|---:|---:|
| Zero count | 0 | 6 | 0 bytes |
| Positive count, denied | 127 | 10 | 0 bytes |
| Positive count, admitted | `n % 127` | 26 | `n` bytes |

## What is proved

- **Types and expressions.** The Lean reference requires the signed I32 declaration at slot zero. `allocationByte_evaluates` gives the source result for every admissible initialized input. `eval_byte` proves its counterpart for the exact target term under a matching Clight temporary environment. The remainder fits in an unsigned byte, so the cast and load preserve the value.
- **Dynamic allocation.** `heap_operations` proves that the actual malloc, store, load and free operations can execute for every admitted positive size. `payload_extent` identifies exactly which nonnegative byte offsets have permission in the fresh block. `released` proves that all payload permissions are gone after free. The zero and denied paths preserve the initial memory.
- **Complexity.** `program_execution`, `all_returns` and `transition_bound` establish exact path lengths and a uniform bound of 26 CompCert transitions. The allocation calls, control flow, function entry and return count. The peak refers to newly allocated client payload. CompCert’s private header, global storage, native allocator work and machine cycles are outside that measure.
- **Whole program.** `program_execution` starts from CompCert’s initialized globals and ends in its formal final state. `all_prefixes` proves that every reachable prefix compatible with the supplied events can finish with the specified result in exactly the remaining number of steps. `all_returns` shows that any terminating execution with those events has the prescribed return value and transition count. [Whole-program proofs](../Clight/AllocationProof.v) · [Trace and determinacy lemmas](../Clight/Execution.v)

These statements use the upstream CompCert and Rocq library assumptions. The general determinacy lemma uses CompCert’s existing external-call determinacy contract. The program itself invokes only volatile loads, malloc and free. No host C compiler or regression suite is involved in the proof driver. Assembly generation, source-to-binary resource transfer and the remaining expression families are separate roadmap items. [Roadmap](roadmap.md) · [Expression inventory](expression_hardening.md)
