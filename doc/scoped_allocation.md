# Hosted C99 interpreter experiment

This experiment was retired with the [old output modules](removal_review.md). Its code and proofs are available at revision `c7ed339`. The project’s verification target is CompCert Clight. The two models have separate startup, allocator and cost rules. [Current Clight milestone](clight.md)

This complete program uses the hosted C argument count `n` as an allocation size. On success it writes `n % 127` to the first byte, reads it back into an `int`, frees the block and returns the value. A specification covers every admissible input and every allocator reply. The original proof is in `Examples/ScopedAllocation.lean` at that revision.

| Condition | Return value of `main` | Modeled steps | Peak live payload bytes | Live bytes at return |
|---|---:|---:|---:|---:|
| `n = 0` | 0 | 2 | 0 | 0 |
| `n > 0` and allocation fails | 127 | 4 | 0 | 0 |
| `n > 0` and allocation succeeds | `n % 127` | 8 | `n` | 0 |

## Historical reproduction

Only in a checkout of `c7ed339`, the first command checks the Lean proof and the second prints the string certified under the local semantics.

```bash
lake build Examples.ScopedAllocation
lake -q exe emitScopedAllocation
```

The experiment used `emitCertifiedMain` to pair the generated string with a proof about the decoder and interpreter in `LeanC/C99.lean`. The current build has no such executable.

## What the kernel checked

1. **Types and literals.** The scope declares `x0` (argument count) as signed I32 and `x1` (argument vector) as a pointer to a pointer to char. Constructing its reference requires the exact declaration at slot zero. Reading it requires an initialized in-range binding. The literal 127 fits I32, and the generated preprocessor guard checks the target’s integer range, byte width and capacity to represent the requested size. [Variable references](../LeanC/Variables.lean) · [Scoped evaluation](../LeanC/Verification.lean)
2. **Expressions.** For every `0 ≤ n ≤ INT_MAX`, the bound variable evaluates to `n`, and the remainder expression evaluates to `n % 127`. On the positive branch its byte conversion is exact. [Retained remainder proof](../LeanC/Clight.lean#L276)
3. **Dynamic allocation.** The typed request uses that same input count. A successful handle resolves to its precise extent in the Lean heap. The theorem `certified_execution` relates that extent to the peak in the emitted program. Target semantics require a positive live object for the store and an initialized byte for the load. The failure path returns before either access. [Allocation contract](allocation_contract.md)
4. **Complexity.** `resource_bounds` gives a pointwise bound of eight instructions and `n` live payload bytes. `time_O1` and `peak_linear` express the corresponding growth bounds using the project's `BigO`. One step counts one decoded instruction, including a guard with its immediate return. The measure excludes startup, allocator internals, stack, and allocator metadata. The execution theorem applies at every representable input size.
5. **Whole program.** The decoder consumes the complete string, including the header guard, `main` signature, declarations, every statement and end of input. It checks declaration order even after an unconditional return. The kernel reduces the decoder on the emitted string. A separate theorem proves that the resulting instructions execute with the specified observations for all inputs and replies. The emitted file is the string in this certificate.

## Where the proof ends

The theorem uses the historical semantics for this restricted C99 source language. Its target is a hosted C99 implementation with eight-bit bytes, the stated signed-int range and `SIZE_MAX ≥ INT_MAX`. It assumes conforming headers, normal hosted startup, and the usual `malloc`/`free` contract. The observable result is the value returned by `main`. The model treats the allocator reply as an input and the freshly allocated byte as uninitialized. A theorem relating this small semantics to an independent full-C semantics or to machine code is future work. [C99 §§5.1.2.2, 6.3.1.3, 6.5.5 and 7.20.3](https://landley.net/c99-tc3.html)

Lean proofs supply the evidence for generation. Compiling or running the resulting file on a particular host is a separate integration check for the toolchain and environment. The other expression families and general programs have their own outstanding proof obligations. [Expression inventory](expression_hardening.md) · [Full roadmap](roadmap.md)
