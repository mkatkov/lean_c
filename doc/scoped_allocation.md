# Hosted C99 interpreter experiment

This historical experiment specifies a restricted interpreter defined in Lean. The project’s verification target is CompCert Clight. The two models have separate startup, allocator and cost rules. [Current Clight milestone](clight.md)

This complete program uses the hosted C argument count `n` as an allocation size. On success it writes `n % 127` to the first byte, reads it back into an `int`, frees the block and returns the value. A specification covers every admissible input and every allocator reply. [Program and proofs](../Examples/ScopedAllocation.lean)

| Condition | Return value of `main` | Modeled steps | Peak live payload bytes | Live bytes at return |
|---|---:|---:|---:|---:|
| `n = 0` | 0 | 2 | 0 | 0 |
| `n > 0` and allocation fails | 127 | 4 | 0 | 0 |
| `n > 0` and allocation succeeds | `n % 127` | 8 | `n` | 0 |

## Check and generate

From the repository root, the first command checks the Lean proof. The second prints the certified C source to standard output.

```bash
lake build Examples.ScopedAllocation
lake -q exe emitScopedAllocation
```

To save the artifact, redirect the second command's standard output to a C file. These targets have no dependency on the test suites. The original `emitProgram` remains the prototype interface for program structure and cost obligations. This example uses `emitCertifiedMain`, whose result pairs the generated string with a proof of the supplied behavioral and resource specification. [Emission interfaces](../LeanC/Emit.lean)

## What the kernel checks

1. **Types and literals.** The scope declares `x0` (argument count) as signed I32 and `x1` (argument vector) as a pointer to a pointer to char. Constructing its reference requires the exact declaration at slot zero. Reading it requires an initialized in-range binding. The literal 127 fits I32, and the generated preprocessor guard checks the target’s integer range, byte width and capacity to represent the requested size. [Variable references](../LeanC/Variables.lean) · [Scoped evaluation](../LeanC/Verification.lean)
2. **Expressions.** For every `0 ≤ n ≤ INT_MAX`, the bound variable evaluates to `n`, and the remainder expression evaluates to `n % 127`. On the positive branch its byte conversion is exact. [Source derivations](../Examples/ScopedAllocation.lean)
3. **Dynamic allocation.** The typed request uses that same input count. A successful handle resolves to its precise extent in the Lean heap. The theorem `certified_execution` relates that extent to the peak in the emitted program. Target semantics require a positive live object for the store and an initialized byte for the load. The failure path returns before either access. [Allocation contract](allocation_contract.md) · [C subset semantics](../LeanC/C99.lean)
4. **Complexity.** `resource_bounds` gives a pointwise bound of eight instructions and `n` live payload bytes. `time_O1` and `peak_linear` express the corresponding growth bounds using the project's `BigO`. One step counts one decoded instruction, including a guard with its immediate return. The measure excludes startup, allocator internals, stack, and allocator metadata. The execution theorem applies at every representable input size. [Resource theorems](../Examples/ScopedAllocation.lean)
5. **Whole program.** The decoder consumes the complete string, including the header guard, `main` signature, declarations, every statement and end of input. It checks declaration order even after an unconditional return. The kernel reduces the decoder on the emitted string. A separate theorem proves that the resulting instructions execute with the specified observations for all inputs and replies. The emitted file is the string in this certificate. [Decoder and execution rules](../LeanC/C99.lean) · [Certified entry point](../Examples/ScopedAllocation.lean)

## Where the proof ends

The theorem uses the repository’s published semantics for this restricted C99 source language. Its target is a hosted C99 implementation with eight-bit bytes, the stated signed-int range and `SIZE_MAX ≥ INT_MAX`. It assumes conforming headers, normal hosted startup, and the usual `malloc`/`free` contract. The observable result is the value returned by `main`. The model treats the allocator reply as an input and the freshly allocated byte as uninitialized. A theorem relating this small semantics to an independent full-C semantics or to machine code is future work. [C99 §§5.1.2.2, 6.3.1.3, 6.5.5 and 7.20.3](https://landley.net/c99-tc3.html)

Lean proofs supply the evidence for generation. Compiling or running the resulting file on a particular host is a separate integration check for the toolchain and environment. The other expression families and general programs have their own outstanding proof obligations. [Expression inventory](expression_hardening.md) · [Full roadmap](roadmap.md)
