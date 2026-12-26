# LeanC

LeanC is a research project in Lean 4. Its goal is to let an author construct a program, prove what it does and how its resource use grows with the input, and deliver portable ISO C from the same construction.

**Start with the [memory library and its client](doc/roadmap.md#five-byte-operations-and-a-record-consumer).** Five verified byte operations and a separately verified record consumer are available as [C11 source](Examples/MemoryLibrary.c). A Lean proof reads the emitted file back into the same verified Clight program under a [specified front end](doc/clight.md#six-function-library-image).

## What the client does

The library implements byte-slice versions of `memcmp`, `memchr`, `memset`, `memcpy` and `memmove`. The client finds the first delimiter, moves the remaining bytes to the front and clears the vacated tail. It returns the new length. A miss leaves the buffer unchanged.

For example, consuming through `7` in `[7, 3, 3]` leaves `[3, 3, 0]` and returns `2`. What if another function writes to the buffer while producing the pointer the client will use?

| Calls in order, starting with `[7, 3, 3]` | Final bytes | Returned length |
|---|---|---:|
| Consume through 7 | `[3, 3, 0]` | 2 |
| Fill with 3, then consume through 7 | `[3, 3, 3]` | 3 |
| Fill with 3, then consume through 3 | `[3, 3, 0]` | 2 |

The [composed caller](Examples/WriterArgument.lean) binds the writer’s returned pointer to the next call, saves the original delimiter and count, and proves that the slice is live after the write. The [source tests](Tests/TestWriterArgument.lean) reject both answers that would result from reading the old bytes. The [linked Clight proof](Tests/TestNativeWriterArgument.lean) establishes both outcomes for the new caller. This extra caller is outside the six-function C file.

## How the proofs fit together

1. **Construct in LeanC.** A [contract](doc/function_contracts.md) states preconditions, results, permitted writes, history, time and memory. Constructors derive resource bounds from the operations and calls. The context can [require additional resources](doc/complexity_extensibility.md) before it admits the program.
2. **Compose through contracts.** The [registry](LeanC/Contract/ProcedureRegistry.lean) checks the actual providers. A continuation must establish its arguments in the state left by the preceding call. [Examples](doc/function_contracts.md#composing-callable-procedures) pass a returned length, compute a different scalar or use a returned destination pointer.
3. **Prove the implementation.** The current backend proves the behavior and separate execution bounds of [CompCert4Lean Clight](doc/clight.md) on x86-64 Linux. The [Lean printer](LeanC/Printer/Library.lean) takes executable content from the delivered Clight program.

The memory proofs cover fitting slices of live, nonvolatile byte allocations. Reads require initialized bytes and `memcpy` requires disjoint ranges. The C proof assumes the specified C11 LP64 environment with eight-bit bytes, 32-bit `int` and ASCII-compatible UTF-8. It does not establish correctness of an arbitrary C compiler or hardware timing.

## Testing and examples

With [Elan](https://github.com/leanprover/elan) installed, run these commands from the repository root. The project pins Lean 4.37.0-rc2 and CompCert4Lean at `7bf26a4`.

```sh
lake build
lake exe test
lake env lean Clight/CompCert4LeanProbe.lean
```

The build checks the Lean proofs, including the [C snapshot](Tests/TestPrinterMemorySnapshot.lean). The [runtime suites](test.lean) exercise executable checks. To regenerate the C file and compare calls against the host library, follow the [reproduction instructions](doc/clight.md#six-function-library-image).

## Project guide

- [Intent and constructor checklist](doc/ideas.md) · [Roadmap and open questions](doc/roadmap.md)
- [Verified examples by topic](doc/verified_examples.md) · [Expression coverage](doc/expression_hardening.md) · [Allocation contracts](doc/allocation_contract.md)
- [Module guide](doc/modules.md) · [Structural audit](doc/structural_integrity.md) · [Program and lowering audit](doc/program_as_proof_audit.md)
