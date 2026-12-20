# LeanC removal and migration record

The cleanup removed ten Lean modules and two duplicate build logs from revision `c7ed339`. [The inventory](program_as_proof_audit.md#file-inventory) now covers 317 files, including [292 Lean modules](lean_review.html). The supported output ends at the delivered Clight program and its proof. [Printing C and recovering that program](clight.md#output-after-clight) remains open.

## Removed output paths

| Former modules | Reason and preserved evidence |
|---|---|
| `LeanC.Printer`, `LeanC.Emit` | The output traversed LeanC again. A wrapper discarded the proved result 3 and returned 0. A single C argument list lost the [order of two writes](program_as_proof_audit.md#which-order-does-the-printer-preserve). Start future printing from [entry-specific Clight delivery](program_as_proof_audit.md#which-proof-can-the-printer-use). |
| `LeanC.C99`, `Examples.ScopedAllocation`, `Examples.EmitScopedAllocation` | The decoder and interpreter certified a separate language. The [historical experiment](scoped_allocation.md) records the zero-count, refusal, success and release cases, including the exact instruction and payload bounds. Lake no longer defines `emitScopedAllocation`. |
| `LeanC.Prod` | The unused producer declared a proposition without evidence connecting it to the produced data. There is no replacement stream API. |

A future printer test must check the returned value and the effects of the recovered program. Preserve exact widths and signedness, casts, escaped bytes, and saved arguments. The old decoder also rejected trailing text and declarations out of order, including after a return. A successful allocation followed by a load before initialization failed its execution contract. The [combined Clight allocation theorem](rocq_lessons.md#the-combined-claim-to-recover-in-lean) remains open.

## Import and proof migration

| Removed module | Downstream change |
|---|---|
| `LeanC.Memory` | Import [LeanC.Arrays](../LeanC/Arrays.lean) for static blocks or [LeanC.Allocation](../LeanC/Allocation.lean) for dynamic storage. |
| `LeanC.Native.ControlUsage` | Import [LeanC.ControlUsage](../LeanC/ControlUsage.lean) for source costs and [LeanC.Native.Control](../LeanC/Native/Control.lean) for target control as needed. |
| `LeanC.Native.StaticSource` | Import [LeanC.StaticSource](../LeanC/StaticSource.lean) directly, as [StaticCertificate](../LeanC/Native/StaticCertificate.lean) does. |
| `LeanC.Values` | The old unsigned marker reduced to `True`. `TypedValue.mk` required no evidence of its conversion predicate. Use [IntegerTerm.Evaluates.range](../LeanC/Clight/Integer.lean#L198) for an evaluated integer and the actual conversion law for a cast. There is no general replacement for an arbitrary predicate. |

The [source registry](../LeanC/Program.lean) and all [native proofs](program_as_proof_audit.md#why-are-there-162-files-in-leancnative) remain. [`allocationByte_evaluates`](../LeanC/Clight.lean#L276) still proves the remainder result for nonnegative signed counts independently of the deleted interpreter. The field and literal fixtures still exercise source codecs. The [call specializations](program_as_proof_audit.md#what-the-call-specializations-actually-repeat) need a common proof of the relevant effects before consolidation.

## Preserved tests

- [TestProgram](../Tests/TestProgram.lean) replaces `TestEmit`. It proves the result 3, one unit of work for the addition, two with the return, zero scratch cells, empty direct and nested call lists, program admission and rejection of a zero-work budget. The [runner](../test.lean) imports it for elaboration.
- [TestLiteralsExpr](../Tests/TestLiteralsExpr.lean) checks U32 result bounds, widening 1, converting −1 to signed I64, U32 and binary32, embedded bytes and the table result 30. A computed subscript still contributes work, memory, calls and nested calls. Field and layout proofs, invalid terms and the pool check remain.
- [TestAllocation](../Tests/TestAllocation.lean) checks negating −1, quotient −3 and remainder 1 for `7 / −2`, selector 1 and count 4 using signed source evaluation.

These tests establish source facts. The former string comparisons, local C99 decoder tests and host compilation checks were retired with the implementations they exercised.

## Verification

The clean local Lake build passed with the pinned dependency. All five runtime suites passed. All 2,901 assumption reports from the [Clight probe](../Clight/CompCert4LeanProbe.lean) matched the pre-cleanup output byte for byte. The five Lean blocks in the [audit](program_as_proof_audit.md) also elaborated independently. These checks cover this repository. Downstream imports outside the checkout were not tested.

```bash
lake build
lake exe test
lake env lean Clight/CompCert4LeanProbe.lean
```
