# Can LeanC change backends and keep the same algorithm proof?

Audit of [8011edc](https://github.com/mkatkov/lean_c/commit/8011edc82a23980f473cd743bba6741774ff481a) on 23 December 2026. The test case is a library client that calls `memchr` once and reads the matching byte if present. A hypothetical verified Rust implementation is a test of the architecture. The current [ISO C delivery requirements](ideas.md#construction-comes-before-code-generation) still apply to the C path.

**The first obstacle is in the source representation.** LeanC already checks significant parts of the algorithm, contracts and costs without CompCert. It cannot yet store a function that takes ordinary parameters and contains a recorded call. A second backend would inherit that restriction. Prioritize reusable source binding and function construction before writing more backend cases.

## What the audit proves

[The new Lean test](../Tests/TestBackendBoundary.lean) imports only `LeanC.Contracts`. It proves three results using the existing constructors.

1. For every `f`, `f.Executable → f.calls = [] ∨ f.parameters = []`. [The parameterized forms](../LeanC/Func.lean#L743) store call-free bodies. The forms that can record calls have no formal parameters. Both built-in traversals have call-free probes. The result concerns LeanC's recorded calls, including nested occurrences, and says nothing about an arbitrary function written in C.
2. Consequently, any entry of a [checked program](../LeanC/Program.lean#L272) with the search parameter list has no recorded calls. The [linked caller experiment](../Tests/TestSearchCaller.lean#L125) proves a real statement in a linked environment. It cannot be installed as a parameterized function preserving that call edge. Inlining the search would change the reuse and accounting question.
3. Renaming the consumer slot, even across scopes, preserves [the guarded read's source runs](../LeanC/Contract/SearchRead.lean#L60). The relation supplies the actual abstract search result directly. This useful independence lets a backend choose a location. It also means equality of runs alone cannot prove that two generated instructions use the same saved value. [The Clight proof](../Tests/TestSearchLowering.lean#L46) currently establishes that connection for this pair by passing the same register to both parts. The lemma gives no permission to read a stale slot and makes no claim about slot-sensitive resource prices.

The first two proofs characterize a current limitation. Replace them with a positive stored-caller test when the restriction is removed. Keep the third as an abstraction test.

## Where the dependencies are

I traced imports across all 295 library modules and checked the selected roots below against Lean's loaded module lists. The 108 modules outside the CompCert dependency closure load together with only the project's compiled library and Lean's toolchain on the search path. These include all 16 local `LeanC.Clight` modules and two pure modules under `LeanC.Native`, [CompositeOrder](../LeanC/Native/CompositeOrder.lean) and [FieldPath](../LeanC/Native/FieldPath.lean). The other 187 modules reach CompCert through the native implementation or printer. Module counts indicate dependencies, not an estimate of how much work a port would take.

| Import root | LeanC modules | Of which LeanC.Clight | Of which LeanC.Native | CompCert4Lean modules |
|---|---:|---:|---:|---:|
| `LeanC.Contract.Sequence` | 27 | 0 | 0 | 0 |
| `LeanC.Program` | 57 | 12 | 0 | 0 |
| `LeanC.Contracts` | 97 | 15 | 2 | 0 |
| `LeanC.Contract.SearchRead` | 66 | 12 | 0 | 0 |
| `Tests.TestProviderBehavior` | 71 | 15 | 2 | 0 |
| `Tests.TestProviderDelivery` | 222 | 16 | 142 | 55 |
| `Tests.TestSearchBudget` | 229 | 16 | 144 | 55 |
| `Tests.TestSearchCaller` | 230 | 16 | 145 | 55 |

The [scalar provider tests](../Tests/TestProviderBehavior.lean) already separate behavior from [delivery](../Tests/TestProviderDelivery.lean). The concrete search budget does not. [TestSearchBudget](../Tests/TestSearchBudget.lean) imports `TestLibcPrice`, which imports `TestLibcRegister`, which imports `LeanC.Native.IntegerPair` and other Clight proofs. The abstract [source rule](../LeanC/Contract/SearchRead.lean) loads independently. Move the declarations, source bindings, prices and client construction out of these mixed test modules. Make target tests import that exact client. The existing [import guard](../Tests/TestUnifiedContract.lean#L7) provides a regression pattern.

### What would survive a second implementation?

| Area | Reusable evidence | Boundary to repair or preserve |
|---|---|---|
| Behavior and complexity | [Runs, six clauses and extensions](../LeanC/Contract.lean), [refinement](../LeanC/Contract/Refinement.lean), [expression charges](../LeanC/ExprResource.lean), [resource paths](../LeanC/ExprUsage.lean) | Keep these at construction. Preserve input sizes, chosen paths and the model used for each bound. |
| Primitive operations | [Typed expressions](../LeanC/Expr.lean#L65), [checked arithmetic](../LeanC/Verification.lean), [heap generations and contents](../LeanC/HeapSource.lean) | State the shared source semantics explicitly. `CExpr` alone is typed syntax. Its definedness proofs are distributed among families. |
| Machine assumptions | [Integer ranges](../LeanC/Clight/IntegerModel.lean), [NaN policy](../LeanC/Clight/ScalarModel.lean#L173), [heap size limit](../LeanC/HeapSource.lean#L33) | The scalar body [selects x86-64](../LeanC/Func.lean#L192). The heap caps sizes at 2^64−1. Keep a named profile or explicit compatibility premises. Changing semantics can invalidate existing proofs even if every import is clean. |
| Higher-order construction | [Bounded scan](../LeanC/Contract/BoundedScan.lean) abstracts over the probe, state and invariant. [SequentialProcess.fold](../LeanC/Processes.lean#L21) shares operations between interpretations. | [Traversal](../LeanC/Traversal.lean#L11) chooses between search and comparison at registration. [Run composition](../LeanC/Contract/Join.lean#L9) specializes to integer results and ordered writes. Neither supplies a general typed binder for a returned pointer. |
| Modules and substitution | [Typed imports](../LeanC/Contract/Imports.lean), [behavioral substitution](../LeanC/Contract/Substitution.lean), [lookup preservation](../LeanC/Library.lean#L134) | Calls reference slots. Appending a library checks absolute references. [Counted publication](../LeanC/Contract/Counted.lean#L82) still demands an exact traversal constructor. Preserve exact binding while letting callers depend on a typed contract. |
| Target implementation | [Branch execution](../LeanC/Native/BranchResources.lean), [call and return](../LeanC/Native/CallResources.lean), [heap realization](../LeanC/Native/HeapCoverage.lean), [verified printing](../LeanC/Printer/Closed.lean) | These are implementation proofs. [Registry lowering](../LeanC/Native/StaticConstruction.lean#L1762) currently returns a disjunction by body family. Each supported backend needs its own evidence for implementing the same admitted operations. |

## Proposed layering

**1. Higher-order programming in Lean.** A library author supplies a verified probe, a bound and a continuation. A client can compose a search with either a presence test or a guarded read. The client proves that its continuation accepts the returned value in the resulting state. Reuse a named function through its published contract and retain one call per use. A builder runs during construction. Its runtime inputs remain typed values in the generated program. Runtime closures and indirect calls would require additional semantics.

**2. A small typed representation in LeanC.** Build on `CExpr`, `CVarRef`, the existing prepared operations, `CFunc` and the source resource rules. The missing operation is a typed local binding with a scope that distinguishes imported functions, parameters and live locals. For example, the following is a design sketch.

```text
bind (call search buffer needle count) fun saved =>
  ifNull saved (return 0) (fun hit => return (promote (readByte hit)))
```

The continuation receives a reference to the saved result. It builds a finite body once. The hit branch needs evidence of an initialized byte in the current live generation. A non-null pointer by itself is insufficient. Track effects between binding and use, including release or overwrite. Derive the full call inventory, source behavior and charges from the same body. Check each operand, the combined context, every requested extension and callee coverage. Charge a newly reserved local for its lifetime. The [existing four-cell example](../Tests/TestSearchBudget.lean) assumes a caller-supplied register, so its bound cannot simply be copied into a stored function.

**3. Backend implementation and output.** A backend declares its supported source fragment and model. For every admitted body in that fragment it supplies code, a relation between source and target states and values, and proofs of input realization, progress, termination and preservation for every matching execution. The source body fixes the meaning of the relation. [Relabeling a certificate](../Tests/TestAuditConstruction.lean) shows why a freely chosen origin predicate is too weak. Preserve the required observations of writes, history and results. For extensions comparing multiple runs, prove transfer for the resulting run set or check the extension directly.

The Clight implementation can realize the saved value in a temporary. A hypothetical Rust implementation might use an optional bounded index paired with a live slice inside the function. It would still have to preserve allocation identity and any observable pointer behavior at the interface. Two different allocations with [identical contents](../Tests/TestArgumentBinding.lean) are a discriminating test. A theorem about the target language alone cannot establish that this translation is correct.

Retain the same LeanC work and scratch functions for an unchanged source construction. Require a separate theorem for backend cost claims. For example, [PreciseTime](../LeanC/Contract/Precision.lean) uses the entry and return accounting of the [Clight implementation](../LeanC/Native/Precision.lean). A different implementation must prove the requested measurement under the stated model or decline delivery with that requirement. The existing C printer continues to consume only the delivered Clight program.

## Next experiment and acceptance criteria

1. **Separate the client.** Load the exact counted declarations, caller, contract and `CostSpec` values with CompCert hidden. A library user supplies no temporary identifiers or target execution premises.
2. **Test the general rule first.** Store a parameterized scalar caller that invokes a verified provider once and consumes the result twice. Check one recorded call and one dispatch. Writing two calls explicitly must charge twice. Substitute equal-cost providers and retain the [wrong-result rejection](../Tests/TestProviderBehavior.lean).
3. **Exercise the same binding with a pointer.** Store the guarded search caller, then change only the continuation. Reuse the binding and lowering rules. Reject stale generations and an undersized combined budget. Preserve the zero-byte hit and empty miss distinction. Recheck activation costs including the return.
4. **Check independence.** Interpret those same admitted operations in a small independent Lean evaluator and prove agreement on the selected fragment. Check the Clight implementation against the same observations. If changing a client requires another target-specific proof, identify the missing primitive or premise before adding further library cases.

The evaluation test exercises the separation. It does not establish a Rust backend or portable C delivery for the full caller.

## Reproduction

After `lake build`, the first two checks should succeed. The last command demonstrates the current dependency of the concrete budget test and should report an unavailable `CompCert4Lean` module. This checks loading of built modules. The current Lake project still declares the CompCert dependency.

```sh
lake build +Tests.TestBackendBoundary
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestBackendBoundary.lean
printf 'import Tests.TestSearchBudget\n' | LEAN_PATH="$PWD/.lake/build/lib/lean" lean --stdin
```

To inspect a row of the table, change the second import below.

```sh
lake env lean --stdin <<'LEAN'
import Lean.Elab.Command
import Tests.TestSearchBudget
open Lean in
run_cmd do
  let names := (← getEnv).header.moduleNames
  for n in [`LeanC, `LeanC.Clight, `LeanC.Native, `CompCert4Lean] do
    logInfo m!"{n} {(names.filter (n.isPrefixOf ·)).size}"
LEAN
```
