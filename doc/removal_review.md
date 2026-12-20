# LeanC removal review

**Proposed list only.** No deletion, import change or test change is part of this review. The ten candidates below come from the 302 Lean files in the working tree following the separate Rocq retirement. The [architecture audit](program_as_proof_audit.md#architecture-audit-of-all-lean-modules) covers the full tree. The [searchable inventory](lean_review.html) gives each file’s role and recommendation.

**First review.** The six modules in the first table implement or illustrate routes that bypass the verified Clight program. Review the four independent cleanup candidates separately. The project still needs a C printer whose input is the delivered Clight AST and whose output satisfies the [front-end recovery theorem](clight.md#output-after-clight).

## Six obsolete output modules

| File | Why it exists and why it can go | Work to preserve or redirect |
|---|---|---|
| [LeanC/C99.lean](../LeanC/C99.lean#L96) | Commit `3508a73` introduced a decoder and interpreter for one hosted allocation example. [`Meets`](../LeanC/C99.lean#L189) relates the emitted text to `run` on its own statement language. No Clight program is recovered. | Keep the idea of consuming all bytes, including rejection of trailing text. Preserve the input and allocator cases in the [historical record](scoped_allocation.md). The old instruction counts apply only to this interpreter. |
| [LeanC/Emit.lean](../LeanC/Emit.lean#L23) | Two paths bypass Clight. `emitProgram` makes void functions, discards their results and returns zero from `main`. [`emitCertifiedMain`](../LeanC/Emit.lean#L56) proves a property in the hosted interpreter. Neither takes a delivered Clight tree. | Remove both paths together with their consumers. Keep the admission and failed-budget tests. Retain a regression for a nonzero entry result. |
| [LeanC/Printer.lean](../LeanC/Printer.lean#L93) | `emitExpr` independently traverses LeanC, selects operators and renders calls directly. A C argument list does not encode the saved-operand schedule chosen during lowering. [`Printable`](../LeanC/Printer.lean#L117) is an alias for a source body classification. | Preserve cases for exact-width literals, casts, escaping, saved operands and return values. A future Clight printer may reuse individual formatting ideas after proving their behavior. |
| [Examples/ScopedAllocation.lean](../Examples/ScopedAllocation.lean#L123) | Proves the old interpreter’s result, step count, peak live payload and release for a specific rendered unit. It is the only example using the hosted execution certificate. | Preserve count zero, denied allocation, granted allocation, `n % 127` and release as specification cases. A combined Clight allocation proof remains [open](rocq_lessons.md#the-combined-claim-to-recover-in-lean). |
| [Examples/EmitScopedAllocation.lean](../Examples/EmitScopedAllocation.lean#L4) | Its sole job is to print the preceding example’s string. | Remove the [`emitScopedAllocation` executable target](../lakefile.toml#L26) and mark the [reproduction commands](scoped_allocation.md#check-and-generate) as historical. |
| [LeanC/Prod.lean](../LeanC/Prod.lean#L10) | Unused stream producer sketch and unrelated capacity example. `correctness_proof` supplies a proposition without evidence that `prod` satisfies it. No repository module imports this file. | No local consumer to migrate. Check any external users of the class or the unnamespaced capacity declarations. |

**Why all three imports appear in the prototype.** [`LeanC.Emit`](../LeanC/Emit.lean#L1) imports `Printer` for source rendering, `Program` for the registry and `C99` for the hosted language. Removing the prototype eliminates its need for those imports. The registry has independent users. In particular, [`ClosedExpressions`](../LeanC/Program.lean#L998) selects a signed entry and proves source obligations used by [`deliver`](../LeanC/Native/StaticConstruction.lean#L2228). **Keep `LeanC/Program.lean`.** Removing it would break source admission and Clight delivery. Seven files import it directly and 67 other modules reach it transitively, including the direct importers.

## Four independent cleanup candidates

These files do not implement a competing lowering. Their local use can be removed with small, explicit changes. Public import compatibility and any external users remain separate review questions.

| File | Reason to consider removal | Prerequisite |
|---|---|---|
| [LeanC/Memory.lean](../LeanC/Memory.lean) | Re-exports `LeanC.Arrays` and has no declarations or local importers. | Direct clients can import [Arrays](../LeanC/Arrays.lean) or [Allocation](../LeanC/Allocation.lean). |
| [LeanC/Native/ControlUsage.lean](../LeanC/Native/ControlUsage.lean) | Compatibility import only, with no local importers. | Keep [source usage](../LeanC/ControlUsage.lean) and [target control](../LeanC/Native/Control.lean). |
| [LeanC/Native/StaticSource.lean](../LeanC/Native/StaticSource.lean) | Re-exports the target-independent static source module and introduces no declarations. | Change its one direct importer, [StaticCertificate](../LeanC/Native/StaticCertificate.lean#L1), to import [LeanC.StaticSource](../LeanC/StaticSource.lean) directly. |
| [LeanC/Values.lean](../LeanC/Values.lean#L11) | The unsigned marker reduces to `True`. [`TypedValue.mk`](../LeanC/Values.lean#L29) accepts even an always-false conversion predicate. Neither supplies evidence for the Clight reduction. | Remove the imports from [Arrays](../LeanC/Arrays.lean#L4) and [Ops](../LeanC/Ops.lean#L3). Replace the [instance-only example](../LeanC/Expr.lean#L143) with a numerical range check using the actual integer semantics. Update the [raw-interface counterexample](program_as_proof_audit.md#small-checks-on-the-raw-interface) and the declaration inventory. |

## Mixed files to keep

| File | Retire only this part | Keep |
|---|---|---|
| [Tests/TestEmit.lean](../Tests/TestEmit.lean) | Hosted decoder examples, `demoC`, raw string assembly and host execution of the prototype. Retire the filename after moving the source tests if desired. | [`demoReady`](../Tests/TestEmit.lean#L50), [`demoProof`](../Tests/TestEmit.lean#L74), the empty call checks and [`no_zero_work_output`](../Tests/TestEmit.lean#L97) in a source program test. Preserve the expected conversion results as regression data for the future printer. |
| [Tests/TestLiteralsExpr.lean](../Tests/TestLiteralsExpr.lean) | The printer import, rendering equalities, `mapStepStmt` and string comparisons. The [computed-index check](../Tests/TestLiteralsExpr.lean#L600) mixes these with four useful assertions. | Literal bounds, source evaluation, calls, layouts, initialized fields, pool size, index costs, nested calls and rejected terms. |
| [test.lean](../test.lean#L11) | The old suite import and [runner entry](../test.lean#L31) after migrating its tests. | Keep the replacement suite in the build so the positive and negative program checks still elaborate. |
| [lakefile.toml](../lakefile.toml) | Only the obsolete standalone C99 executable. | The default Lean libraries, examples, tests and pinned CompCert4Lean dependency. |
| [LeanC/Clight.lean](../LeanC/Clight.lean#L272) | Reassess `allocationByte` and `allocationByte_evaluates` after their hosted example retires. Audit text codecs against remaining tests before pruning them. | Signed arithmetic, reification and source evaluation feed [native certification](../LeanC/Native/Certificate.lean#L36). The other [source model files](program_as_proof_audit.md#arithmetic-and-object-models) also have native consumers. |

Keep [FieldPath](../LeanC/Native/FieldPath.lean) and [CompositeOrder](../LeanC/Native/CompositeOrder.lean). They provide source layout evidence despite their directory name. Keep [ScalarDomain](../LeanC/Native/ScalarDomain.lean#L115) and [FieldLifetime](../LeanC/Native/FieldLifetime.lean#L89). Their standalone theorems matter even without another definition calling them. Keep the [specialized calls](program_as_proof_audit.md#what-the-call-specializations-actually-repeat) until a common proof recovers their actual effects, linkage, storage and cost guarantees.

## Evidence for the deletion review

The current build and tests passed with all ten candidates present. In a separate scratch directory I omitted all ten files, redirected the static import, removed the unsigned marker example and the two imports of `Values`, and separated the source checks from the legacy output tests. The scratch Lean search path contained only the scratch tree, the pinned CompCert4Lean build and the Lean toolchain. It excluded the original project’s compiled modules.

**All 292 remaining modules elaborated from source in the isolated trial.** The output of all 2,901 assumption checks matched the original probe byte for byte. The five remaining runtime suites passed. The reduced `TestEmit` module was checked separately for its source proofs, including rejection of the zero-work program. The trial used Lean directly and did not run the removed C99 or host-compiler checks. This establishes local feasibility with those edits. A clean Lake build after updating the executable target and any external compatibility review remain future checks.

For a later removal, first move the source tests, then remove the hosted example, its build target and the two direct rendering paths together. Review the four cleanup candidates independently. Rebuild from clean outputs, run the test executable and the [assumption probe](../Clight/CompCert4LeanProbe.lean), and refresh the active links and [declaration index](lean_review.html). Preserve historical results with their original semantics. Removing an old experiment does not establish the replacement theorem.
