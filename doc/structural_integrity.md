# Structural integrity audit of LeanC verification

The audit began at `4257853`. The regression proofs below keep the original counterexamples and test the repaired rules. The central question is whether a construction proof identifies the computation, input size and resources used at delivery.

| Obligation | Result of the repair |
|---|---|
| Source identity | Prepared delivery fixes the source evaluation and the exact assignment. A generic execution certificate still states only its supplied relation. |
| Input size | For saved variables, the invocation checks live slice identity, count, standard caps and additional price together. General nested size substitution remains open. |
| Function contracts | Both byte traversals are executable definitions. Checked lookup recovers their bodies and size-dependent prices. Scalar, table and counted publications support behavioral refinement. |
| Device quantities | Checked programs retain their module pools. Direct scalar returns support optional transition and frame limits. Allocation histories determine peak and retained bytes. |
| Complexity | The measured resource selects supported axes. Quantitative insertion proofs cover the declared edges. |

## 1. Construction and delivery

[The counterexample](../Tests/TestAuditConstruction.lean) takes the verified code for `0 && (1 / 0)`, keeps its target assumptions, observations and execution proof, and chooses `True` as the origin relation for `1 / 0`. The low-level [execution record](../LeanC/Native/CertifiedExpression.lean) and `Covered.deliver` still permit this weak claim. They are useful for composition under explicit hypotheses.

[Control.delivery_iff](../LeanC/Native/Coverage.lean) requires a prepared tree for the indexed source, its evaluation on an inhabited domain and its actual emitted assignment. The relabeled division fails for every candidate statement. The guarded expression passes. Substituting a literal zero for the stored guarded assignment also fails, even though it has the expected result. `CFunc.Body.Implements` now retains delivery at the bounds of the specific prepared assignment in all three expression families.

[The activation rule](../LeanC/Contract/Activation.lean) lifts a body contract through a return. The behavior and semantic extensions stay fixed. It derives work, live parameter cells and additional charges from the same admission. [The two libc tests](../Tests/TestLibcActivation.lean) specialize it at the actual lookup slots, including the saved comparison result. The body proofs and interpretation of the result still come from the source family.

### Executable registration

[The registration test](../Tests/TestBindingBoundary.lean) recovers scalar and pointer callers with formal parameters and one recorded call. [Repeated search](../Tests/TestRegisteredComposition.lean) now preserves two occurrences at different sizes in the same definition. [The inventory theorem](../Tests/TestBackendBoundary.lean) now checks each slot. [The mixed client](../Tests/TestEffectfulComposition.lean) rejects substitution or underpricing of the writer even when the search provider is correct. [The bounded traversal](../LeanC/Traversal.lean) and [its stored clients](../Tests/TestRegisteredSearch.lean) have input-dependent prices. [The restricted theorem](../Tests/TestLibcBody.lean) now proves constant bounds only for non-traversal definitions fitting the traversals' four-unit empty-input work cap. The two search clients exceed that cap even at zero. The argument identifying the traversals from their work functions therefore still holds in this fragment.

[Provider substitution](../Tests/TestWriterSelection.lean) now separates choosing an implementation from preserving a bound slot. Forwarding and storing a constant can agree on a restricted domain. The same source cost can hide a wrong value, and a model charging conversions distinguishes two correct bodies. [The lowering induction](../LeanC/Native/Continuation.lean) uses execution guarantees for both imports. The source registry still restricts the implementation families it can publish.

The [post-registration audit](../Tests/TestAuditExecutable.lean) separates four claims.

| Claim | Evidence and remaining obligation |
|---|---|
| A registry price verifies a call. | `lookup_alone` changes the declared work to zero. Slot lookup returns the same price. Call resolution rejects the change. Keep exact lookup and agreement with the site. |
| A price at one size applies to the next use. | `wrong_size` proves that coverage at zero fails at one and fails the all-size check. The checked call rejects the zero quote for a count of one. A caller must retain the argument evaluation. |
| Matching bounds identify a provider's behavior. | `substitution` recovers the traversal and both proofs in any checked registry with the matching declaration. This uses the empty-input cap and the different work functions at length one. A new provider with the same profile would invalidate that argument. [Stale scalar links](../Tests/TestLibraryLink.lean) already demonstrate why exact binding matters. |
| Registered bodies imply a linked program. | `export_boundary` still excludes the joint registry from `ScalarRegistry`. [The shared linker](../LeanC/Native/StaticConstruction.lean) now accepts `LibraryRegistry` for supported functions without data globals. [A mixed image](../Tests/TestSearchFunction.lean) contains comparison, search and a registered caller. Hosted startup and data-global linking remain separate obligations. |

**Structural limit.** The closed traversal family contains search and comparison. A new probe still requires a source interpretation and an implementation proof. The source and target use the same operation index and the same visit semantics. The core function projections still enumerate the body families separately. An unrestricted constructor accepting a price and a proposition would lose the connection to the source. The measured return of zero passes every comparison price check and fails on bytes 7 and 3. Keep this rejection test when changing the interface.

### Equal costs and different behavior

[The same-slot regression](../Tests/TestProviderCaller.lean) establishes equality of the typed call syntax across the two provider registries. Both definitions satisfy the same signature and numerical limits. Only one meets the requirement to return the first argument for every pair. Both meet a weaker promise allowing either byte. The [delivery theorem](../Tests/TestProviderDelivery.lean) distinguishes their actual linked exits on `(1,2)`.

[Contract refinement](function_contracts.md#substitution-by-behavior) preserves the context's checks. Requested extensions must hold on the caller's selected runs. [Counted publications](../LeanC/Contract/Counted.lean) recover behavior through the operation and slice evidence. [Invocation admission](function_contracts.md#which-buffer-did-the-caller-pass) selects each saved variable from the original typed call. The [substitution tests](../Tests/TestArgumentBinding.lean) reject a different allocation with identical bytes, an offset change, a changed needle, exchanged comparison operands and reuse of a freed generation. Overlap and a zero-length slice one past the end pass. The [Clight check](../Tests/TestArgumentLowering.lean) uses one matching temporary environment. The caller still supplies the heap and initialized contents.

## 2. Calls, sizes and composition

[Independent checks](../Tests/TestAuditComposition.lean) can accept a length-one count witness, a one-load activation and a work cap evaluated at zero. [SizedCall.Checked](../LeanC/Contract/SizedCall.lean) selects the U64 operand from the actual invocation. Its value determines the size of the standard work, scratch and additional charge. The same example now requires exactly size one, at least 18 work units, four cells and two load and dispatch units. No proposed size can make eight work units sufficient.

[The register proofs](../Tests/TestLibcRegisterCount.lean) recover the count from the temporary environment consumed by each call. [The two-call test](../Tests/TestLibcSequence.lean) carries the check through the assignment that changes the count from `n` to `n + 1`. The rule requires an isolated invocation. The scan repricing theorem uses a call-free probe. Other operands, lookup and the meaning of the callee still need their family proofs. General calls need the size after evaluation and conversion of their arguments, including calls inside operands.

## 3. Resource composition and device limits

[StepCost and CellCost](../LeanC/Context.lean) are resource instances. [CExpr.standard](../LeanC/ExprResource.lean) proves that the generic traversal and dedicated expression formulas agree for every expression and size. Keep that regression if the implementation is consolidated.

[ProgramMeetsSpec.layout](../LeanC/Program.lean) requires the ordered flat pool to equal the concatenated module pools. Library composition preserves the equation. The numerical device query rejects mismatched cell totals even on unchecked programs. Only the full proof checks ordered entries. [Removing the pool](../Tests/TestAuditDevice.lean) from the three-cell U16 example now fails both tests. The intact example passes the arithmetic screen at three cells. Splitting the three cells into two entries passes that same screen and fails the full layout proof. Its six data bytes are a different measurement. The screen still takes a supplied stack allowance and gives no hardware guarantee.

**Release and reuse.** A [fixed charge for release](../Tests/TestAuditComposition.lean) cannot recognize reuse exactly when zero before a grant covers that grant and the source laws hold. Removing the release would make the charge easier to cover. [Lifetime accounting](../LeanC/Native/Contract/Lifetime.lean) instead follows the live addresses through grants, resize, refusal and release. `Account.budget_iff` gives necessary and sufficient caps for transitions, peak and retained accessible bytes on a recorded history. [Two single-element U16 grants](../Tests/TestAllocationLifetimeHistory.lean) need 20 bytes together and ten with an intervening release. General source admission for such sequences remains open.

## 4. Complexity classes and units

- [HasCost.supports](../LeanC/Context.lean) restricts both quantitative and qualitative value claims to the axes supported by the selected projection. [Tests](../Tests/TestAuditComplexity.lean) reject classifying steps as memory and cells as time. Physical units still require a measurement model.
- [QuantEdges](../LeanC/Complexity/Quant.lean) resolves representatives for the declared neighbours. Named endpoints must occur with their representatives. The sound insertion predicates check every declared quantitative edge and the appropriate qualitative ceiling. The tests reject a false equality hidden by a different witness and a second invalid predecessor. The marker registry alone supplies no growth proof.
- Degree zero illustrates the difference between the tag order and the growth order. Use `QuantLE` and `BigO` for quantitative claims. [Every total cost function has a finite envelope](../LeanC/Complexity/Bridge.lean). Termination still needs evidence connecting progress to bounded work.

## Testing PreciseTime and PreciseMemory

[The scalar extensions](../LeanC/Contract/Precision.lean) use `Contract.extend` twice. For a direct scalar return, `PreciseTime` caps internal Clight transitions and `PreciseMemory` caps newly accessible parameter bytes. The scalar source layout supplies the byte count before lowering. [ParameterImplementation.precise_iff](../LeanC/Native/Precision.lean) proves that, given the original verified body, admission with both clauses is equivalent to the delivered function satisfying the return judgment at those limits. It applies to every admitted tuple and preserves the result, silence and caller memory.

A [discarded parameter](../Tests/TestAuditDevice.lean) costs one standard cell for both U8 and U64. A fixed operation price that sees only arity cannot distinguish them. The typed extension accepts U8 at two transitions and one byte. U64 needs two transitions and eight bytes. This model excludes dispatch, caller stack, physical memory and hardware cycles.

Keep the numerical source functions. For any cap and input size, [some constant work function exceeds the cap](../Tests/TestAuditComplexity.lean). The concrete upper bound supports both a pointwise budget and a growth theorem. Equality to the cost formula in `CostSpec` concerns the derived bound. [Abstract call paths](../Tests/TestAuditComposition.lean) can include both zero and the quoted price.

[The extension experiment](../Tests/TestAuditPrecision.lean) attaches two optional prices to the existing `memchr` scan through `ScopedDraft.limiting`. It reuses `ExactCount` and `Storage`. A hypothetical recorder samples each byte load and cursor write, including initialization. Each sample costs three recorder ticks, appends two bytes and needs one extra workspace byte. These are explicit test parameters. The scan carries no actual recorder code.

| Check on the scan body | Required allowance at length `n` |
|---|---:|
| Mandatory source work | `10n + 3` |
| Mandatory scratch | 1 cell |
| Existing byte reads | `n` |
| Recorder time | `6n + 3` ticks |
| Recorder peak | `4n + 3` bytes |
| Recorder retention | `4n + 2` bytes |

[Admission](../Tests/TestAuditPrecision.lean#L84) is equivalent to satisfying all six limits. [Every selected visit history](../Tests/TestAuditPrecision.lean#L114) fits the two models. Searching an all-zero slice for the byte 1 attains both bounds on exhaustion. For length one, a first hit uses six ticks and five peak bytes while a miss uses nine ticks and seven peak bytes. The enclosing function charges its parameters and return separately.

**What to move into extensions.** Device-specific ticks or cycles, byte layouts, stack and flash belong to a named model. Keep the standard work and reusable-cell derivations in every construction. For each optional measurement, specify the model, units, input domain, admissible initial states and whether the claim is a cap, an attained worst case or equality on each execution. Require source admission before lowering and a separate theorem connecting the selected implementation and its histories to that model. [Rules.measure_bound](../LeanC/Native/CertifiedComplexity.lean#L51) illustrates the required measurement premise. The present tests establish no hardware timing or memory guarantee.

## Using the search result

[The guarded caller](function_contracts.md#using-the-returned-pointer) tests a distinction the integer result cannot express. Returning zero on null performs no consumer read. Returning a matching zero byte performs one read at the saved address. Even an empty one-past slice can safely enter the null branch. The original call budget fails for the full expression. [The linked proof](../Tests/TestSearchCaller.lean) constructs a matching initial memory and argument environment.

## Next proof

Store the caller as a checked function and recover the typed saved result from that declaration. Demonstrate that the value survives until the consumer uses it. The current linked statement proof supplies the result register explicitly.

## Reproduce the audit

```sh
lake build +Tests.TestSearchCaller
lake build +Tests.TestArgumentBinding +Tests.TestArgumentLowering
lake build +Tests.TestProviderDelivery +Tests.TestCountedSubstitution +Tests.TestStatefulBinding
lake build +Tests.TestAuditConstruction +Tests.TestAuditComposition +Tests.TestAuditDevice +Tests.TestAuditComplexity +Tests.TestAuditPrecision +Tests.TestLibcActivation +Tests.TestAuditExecutable
lake build
lake exe test
```
