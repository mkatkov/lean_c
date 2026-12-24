# Can LeanC change backends and keep the same algorithm proof?

Audit of [8011edc](https://github.com/mkatkov/lean_c/commit/8011edc82a23980f473cd743bba6741774ff481a) on 23 December 2026. The test case is a library client that calls `memchr` once and reads the matching byte if present. A hypothetical verified Rust implementation is a test of the architecture. The current [ISO C delivery requirements](ideas.md#construction-comes-before-code-generation) still apply to the C path.

**Parameterized callers can now register repeated calls.** At the audited revision, no executable LeanC definition could have both formal parameters and recorded calls. The [binding constructor](../LeanC/Func.lean) now covers scalar and pointer callers. A [linked client](../Tests/TestCompositionFunction.lean) searches two different lengths and reads the first result after the second call. A [second client](#state-changing-composition) calls both a search and a writer. The next search sees the changed buffer and the final read still uses the first pointer.

## What the audit proves today

1. [The positive test](../Tests/TestRegisteredByte.lean) recovers a two-parameter caller and its provider at separate registry positions. Lookup preserves the caller's exact call inventory, behavior, work and space. [The initialized image](../Tests/TestByteLink.lean) exports both functions.
2. [Both original pointer clients](../Tests/TestBindingBoundary.lean) keep the search edge and its different prices at lengths zero and one. The [new registration test](../Tests/TestRegisteredComposition.lean) records the same site twice and recovers both activation prices at their respective argument sizes. [Each recorded site](../Tests/TestBackendBoundary.lean) now requires its own exact lookup. The same slot may recur with different argument sizes.
3. Renaming the consumer slot, even across scopes, preserves [the guarded read's source runs](../LeanC/Contract/SearchObservation.lean). The relation supplies the actual abstract search result directly. This useful independence lets a backend choose a location. It also means equality of runs alone cannot prove that two generated instructions use the same saved value. [The Clight proof](../Tests/TestSearchLowering.lean) currently establishes that connection for this pair by passing the same register to both parts. The lemma gives no permission to read a stale slot and makes no claim about slot-sensitive resource prices.

A [missing provider](../Tests/TestSearchComposition.lean) or a [change to a bound slot](../Tests/TestEffectfulComposition.lean) prevents registration even when the first search resolves. [Selecting another provider before binding](#selecting-providers-by-behavior) can preserve the caller and its proof.

## Import baseline at 8011edc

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

At the audited revision the budget test reached CompCert via `TestLibcPrice`, `TestLibcRegister` and `LeanC.Native.IntegerPair`. The [source split](#what-loads-independently) removes this dependency. The [scalar provider tests](../Tests/TestProviderBehavior.lean) already separated behavior from [delivery](../Tests/TestProviderDelivery.lean).

### What would survive a second implementation?

| Area | Reusable evidence | Boundary to repair or preserve |
|---|---|---|
| Behavior and complexity | [Runs, six clauses and extensions](../LeanC/Contract.lean), [refinement](../LeanC/Contract/Refinement.lean), [expression charges](../LeanC/ExprResource.lean), [resource paths](../LeanC/ExprUsage.lean) | Keep these at construction. Preserve input sizes, chosen paths and the model used for each bound. |
| Primitive operations | [Typed expressions](../LeanC/Expr.lean#L65), [checked arithmetic](../LeanC/Verification.lean), [heap generations and contents](../LeanC/HeapSource.lean) | State the shared source semantics explicitly. `CExpr` alone is typed syntax. Its definedness proofs are distributed among families. |
| Machine assumptions | [Integer ranges](../LeanC/Clight/IntegerModel.lean), [NaN policy](../LeanC/Clight/ScalarModel.lean#L173), [heap size limit](../LeanC/HeapSource.lean#L33) | The scalar body [selects x86-64](../LeanC/Func.lean#L192). The heap caps sizes at 2^64−1. Keep a named profile or explicit compatibility premises. Changing semantics can invalidate existing proofs even if every import is clean. |
| Higher-order construction | [Bounded scan](../LeanC/Contract/BoundedScan.lean) abstracts over the probe, state and invariant. [SequentialProcess.fold](../LeanC/Processes.lean#L21) shares operations between interpretations. | [Traversal](../LeanC/Traversal.lean#L11) chooses between search and comparison at registration. [Run composition](../LeanC/Contract/Join.lean#L9) specializes to integer results and ordered writes. Neither supplies a general typed binder for a returned pointer. |
| Modules and substitution | [Typed imports](../LeanC/Contract/Imports.lean), [behavioral substitution](../LeanC/Contract/Substitution.lean), [lookup preservation](../LeanC/Library.lean) | Calls reference slots. Appending a library checks absolute references. [Counted publication](../LeanC/Contract/Counted.lean#L82) still demands an exact traversal constructor. Preserve exact binding while letting callers depend on a typed contract. |
| Target implementation | [Branch execution](../LeanC/Native/BranchResources.lean), [call and return](../LeanC/Native/CallResources.lean), [heap realization](../LeanC/Native/HeapCoverage.lean), [verified printing](../LeanC/Printer/Closed.lean) | These are implementation proofs. [Registry lowering](../LeanC/Native/StaticConstruction.lean) currently returns a disjunction by body family. Each supported backend needs its own evidence for implementing the same admitted operations. |

## Proposed layering

**1. Higher-order programming in Lean.** A library author supplies a verified probe, a bound and a continuation. A client can compose a search with either a presence test or a guarded read. The client proves that its continuation accepts the returned value in the resulting state. Reuse a named function through its published contract and retain one call per use. A builder runs during construction. Its runtime inputs remain typed values in the generated program. Runtime closures and indirect calls would require additional semantics.

**2. A small typed representation in LeanC.** Build on `CExpr`, `CVarRef`, the existing prepared operations, `CFunc` and the source resource rules. A typed local binding distinguishes imported functions, parameters and live locals. The following sketch corresponds to the checked guarded read.

```text
bind (call search buffer needle count) fun saved =>
  ifNull saved (return 0) (fun hit => return (promote (readByte hit)))
```

The continuation receives a reference to the saved result. It builds a finite body once. The hit branch needs evidence of an initialized byte in the current live generation. A non-null pointer by itself is insufficient. Track effects between binding and use, including release or overwrite. Derive the full call inventory, source behavior and charges from the same body. Check each operand, the combined context, every requested extension and callee coverage. Charge a newly reserved local for its lifetime. The [existing four-cell example](../Tests/TestSearchBudget.lean) assumes a caller-supplied register, so its bound cannot simply be copied into a stored function.

**3. Backend implementation and output.** A backend declares its supported source fragment and model. For every admitted body in that fragment it supplies code, a relation between source and target states and values, and proofs of input realization, progress, termination and preservation for every matching execution. The source body fixes the meaning of the relation. [Relabeling a certificate](../Tests/TestAuditConstruction.lean) shows why a freely chosen origin predicate is too weak. Preserve the required observations of writes, history and results. For extensions comparing multiple runs, prove transfer for the resulting run set or check the extension directly.

The Clight implementation can realize the saved value in a temporary. A hypothetical Rust implementation might use an optional bounded index paired with a live slice inside the function. It would still have to preserve allocation identity and any observable pointer behavior at the interface. Two different allocations with [identical contents](../Tests/TestArgumentBinding.lean) are a discriminating test. A theorem about the target language alone cannot establish that this translation is correct.

Retain the same LeanC work and scratch functions for an unchanged source construction. Require a separate theorem for backend cost claims. For example, [PreciseTime](../LeanC/Contract/Precision.lean) uses the entry and return accounting of the [Clight implementation](../LeanC/Native/Precision.lean). A different implementation must prove the requested measurement under the stated model or decline delivery with that requirement. The existing C printer continues to consume only the delivered Clight program.

## Original acceptance criteria

1. **Separate the client.** Load the exact counted declarations, caller, contract and `CostSpec` values with CompCert hidden. A library user supplies no temporary identifiers or target execution premises.
2. **Test the general rule first.** Store a parameterized scalar caller that invokes a verified provider once and consumes the result twice. Check one recorded call and one dispatch. Writing two calls explicitly must charge twice. Substitute equal-cost providers and retain the [wrong-result rejection](../Tests/TestProviderBehavior.lean).
3. **Exercise the same binding with a pointer.** Store the guarded search caller, then change only the continuation. Reuse the binding and lowering rules. Reject stale generations and an undersized combined budget. Preserve the zero-byte hit and empty miss distinction. Recheck activation costs including the return.
4. **Check independence.** Interpret those same admitted operations in a small independent Lean evaluator and prove agreement on the selected fragment. Check the Clight implementation against the same observations. If changing a client requires another target-specific proof, identify the missing primitive or premise before adding further library cases.

The evaluation test exercises the separation. It does not establish a Rust backend or portable C delivery for the full caller.

## Results of the binding experiment

The [source-only regression](../Tests/TestBindingBoundary.lean) now recovers a registered scalar caller and both registered pointer callers. [One lowering rule](../LeanC/Native/ForwardBinding.lean) builds the forwarding function, obtains actual arguments from the initialized frame and passes the result and post-call memory to the consumer. The result-specific proofs establish what each consumer can do with that value.

### What loads independently?

[The source registry](../Tests/TestLibcRegisterSource.lean) uses the same two executable definitions as [the target image](../Tests/TestLibcRegister.lean). The declaration, budget, argument bindings and [checked search](../Tests/TestSearchSource.lean) all load without the CompCert package on the Lean search path. The integration test rejects a transitive CompCert or printer import. The local integer, object and scalar models still carry machine assumptions.

| Import after the split | LeanC modules | Of which LeanC.Clight | Of which LeanC.Native | CompCert4Lean modules |
|---|---:|---:|---:|---:|
| `Tests.TestLiveBinding` | 93 | 16 | 2 | 0 |
| `Tests.TestLocalByte` | 88 | 16 | 2 | 0 |
| `Tests.TestLocalSearch` | 92 | 16 | 2 | 0 |
| `Tests.TestRegisteredByte` | 88 | 16 | 2 | 0 |
| `Tests.TestRegisteredSearch` | 93 | 16 | 2 | 0 |
| `Tests.TestSearchBudget` | 92 | 16 | 2 | 0 |
| `Tests.TestSearchSource` | 92 | 16 | 2 | 0 |
| `Tests.TestByteLink` | 241 | 16 | 150 | 55 |
| `Tests.TestByteLowering` | 229 | 16 | 141 | 55 |
| `Tests.TestSearchAgreement` | 243 | 16 | 150 | 55 |
| `Tests.TestSearchFunction` | 246 | 16 | 151 | 55 |
| `Tests.TestRegisteredComposition` | 95 | 16 | 2 | 0 |
| `Tests.TestEffectfulComposition` | 95 | 16 | 2 | 0 |
| `Tests.TestEffectfulFunction` | 246 | 16 | 150 | 55 |
| `Tests.TestWriterSelection` | 96 | 16 | 2 | 0 |
| `Tests.TestWriterSelectionLink` | 246 | 16 | 150 | 55 |

### What does binding buy us?

[The sequence proof](../LeanC/OperationSequence.lean) checks each operand and their combination, allowing the scope to grow. [The source binding](../LeanC/Contract/Binding.lean) appends a fresh typed slot after the globals and formals for each saved result. A single fold over these expressions supplies the ordered call inventory, cost paths and resource charges. The original producer and consumer form the case with no intermediate saves. The consumer still needs a definedness proof for the value it receives.

| Source construction | Work | Peak cells | Additional model |
|---|---:|---:|---|
| Byte projection, promote the result | 8 | 5 | 1 dispatch and 2 returns |
| Byte projection, add the saved byte to itself | 11 | 5 | 1 dispatch and 2 returns |
| Search, test for null | `10n + 11` | 8 | At most `n + 1` loads and dispatches |
| Search, guarded byte read | `10n + 16` | 8 | At most `n + 2` loads and dispatches |
| Search twice, choose how to use the first result | `20n + 37` | 9 | At most `2n + 4` loads and dispatches |
| Search twice, write, search again, observe the first result | `30n + 43` | 11 | At most `3n + 7` loads and dispatches |

Each saved result reserves one cell throughout the block. The return keeps all formals live. The [original search statement](../Tests/TestSearchBudget.lean) uses an existing register and has no enclosing return. Its four scratch cells become eight with three formals and one saved pointer, or nine with two pointers. The additional search model charges zero for returns. The scalar model charges both returns. These are abstract source bounds.

* [Scalar substitution](../Tests/TestLocalByte.lean) proves one recorded call for every checked integer continuation over the byte. Two explicit invocations record two calls and consume two dispatch charges. On inputs (1, 2) the doubled results are 2 and 4. The caller requiring the first projection rejects the second provider despite identical prices.
* [Pointer substitution and lifetime](../Tests/TestLocalSearch.lean) keep the invocation and change the continuation. A zero-byte hit and an empty miss both yield zero. The consumer histories are respectively `[1]` and `[]`. A stale generation, a missing cell, a missing work unit or an insufficient load allowance each prevent the guarded construction.

### Which observations agree?

[The common Clight check](../Tests/TestLocalLowering.lean) requires the Lean evaluator to succeed and every matching target execution to finish silently with the same signed I32 in the destination. Its binding rule passes the actual post-call memory and saved value to the next statement. [The scalar proof](../Tests/TestByteLowering.lean) uses the selected argument slot and Lean's integer tree evaluator. It implements every checked integer continuation over the saved byte for the two projection providers. [The search proof](../Tests/TestSearchAgreement.lean) uses the source scan and either a null test or a read through the original live allocation. The guarded evaluator agrees with the source run relation on both the integer and consumer read offsets.

This comparison covers the selected read-only operations. The common Clight check observes the result and external silence. It does not recover internal load histories from arbitrary Clight traces, transfer arbitrary extensions, or supply a general interpreter for all LeanC syntax. The C delivery path still needs its own proof.

### What survives registration?

[`CFunc.withBinding`](../LeanC/Func.lean) indexes its evidence by one `LocalBinding.Body`. It derives the signature, calls, declared bounds and usage from those exact expressions. The scalar witness forwards scalar parameters to a prepared integer provider and accepts a checked signed-I32 continuation. The [pointer witness](../LeanC/Contract/PointerBinding.lean) forwards a search tuple and supports a null test or guarded byte read. The provider and consumer proofs use the same live generation and first-hit result. The source contract records probe visits and consumer offsets separately.

[The source regression](../Tests/TestRegisteredSearch.lean) appends either caller at position 2 after comparison and search. The guarded contract and behavior agree definitionally with the earlier experiment. Projecting away the empty consumer history recovers the original null contract. [The size test](../Tests/TestSizedBinding.lean) ties the price to the evaluated U64 argument and rejects using a zero-length quote at every positive length.

[`appendBinding`](../LeanC/Program.lean) checks the exact provider at each recorded slot and the enlarged program budget. The original entry survives. [`bindingPrice`](../LeanC/Library.lean) proves for every source resource model that pricing the stored definition agrees with pricing the full body using the actual registry. In the double-use example the raw default quotation would count only the dispatch and outer return. The registry recovers the inner return too.

[The substitution test](../Tests/TestByteLink.lean) keeps the required contract and generated caller code fixed. A contract allowing either projection admits two initialized images. On (1, 2) the first yields 2 and the second yields 4. Requiring the first projection rejects the second provider at construction. Replacing a provider under an already stored caller also fails exact linking. Each accepted image rejects both lookups with swapped result types.

### How does a function obtain its arguments?

[The entry counterexample](../Tests/TestByteLowering.lean) proves that for every Clight `function_entry1`, every choice of temporary declarations and every byte pair, the incoming temporaries cannot satisfy the statement's saved-argument premise. The formals reside in memory and every temporary is absent or undefined. Existence of a suitable register environment for a standalone statement cannot close this gap.

[Direct parameter forwarding](../Tests/TestFormalArguments.lean) uses `Bound.read` and `ExactArgs.cons` on the initialized frame. It covers mixed parameters, reordering and repetitions. The same scalar call proof accepts these operands.

[The parameter return rule](../LeanC/Native/ParameterReturn.lean) reads the final temporary environment and frees the original frame in the memory the body actually produced. `Frame.release_after` uses preservation of the fresh frame to recover free permissions. Releasing the frame preserves the post-call contents of previously allocated blocks. The body's zero-retention bound excludes leaked storage. `Frame.returnAfter` transports the postcondition across release and adds four transitions for entry, starting the sequence, resuming it and returning. Its peak bound adds the outer frame to the body's peak.

[`forwardFunction` and `forwardReturn`](../LeanC/Native/ForwardBinding.lean) share the callee declaration, argument order, saved slot and return expression. They derive a transition bound of the callee and continuation bounds plus eight. The caller's frame stays live alongside the larger of the callee and continuation peaks. [The scalar implementation](../LeanC/Native/Binding.lean) and [the pointer implementation](../LeanC/Native/SearchBinding.lean) both apply this theorem. [The byte test](../Tests/TestByteLink.lean) returns the evaluator's result within 11 transitions, four peak bytes and zero retained bytes for every input pair.

[The linker](../LeanC/Native/StaticConstruction.lean) uses one positional map for scalar and mixed function registries without data globals. [`LibraryRegistry.pointerAt`](../LeanC/Native/LibraryBinding.lean) obtains the caller and callee from the source positions, checks their exported types, realizes the input heap and proves execution in that same image. [The test](../Tests/TestSearchFunction.lean) verifies all three exports. Reusing the callee's extent identifier would shadow the search symbol. The rule chooses distinct formal names. The guarded read returns within `6n + 17` transitions and the null test within `6n + 16`. Each needs at most 40 additional peak bytes, retains zero and preserves the original valid blocks.

These are library invocations starting at Clight `Callstate`. The proofs use operational temporary environments. Declaration completeness, hosted startup and printable C for these callers remain open. The read offsets are source observations. Clight proves the result, external silence and memory preservation.

### When can a saved pointer be used after a change?

[The transfer theorem](../LeanC/Contract/LiveBinding.lean) fixes the original search and varies the contents and live reference supplied to the continuation. A hit must still designate the original live generation. The guarded read also requires the byte at that offset to have the original value. A miss needs neither condition. [The tests](../Tests/TestLiveBinding.lean) cover an overwrite, an unrelated write within the same searched slice, an unknown byte and a replacement generation. The theorem assumes a supplied valid post-state. Any operation producing that state still needs a transition proof and its own resource charges.

### Can two calls preserve the first result?

[Contracts.bind_iff](../LeanC/Contract/Dependent.lean) uses the result of the first run to select the next contract and its result type. The continuation starts in the actual final state of the first run. The family must justify this decomposition, the next precondition, ordered histories, allowed writes and any requested extensions. One suffix bound must cover all permitted first results at the actual argument size. [The regression](../Tests/TestDependentBind.lean) shows why a separate constant for each possible saved value is insufficient.

That theorem and the [joint complexity rules](../LeanC/Contract/Complexity.lean) load zero modules under `LeanC.Clight`, `LeanC.Native` or `CompCert4Lean`. The concrete source proofs still use local machine and heap definitions and run without CompCert. [An initial experiment](../Tests/TestSearchComposition.lean) supplies two checked argument frames on unchanged contents. Searching `[7]` for 7 and then `[7,3]` for 3 yields offsets 0 and 1. A null test alone would miss an overwrite of the first result.

For prefix lengths `n` and `n+1`, the source test derives linear work and constant space by reusing a single search bound, changing its size argument, sequencing and reserving two saved cells. The two calls cost at most `16 + 10*(n + (n+1))` work units and six cells including those slots. This excludes the work of changing the frame and computing a consumer. The different counts provably require different frames.

On the target side, [the preservation rule](../Tests/TestLoweringComposition.lean) applies `Saved.bind` to an arbitrary suffix. It requires the first temporary and its relevant memory observations to survive. A miss followed by a hit proves that a shared destination can fail. [The linked statement](../Tests/TestLibcSequence.lean) uses this rule for a fixed needle, an actual count increment and the second invocation in the resulting memory. Its source accounting includes the increment and treats the destination registers as already present. This explains the different accounting conventions.

### Registered composition

[Pointer.finish](../LeanC/Contract/Continuation.lean) infers a body from a typed continuation. Each save supplies a request with checked integer terms and a proof of their values, including the size used for pricing. The required live slice covers the maximum requested length. [The source proof](../LeanC/Contract/ContinuationSource.lean) derives the next invocation from the unchanged formals. It records a separate list of visits for every search followed by the consumer reads. The last result selects how to observe the first pointer. This rule works for any finite number of further searches on that buffer.

[The registered example](../Tests/TestRegisteredComposition.lean) uses `Pointer.finish (.save request (.observe _ _ .readByte))`. The first search takes the incoming key and count. The next key is 3 and the next count is the checked U64 expression `n + 1`. On a second miss the client tests the first pointer for null. On a second hit it reads the first matching byte if present. Source work includes argument evaluation, selection, the consumer and the return. The context requires linear time and constant space together with concrete limits. A missing step, cell or load fails admission. A wrong count or a slice covering only the original prefix fails the invocation premises.

[The Clight induction](../LeanC/Native/Continuation.lean) re-reads the formals in the memory produced by earlier calls. Fresh destinations preserve the first temporary. The frame property preserves the load at the address it holds. [LibraryRegistry.continuedAt](../LeanC/Native/LibraryBinding.lean) resolves the provider and caller in one initialized image. [The linked test](../Tests/TestCompositionFunction.lean) returns 7 on the two-hit example. For general `n` its bound is `6*(n+(n+1)) + 29` transitions, 40 additional peak bytes and zero retained. The entry point is a library call. Hosted startup and printable ISO C for this client remain open.

### State-changing composition

[The continuation](../LeanC/Contract/Continuation.lean) admits any finite sequence of searches and byte stores after the initial search. Each search uses the same buffer base and checked integer operands. A store calls the [write-through provider](../LeanC/Contract/WriteThrough.lean) on the latest search hit and saves the returned byte in a fresh slot. The original pointer remains available. The latest search determines whether the consumer tests that pointer for null or performs the requested guarded read.

[Admission](../LeanC/Contract/ContinuationSource.lean) requires a live initialized slice covering all searches. Every store needs a hit. Induction re-establishes the slice with updated contents before the next operation. A read through the first hit requires its original byte in the final contents. `Block.safeOfFrame` proves this when all writes miss that offset. The [restoration test](../Tests/TestEffectfulComposition.lean) overwrites 3 with 9 and writes 3 back before the guarded read. Both writes remain in the computed history. A null test needs only the pointer's validity. The allocation and its generation stay fixed throughout this family.

[The registry](../LeanC/Func.lean) checks each site's signature and declared bounds against the definition selected by its slot. `Binding.Links` requires that exact definition at each used slot. The source fold prices each occurrence at its own size. [The client](../Tests/TestEffectfulComposition.lean) requires linear work and constant space together. Its extra budget covers three scans of length n, four dispatches, the assignment location, the writer's reload and one possible consumer load. A one-unit shortfall fails. Underpricing the writer also fails with a generous overall cap.

For input `[7,3]`, the client saves the hit for 7, finds 3, stores 9 through that second pointer and searches for 9. This search selects the guarded read. Searching stale contents would select the null test and return 0. [The linked execution](../Tests/TestEffectfulFunction.lean) proves both the return of 7 and final bytes `[7,9]`. Changing the first key to 3 makes the final read invalid under the contract. A client that only tests for null may perform the same write.

[One lowering induction](../LeanC/Native/Continuation.lean) threads the actual memory through the calls. It preserves the saved temporary separately from the byte it designates. The postcondition relates memory to the final source contents and protects locations outside the write set, including bytes whose values were initially unknown. The example takes at most `18n + 49` Clight transitions and 40 additional peak bytes with zero retained. The proof starts at library invocation. It establishes external silence and the result and heap observations. The source history of visits, consumer reads and writes has no corresponding full target trace theorem here.

### Selecting providers by behavior

The [source selectors](../LeanC/Contract/Provider.lean) read the registered definition at a named slot using a publication proof. `Counted.Published.pointer` recovers the search context and its readiness for every length. Each use still needs its own argument and live slice evidence. `Writer.select` recovers a checked assignment expression and proof that the store, returned value and history meet the required contract on the advertised domain. The caller must prove each actual argument belongs to that domain. `Block.links_iff` retains the exact choices through registration.

[The substitution test](../Tests/TestWriterSelection.lean) uses a caller that passes 9 to its writer. A provider that stores the argument and one that stores the constant 9 both meet this requirement. A provider that stores 8 fails with the same signature, work, cells and load charges. Promising forwarding on every byte also excludes the constant 9. Changing the selected slot after registration invalidates the old evidence.

[The lowering proof](../LeanC/Native/Continuation.lean) uses `Native.Provides` to tie each resolved function to its execution guarantee. The search must return the first matching address and preserve the old blocks. The writer must return and store the argument on the admitted domain, preserve other locations and supply the updated heap. [The linker](../LeanC/Native/LibraryBinding.lean) discharges those requirements. [Two initialized images](../Tests/TestWriterSelectionLink.lean) contain different writer functions and identical caller code. Both return 7 with final bytes `[7,9]`. No client proof inspects the provider's Clight instructions.

The source registry supports the existing search traversal and scalar write-through bodies with either the incoming value or a checked fixed-width integer expression over that value. The caller supports byte writes on one live allocation. The target proof accepts any resolved functions meeting its stated execution and cost conditions. Adding a new source implementation still needs a proof connecting its registered body to those conditions.

**Next question.** Can the source rule admit an alternative search algorithm from its contract while keeping the same client and lowering proof? Test first-hit behavior on repeated bytes and preserve charges at the actual length. Allocation replacement remains a separate lifetime obligation.

### Changing memory inside a loop

The [counted rule](../LeanC/Contract/Iteration.lean) uses an arbitrary state, event and location type. Coverage follows by induction on the remaining extent. The body runs on the preceding post-state. The termination argument and the [cost fold](../LeanC/Contract/IterationCost.lean) stay in LeanC. At the byte layer the [source move](../LeanC/Contract/MoveDirection.lean) and [record consumer](../LeanC/Contract/RecordSetup.lean) import zero modules under `LeanC.Native` or `CompCert4Lean`. They still import eleven modules under `LeanC.Clight` for LeanC's own models and use the heap vocabulary in the `LeanC.Native.Heap` namespace. A backend must implement those model assumptions or establish a translation.

The [statement proof](../LeanC/Native/Record.lean) supplies all argument preparations, proves that the transferred suffix is still readable and retains the output length across clearing. It also illustrates a remaining cost of changing backends. The proof explicitly places the saved cut and the two cursors in temporaries and proves each survives the intervening assignments. [Changing the cursor and source slots](../Tests/TestNativeIteration.lean) reuses the transfer rule. A general rule for composing separately registered bodies still needs to supply the slot mapping, lifetime and resource evidence at their boundary.

The [scope-sensitive price test](../Tests/TestRecordSetup.lean) counts variable references in the six-slot source setup only. It charges 14 references on a hit and two on a miss. A target which prices all uses of the same physical slots must establish its own bound. For the [individual transfer loops](../LeanC/Native/TransferHistory.lean) the internal assignment history determines the source write log. The composed statement proves agreement on memory and the length, with a silent external trace. Extending the internal history theorem to the entire composition is a separate obligation.

## Reproduction

Build the proofs and run the tests. The commands using `LEAN_PATH` check source modules with CompCert absent from the search path. Lake still declares the CompCert dependency for the complete build.

```sh
lake build
lake exe test
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestSearchBudget.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestSearchSource.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestBindingBoundary.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestJointComplexity.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestDependentBind.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestSearchComposition.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestRegisteredComposition.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestEffectfulComposition.lean
lake env lean Tests/TestCompositionFunction.lean
lake env lean Tests/TestEffectfulFunction.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestWriterSelection.lean
lake env lean Tests/TestWriterSelectionLink.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestMoveDirection.lean
LEAN_PATH="$PWD/.lake/build/lib/lean" lean Tests/TestRecordSetup.lean
lake env lean Tests/TestNativeIteration.lean
lake env lean Tests/TestNativeMove.lean
lake env lean Tests/TestNativeRecord.lean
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
