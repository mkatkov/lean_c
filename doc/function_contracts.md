# When is a function contract enough?

**Source interface.** Import [`LeanC.Contracts`](../LeanC/Contracts.lean) to use the six standard clauses and additional requirements on expressions and functions. The interface covers scalar parameters and calls, integer control, straight-line table writers, reads through registered calls, stateful arguments, allocation metadata, sequence contracts and pointer substitution. The admission proofs connect these obligations to `CExpr`, `CFunc` and `CContext`.

For a sequential computation expected to return, the language semantics defines legal steps, failures, observations and cost. The six clauses describe what the caller can rely on under those rules.

| Clause | Meaning for a call |
|---|---|
| `requires P` | The converted arguments and the state **after** argument evaluation satisfy P. Include the required readable and writable objects, initialization, lifetimes and allowed aliasing. |
| `ensures Q` | Every allowed exit relates the arguments and entry state to the outcome and final state. Include any promised behavior on refusal or error. |
| `modifies W` | State which locations may be written, what must survive, and how allocation and release affect ownership. Preserving the final value alone allows a temporary write that is later undone. |
| `history H` | Require a predicate on each execution. It can relate allocation, release, writes and I/O to the arguments, entry state and outcome. The predicate can require a specific order or number of occurrences. |
| `time T(n)` | Bound work on every execution prefix at the input's declared size. State which operations incur work and why indefinitely continuing computation would exceed a finite allowance. |
| `memory M(n)` | Bound peak storage over the entire computation. To compose calls, track how much remains live on return. State the unit and whether storage present at entry is included. |

## Can one clause specify both complexity bounds?

Yes. [SourceRequirement.complexity](../LeanC/Contract/Complexity.lean) requests both classes in one expression.

```lean
SourceRequirement.complexity TimeComplexity_linear MemoryComplexity_O1
```

Lean checks this predicate on the work and peak cells derived from the same construction. The proof is equivalent to having both typed `CostSpec` certificates for those measurements. [The registered search callers](../Tests/TestRegisteredSearch.lean) satisfy this requirement during preparation. Each rejects constant work and a seven-cell allowance. Their original load limits and provider coverage remain in force.

The two measurements compose through [their existing resource instances](../LeanC/Context.lean). Work adds. Reusable scratch takes a maximum. Saved cells that stay live during the next operation must also be charged. The joint classes survive sequencing and reservation of a fixed number of cells. [A size change](../Tests/TestJointComplexity.lean) bounded by a linear function preserves linear work and constant space.

The author can request one `complexity` clause. The public `Contract` retains two numerical bounds for caller pricing and substitution. The theorem `noCellCap` shows why. At any fixed size and for any proposed cell cap, some constant-space charge exceeds it.

[`Contracts.bindArguments_iff`](../LeanC/Contract/Dependent.lean) binds a producer result `x` to a continuation whose input type `J x` and result type `Y x` may both depend on it. The argument selector can use `x`, the original input and the intermediate state. The transfer proof establishes the continuation’s precondition for every run permitted by the producer and bounds the suffix at the selected argument size. The selector describes values. An executable construction must also pay for obtaining them. The original `bind_iff` follows by forwarding the original input unchanged. [A replacement test](../Tests/TestDependentArguments.lean) constructs a dependent argument tuple and rejects a saved generation after a same-size allocation replacement.

The family supplies the run decomposition and proves any relational extensions on the whole behavior. [Body.paidOfWhole](../LeanC/Contract/BindingAdmission.lean) derives component obligations when smaller costs are admissible and the additional resource requirements pass to the parts of a sequence. Without those laws the constructor still checks every component.

[The two-call client](../Tests/TestRegisteredComposition.lean) combines a joint growth requirement with numerical caps and a load and dispatch budget. The actual registry charge uses each invocation's own argument size. [The linked execution](../Tests/TestCompositionFunction.lean) observes the first saved result after searching a longer prefix.

[The mixed client](../Tests/TestEffectfulComposition.lean) calls two provider definitions in four occurrences. [Its contract](../LeanC/Contract/ContinuationSource.lean) requires a valid slice and a hit for every write. A guarded read of the first hit requires its byte to have the original value at the time of use. Testing for null permits that byte to change. The contract specifies the result and final contents, limits writes to allocation and offset pairs and records search visits, consumer reads and ordered writes in separate lists. The live allocation generation is fixed. One source requirement admits linear work and constant space together. The context also checks the load and dispatch budget against each provider's contribution. [The linked proof](../Tests/TestEffectfulFunction.lean) checks both the returned byte and the updated heap.

## Construction establishes the contract

Use [`LeanC.Contracts.Contract I O S L H`](../LeanC/Contract.lean) for inputs, results, states, locations and histories of the indicated types. The judgment `CContext.Satisfies` combines the contract proof with the standard and additional resource requirements of the existing `ScopedDraft` context. It can be used to reason about arbitrary observations. For verification, use the family constructors below. They fix the observations, domain evidence and charges from the actual source.

| Source | Proof to construct | What it provides |
|---|---|---|
| [Scalar expression over a prototype](../LeanC/Contract/Scalar.lean) | `CExpr.VerifiedScalar ctx c body` | The exact graph of the typed input tuples and results, admission of the expression and an inhabited domain. |
| [Scalar return](../LeanC/Contract/Scalar.lean) | `CFunc.VerifiedParameters ctx c body` | The expression proof plus admission of the return with one cell per formal. Use `ofPrepared` for an existing checked body. |
| [Behavioral substitution](../LeanC/Contract/Refinement.lean) | `Contract.Refines` | Keep the same runs, writes and resource proofs when the provider's guarantees imply the caller's requirements. |
| [Scalar import](../LeanC/Contract/Substitution.lean) | `Contracts.Scalar.Accepts` | Require an executable binding and a verified invocation of the definition at the requested slot. |
| [Counted import](../LeanC/Contract/Counted.lean) | `Contracts.Counted.Published.invoke` | Bind the saved variables to the live slices and price the invocation at the count in the same frame. |
| [Registered scalar call](../LeanC/Contract/Scalar.lean) | `CExpr.VerifiedCall` via `Contracts.Scalar.call_iff` | Given exact lookup, publication, linked arguments and matching converted tuples, the remaining obligations are callee price coverage, caller admission, bounds for the entire call and every extension on the selected runs. |
| [Integer control](../LeanC/Contract/Composition.lean) | `CExpr.VerifiedControl ctx c tree` | Coverage of every required environment, all evaluations of the tree on that domain and the charges of that expression. `Composition.guarded` derives it from the guard and arm contracts. |
| [Table writes and return](../LeanC/Contract/Table.lean) | `CFunc.VerifiedSteps ctx c body` | Writable storage, valid admitted states, the actual ordered destinations, the return and a frame theorem for locations outside `modifies`. |
| [Read through a registered writer](../LeanC/Contract/TableRead.lean) | `CExpr.VerifiedTableRead ctx c found values index` | Exact publication, admissible inputs, a checked call and read, and all extensions on the loaded results. |
| [Arguments on a shared table](../LeanC/Contract/TableArguments.lean) | `Contracts.TableArguments.chain` and `substitute` | Derive the converted tuple and final invariant from the producers' contracts. The substitution result uses numerical limits. |
| [Ordered pair](../LeanC/Contract/Sequence.lean) | `Contracts.Sequence.satisfies_iff` | Given both source judgments and the next precondition, check the joint charge and all additional clauses on the combined runs. |
| [Pointer operand](../LeanC/Contract/Pointer.lean) | `Contracts.Pointer.Checks` and `substitute` | For an admitted pointer computation, use its postcondition and frame to justify a value operand on one live heap root. Check the whole invocation and the writer price. |
| [Heap metadata](../LeanC/Contract/Allocation.lean) | `Contracts.Allocation.fresh`, `resize` and `release` | Obtain `CContext.Satisfies` for the prepared operation, including generation changes and additional storage. |

For either function proof `h`, use `h.definition` to obtain the original executable `CFunc` and `h.checked` to use its contract. Keep the proof when extracting the definition. A raw definition alone carries no choice of additional contract. Both `published_iff` theorems require equality to the definition at the selected program slot. One slot can support several contracts.

In the [scalar example](../Tests/TestContractRegistry.lean), the author proves the contract for a U8 parameter read and installs `verified.definition` in the program. The [integration checks](../Tests/TestUnifiedContract.lean) give that expression one work unit and zero scratch cells. The return needs two units and one cell. A call with an explicit conversion needs four units and one cell, including dispatch. Adding a separate resource that counts returns can reject the same function even when its work and cell bounds hold. If the caller prices the callee at zero under that resource, the call fails verification for every budget because the price omits the return.

The source interface reuses existing preparation proofs. A measurement or an external assumption alone cannot establish [executability](../LeanC/Func.lean#L776). Lowering and printing have separate obligations to preserve the requested observations. General heap effects, thread interactions and arbitrary expression families still need source rules.

## What history records

Consider two calls that return the same value, leave no additional live cells and perform no I/O. One allocates 100 cells and releases them before returning. The other never allocates. Both satisfy a peak allowance of 100 cells. Only the second satisfies a ban on successful allocations. A ban on even requesting storage must also cover refused requests. The [allocation rules](allocation_contract.md#construction-and-lifetime) distinguish these outcomes.

Keep `emits` as shorthand for a predicate on the externally observable part of a history. In [Clight](../LeanC/Native/Resources.lean), `History` records transitions with successor states and `events` extracts their observable traces. An empty trace alone cannot prove that no allocation occurred. Each source observation needs a definition and a proof connecting it to the implementation. A history is a proof object and need not become a runtime log.

Leave the source representation open. Reasoning about threads would require a memory model that relates shared accesses and synchronization across threads, plus assumptions about interference and progress. The current sequential proofs do not establish these guarantees.

## Extending the contract

An extension adds an obligation to the same function over the same admitted inputs. All earlier obligations remain in force. The [library](../LeanC/Contract.lean) uses predicates on sets of runs.

```lean
abbrev Behavior (I O S H : Type) := Run I O S H → Prop
abbrev Clause (I O S H : Type) := Behavior I O S H → Prop
```

Here the semantics determines the set of possible executions. A history predicate must hold for each member. A clause can also compare members, for example by requiring equal results for any two executions with identical arguments and entry state. Clarkson and Schneider call properties of sets of traces [hyperproperties](https://www.cs.cornell.edu/fbs/publications/Hyperproperties.JCS.pdf).

For automatic composition, the extension author supplies evidence for primitive operations and proves sound rules for sequencing, branches and calls. Quantitative extensions can reuse [`CResource` and the context's cumulative limits](../LeanC/Context.lean). A predicate alone supplies no composition rule. Where the rules fall short, construction needs an explicit proof.

Each translation must also preserve the requested clause. For example, suppose a clause requires both outcomes 0 and 1 to remain possible. A translation that always returns 0 produces only allowed results but loses one required possibility. Proving that every target execution matches some source execution would be insufficient for that clause.

## What the contract experiments establish

Run `lake build Tests` to check the public interface and the separate experiments below.

| Question | Evidence and limits |
|---|---|
| Can a function carry all six guarantees? | [The source prototype](../Tests/TestContractCore.lean) constructs the registered two-copy writer for every valid U16 table of its declared length. Its history records ordered write destinations. Denying the first destination prevents construction even on a domain where every write preserves the old value. The richer proof lives in `Function ctx c`. Extracting its `CFunc` alone loses the additional guarantees. |
| Can two silent executions differ in allocation history? | [Two reachable Clight statements](../Tests/TestAllocationHistory.lean) produce the same U16 value and retain zero additional bytes. Only one obtains a block and releases it. Separately, a zero source reservation cap excludes a positive charge through two nested call operands when the call price covers the body. An external leaf can assume zero. A registered executable body for the heap sequence and a proof connecting its charges to the grant history are still missing. |
| Can an extension compare executions? | [The return dependency proof](../Tests/TestContractExtension.lean) follows each copy backwards with the existing process fold. For any straight-line copy sequence admitting all valid tables, agreement on designated entry cells implies equal returns exactly when those cells include the origin of the returned value. In the two-copy example, the first cell determines the result. The original middle cell is overwritten. Strengthening the contract preserves the registered definition. |
| Can a caller rely on a saved address? | [The nested writer proof](../Tests/TestContractSubstitution.lean) shows that the second operand's existing postcondition protects the first address exactly when the second runs at a deeper temporary level. A pair of independently admitted assignments at level zero lacks that guarantee. The nested emitter already uses the deeper level. The general interface must expose which temporaries survive. |
| How much target execution does source work cover? | [The direct return chain proof](../Tests/TestChainTime.lean) bounds every Clight prefix by strictly fewer than `3 * T(n)` transitions for linked, finite chains with a signed I32 entry result. Each added call costs two source units and six transitions. The checked literal caller exceeds `2 * T(n)`. Progress comes from the existing registry execution proof. |

## Importing a verified scalar function

Import [`LeanC.Contracts`](../LeanC/Contracts.lean) for publication and [`LeanC.Library`](../LeanC/Library.lean) for registry composition. `Published.transport` carries a contract, including all extensions, to a position containing the same definition. `Published.importCall` recovers the registered implementation and the witnesses mapping converted arguments into its input domain. It proves existence of a verified call. The executable source definition still comes from the registry.

The caller proves the converted precondition, links and prices its operands, and shows that its context accepts costs within the advertised bounds. Work includes every argument, the published time and one dispatch. Reusable cells take the maximum across the arguments and the published memory. Extra resource requirements apply to the actual definition and invocation. The rule assumes each extension survives restriction to the caller's selected runs. Use `call_iff` to prove clauses directly on those runs when this assumption fails.

[Two U8 implementations](../Tests/TestLibraryContract.lean) charge two and three units. The same caller proof accepts 257 and rejects 256 because conversion gives 1 and 0 respectively. A two-unit publication limit excludes the second implementation. With a three-unit limit, both fit the same call bound of five work units and one cell. The test registers a new caller of the second function at its shifted slot and checks six units including return.

## Typed library imports

Import `LeanC.Contracts` and open `LeanC.Contracts.Scalar`. Each [`Import`](../LeanC/Contract/Imports.lean) carries parameter declarations, a result declaration and a specification indexed by both. Given keys of type `K`, requirements `req : K → Import` and positions `slot : K → Nat`, the client's premise is

```lean
Imports p req slot  -- ∀ i, Published p (slot i) (req i).spec
```

`Imports.reindex` selects, repeats or reorders bindings. `transport` carries them across equal lookups, including shifts under `prepend`. A different implementation must establish the required contract at its own position. If two keys share a slot, `Imports.alias` forces exact agreement of the declarations. For the same declarations, `Published.compatible` proves equal input domains and a common allowed result on each admitted tuple. These necessary conditions alone do not establish publication.

Program admission is separate. [`CFunc.VerifiedParameters.registry`](../LeanC/Contract/Scalar.lean) gives a one-function scalar registry when the program accepts the derived activation costs. Combining registries still requires [valid internal references and both budgets](roadmap.md#6-modules). In the [mixed-arity test](../Tests/TestImportBindings.lean), two binary projections pass the same signature and price checks. Their contracts distinguish them on the arguments `(1, 2)`. A unary and a binary requirement cannot share the same definition.

[The nested client](../Tests/TestMultiImport.lean) narrows a signed I32 literal to U8, applies a finite list of imported byte identities and widens the result to signed I32. Only a nonempty list requires a nonzero converted byte. The list records outer calls first, while evaluation starts at the innermost argument. For `d` calls the derived upper bound is `3 + 4 * d` work units and one reusable source cell. The two conversions and return cost three units together. Each call adds at most three for its body and one for dispatch. The cell bound measures expression storage and makes no claim about total stack usage.

[Two providers](../Tests/TestImportProviders.lean) independently implement identity directly or with an extra cast. A weaker nonzero guarantee admits a registered constant-two function and cannot establish the same result. [The delivery proof](../Tests/TestImportDelivery.lean) keeps the chosen slots, admitted costs and implementation proof together. For every provider choice the two-call example converts 257 to 1 and exits silently with 1. With no calls, 256 converts to zero and the program returns zero.

### Substitution by behavior

[`offered.Refines required writes`](../LeanC/Contract/Refinement.lean) means that every realization of the offered contract satisfies the required contract on the same runs, with the same write interpretation and derived bounds. The rule `of_permits` checks coverage of requested inputs, inclusion of permitted runs, both numerical bounds and every requested extension. A provider must still establish the offered contract for the actual body. A logical implication alone cannot authorize a call.

The domain matters. `Holds.covers` and `Holds.allowed` together fix the entire publication domain. Consequently refinement of a realized publication preserves that domain. A caller may use fewer inputs. [`VerifiedCall.refine_iff`](../LeanC/Contract/Substitution.lean) retains linkage, price coverage and admission while checking the requested extensions on the selected runs. A provider returning its first byte can return 2 somewhere in its domain. The call on `(1,2)` returns only 1, so the existential extension fails for that call.

[Two executable providers](../Tests/TestProviderBehavior.lean) occupy slot zero in separate checked registries. Both take two U8 values and return U8. Each activation costs two work units and two cells at every size. Extra prices coincide for models charging both parameter reads equally. [The caller proof](../Tests/TestProviderCaller.lean) keeps the typed call expression identical. Given linked and priced arguments, a common resource envelope and hereditary extensions, `accepts_iff` reduces admission to publication at the chosen slot and satisfaction of the precondition on the converted arguments.

| Required result | Returns first byte | Returns second byte |
|---|---|---|
| First byte for every input pair | Accepted | Rejected even for an invocation on `(1,1)` |
| Either input byte | Accepted | Accepted |

[The two delivered Clight programs](../Tests/TestProviderDelivery.lean) use their respective correct contracts. On `(1,2)` the signed entries exit silently with 1 and 2. Each source entry costs five work units and two cells, with three charges for dispatch and the two returns in the extra model. The existing lowering handles both. The [table writer test](../Tests/TestStatefulBinding.lean) also weakens an exact history to its length, retains a dependency extension and rejects a promise of no writes.

### Selecting a writer by contract

[`Writer.Published`](../LeanC/Contract/Provider.lean) checks the actual stored body at the requested slot. For each live scalar destination it uses `Holds` on the runs of that body restricted to the advertised input domain. `Published.refine` preserves the implementation and requires the new contract on the same runs. `Published.transport` allows a move to another slot if lookup preserves the definition.

For the forwarding requirement, `accepts_iff` reduces selection of a known body to these two proofs.

1. Every representable argument in the domain is stored and returned unchanged. The [writer semantics](../LeanC/Contract/WriteThrough.lean) identify the exact final contents and one write event, including the allocation, element and value.
2. The actual activation fits the required work and memory limits at every size. A six-unit implementation selected under a seven-unit cap still costs six at the call site.

`Writer.select` extracts the implementation from publication. The [source continuation](../LeanC/Contract/ContinuationSource.lean) consumes the resulting state of the selected provider. A writer specialized to 9 is sound for a client whose argument is always 9. [The test](../Tests/TestWriterSelection.lean) also rejects the proposition that the same definition forwards all bytes. The implementation's integer expression must be defined for every representable operand, even if a particular publication restricts its domain.

| Candidate for a call passing 9 | Work | Cells | Loads | Loads plus conversions | Admitted under a work cap of 7 |
|---|---:|---:|---:|---:|---|
| Store the argument | 7 | 2 | 2 | 2 | Yes |
| Store 9 after an explicit byte cast | 7 | 2 | 2 | 3 | Yes |
| Store 8 after the same cast | 7 | 2 | 2 | 3 | No |
| Store literal 9 | 6 | 2 | 2 | 2 | Yes |

The table counts the activation alone. The caller also pays for arguments and dispatch. If the context charges conversions, retaining the original two-unit quote for the cast implementation fails call coverage even with an overall cap of 1,000. The [linked comparison](../Tests/TestWriterSelectionLink.lean) uses the load and dispatch model. Both admitted images use the same caller code and return the original first byte after updating the second.

### Computing a client from bindings

A [`Binding p slot c`](../LeanC/Contract/Scalar.lean) carries the registered parameter body, its preparation and publication proofs and a selector. Given an admitted argument tuple, the selector returns an input for that body with exactly those arguments. `Published.hasBinding` proves existence using choice. To compute a client the provider supplies the selector as data. `Binding.transport` preserves it across equal lookups. `Binding.call` uses the original typed call constructor and `Binding.verify` checks its requirements, including additional resources and the restrictions on semantic extensions.

[The source builder](../Tests/TestImportBuilder.lean) supplies two such bindings. For the same two uses of the identity contract, the calculated work is 9, 10 or 11 depending on the providers. The common upper bound remains 11. [The delivery experiment](../Tests/TestImportMaterialization.lean) invokes `deliverInteger` on that checked source entry. `Entry.exits` characterizes every final trace and result. `Entry.inventory` identifies main in the actual program and proves that its calls are a permutation of the bound slots mapped to Clight identifiers, retaining repeats. [Measurements](program_as_proof_audit.md#building-and-lowering-a-library-client) separately check the expected inside-out order on the generated examples.

### Pricing a pointer call at its actual length

The [memchr registry experiment](../Tests/TestLibcRegistrySource.lean) connects a qualified source declaration to the [Clight caller proof](../Tests/TestLibcClient.lean) for arguments held in the registers selected by their source variables. The same `n` is the count argument, the slice length and the size used to price the source activation. Including the three variable reads and dispatch, the call fits `10n + 8` work units and four cells. The selected extra resource charges one unit per byte load and one for dispatch.

Two checks are necessary. With a quoted callee price `q`, the caller must fit `q + 1` in its extra allowance. The source activation must also fit `q`, so `n ≤ q`. The theorem `underquoted` shows that a zero quote can satisfy the ordinary expression proof and the external leaf's `Accounted` predicate at a positive length. Checking `coversCall` against the actual activation rejects it.

[The source rule](../LeanC/Contract/SizedCall.lean) changes the price for one use at a time. `CountAt` requires the selected argument to be the given U64 term and proves its value in the supplied environment. `SizedCall.Checked` selects that operand from the invocation and uses its value for all three caps. `checked_iff` retains the previous obligations and checks the activation charge under the added model. [A length-one regression](../Tests/TestAuditComposition.lean) rejects eight work units at every proposed size. The rule uses a single call occurrence and a call-free probe. Repricing the invocation leaves that probe's own charges unchanged. Nested or recursive calls require their own coverage evidence.

[Two uses of the same search slot](../Tests/TestLibcPrice.lean) show why the size belongs to the use. A single price high enough for the larger length overcharges the smaller one. `joint_iff` gives the exact limits for two supplied argument environments, including both dispatches. `repeated` proves the corresponding usage bounds for separately evaluated calls with discarded results. A program that changes the count register in between must also verify and pay for that change.

[The joint image](../Tests/TestLibcRegister.lean) uses the ordinary source lookup and Clight identifier mapping. Slot 0 selects `memcmp` and slot 1 selects `memchr`. Swapping their signatures fails. The [count proofs](../Tests/TestLibcRegisterCount.lean) read the third argument from the same temporary environment consumed by each call. For search and comparison respectively, admission with the stated work and cell caps requires the actual size and an extra allowance of at least `n + 1` and `2n + 1`.

[The successive-call proof](../Tests/TestLibcSequence.lean) runs one Clight statement that searches a prefix of length `n`, increments the same count register and searches the extended slice of length `n + 1`. Write `s = n + (n + 1)`. The source costs through the second return fit `20 + 10s` work, four scratch cells and `s + 2` load and dispatch charges. The target bound is `23 + 6s` transitions, 20 newly accessible bytes and zero retained. An empty prefix can miss while the extension hits. If the first search hits, a separate Clight expression reads and compares both returned bytes. The [guarded source caller](#using-the-returned-pointer) covers a single result. Comparing two saved results still needs a joint source proof.

### Publishing an outcome-dependent price

Can a caller pay for one invocation before it knows which path the provider will take? The [procedure rule](../LeanC/Procedure.lean) uses a finite nonempty set of possible outcomes at each input size. The body gives a charge for each outcome, including its own branch operations. The rule adds the return once per outcome and merges the resulting activation charges. Each registered function still has one price per size. A singleton family recovers the original charge unchanged.

[Resource models](../LeanC/Context.lean) distinguish the decision made by the running program from a static upper bound. A branch may charge a transition. A merge only needs to cover its two inputs. For example, two possible step bounds of 7 and 4 merge to 7, while adding a run-time test gives 8. The original laws only constrain the cost after selection. A model that assigns zero to selection and branching would satisfy those conditions while losing both incoming bounds. The new `SourceLaw.merge` proof rules this out for publication. [Least upper bounds](../LeanC/Contract/ProcedureCall.lean) additionally give an equivalence between checking a cap once and checking it on every outcome.

[Prepared procedures](../LeanC/Contract/Procedure.lean) cover the byte writers, the record consumer and compositions of compatible consumers. A procedure description alone cannot construct a function. The derivation fixes the original typed operands, context and activation prices. The consumer keeps every original path obligation and also checks the merged price. A context's arbitrary predicate on charges need not be closed under merging. [Registry insertion](../LeanC/Program.lean) requires the exact imported definitions. [Quoting the new provider](../LeanC/Contract/ProcedureCall.lean) preserves the prices of its own calls, including the move and fill at different lengths. This is a finite source calculation. The emitted function contains no enumeration of possible outcomes.

The [two-call example](../Examples/SourceRecord.lean) uses the same provider twice. The second count is the first return value. The actual first post-state supplies the next live prefix. [The Clight proof](../Examples/NativeRecord.lean) composes two calls against the recovered library, keeps the root live, and exhibits matching source executions on the same intermediate contents. It costs at most `48n + 234` Clight transitions and 44 additional peak bytes, with no retained bytes. This is a caller statement outside the six-function translation unit.

[The extension experiment](../Tests/TestProcedurePublication.lean) charges each dereference, including the destination of an assignment, and each dispatch. For an input of length `n`, the activation bound on a miss is `n + 1`. A hit at zero-based index `i` has bound `3n + 2 − i`. The least common bound on these charges is 1 for an empty slice and `3n + 2` otherwise. The caller adds one dispatch per invocation. With `[7,3,3]` and delimiters 7 then 3, the sizes are 3 and 2. The first use costs 12 and the second costs 9. Admission accepts a joint cap of 21 and rejects 20. The two calls fit `6n + 6` for all admitted inputs.

### Composing callable procedures

A procedure on a writable byte slice can return the length of a live prefix. Which state does the next call see? The [composition rule](../LeanC/Contract/ProcedureSequence.lean) takes the returned count and a slice witness from the first post-state. When the first call returns a count, the pointer stays in its original slot. When it returns the destination pointer, the count stays in its original slot. Each scalar operand can use the saved input and the count at that call. The count can shrink to zero or stay unchanged. The proof preserves the frame outside the original slice and concatenates histories in order. Reassociation of the same ordered behaviors preserves the full behavior. Refinement of either provider preserves the required composite behavior.

[The source constructor](../LeanC/Contract/Procedure.lean) takes two admitted invocations. Its base invocations are the count-returning record consumer and the pointer-returning fill operation. Every composition can in turn be used as an invocation. [The operand proof](../LeanC/Contract/ProcedurePairArguments.lean) connects the actual formal reads to the intermediate heap. [`Pair.costs_of_run`](../LeanC/Contract/ProcedurePricing.lean) recovers one intermediate count for both behaviors, the work and scratch proof, and the paths covered by the published extension price and the caller’s limit. [The tests](../Tests/TestProcedureSequence.lean) consume the delimiter 3 twice in `[7,3,3]`. The first call leaves a live prefix `[3]`. The second must return zero. Reversing the histories or retaining the stale result fails.

Use [`Invocation.thenLinear`](../LeanC/Contract/ProcedureComplexity.lean) for the linear-time, constant-scratch context. For other requirements, `Invocation.compose` takes evidence of [admission](../LeanC/Contract/ProcedurePair.lean) of both expressions, the two quotes, the whole body, the activation and the published price. [`LibraryRegistry.compose`](../LeanC/Contract/ProcedureRegistry.lean) derives the typed references from the actual lookups and installs the result in a library with that complexity requirement. Each occurrence must resolve to the requested definition, even if both refer to one slot.

[The example](../Examples/ProcedureComposition.lean) registers two new procedures. For input length `n`, the source and [Clight](../Examples/NativeProcedureComposition.lean) upper bounds include each enclosing call frame.

| Definition | Source work | Scratch cells | Clight transitions | Peak bytes |
|---|---:|---:|---:|---:|
| 5, record consumer | 52n + 60 | 13 | 24n + 114 | 44 |
| 6, calls 5 then 5 | 104n + 129 | 16 | 48n + 247 | 64 |
| 7, calls 6 then 5 | 156n + 198 | 19 | 72n + 380 | 84 |

Each [lowered body](../LeanC/Native/ProcedureSequence.lean) contains two direct calls. [The registry proof](../LeanC/Native/RegisteredProcedure.lean) resolves the dependencies in the actual linked program. The source history is a witness to the final result and contents. The Clight external trace is empty. The [C printer theorem](clight.md#six-function-library-image) still covers the original six functions.

### Binding a different scalar at each call

[`Procedure.Argument`](../LeanC/Contract/ProcedureArgument.lean) pairs a typed integer term with its evaluation proof over the initialized slots. The caller supplies a signed 32-bit input and a representable unsigned 64-bit count. The saved scalar remains available when the count slot receives the first return value. The second expression can combine them. Forwarding is the default for each call.

[The position check](../LeanC/Contract/SizedCall.lean) relates an integer evaluation to the actual operand in a heterogeneous tuple. It handles any admitted integer declaration. The size witness is its unsigned 64-bit specialization. [The continuation proof](../LeanC/Contract/ProcedureContinuation.lean) applies `bindArguments_iff` to the evaluated scalar and returned count together. It obtains the live bytes from the intermediate heap. [Negative tests](../Tests/TestProcedureArguments.lean) rule out using the old count in place of the new one and substituting another live allocation with identical bytes and length.

[The example](../Examples/BoundProcedure.lean) registers a procedure whose first call searches for 7. Its second delimiter is the saved scalar XOR the returned count converted to signed 32 bits. With input 1 and bytes `[7,3,3]`, the first call leaves `[3,3]` and returns 2. The second delimiter is 3. Using the stale count would give 2 and miss. [The source proof](../Tests/TestBoundProcedure.lean) establishes the result and counts the cast and XOR under an additional resource. [The linked Clight proof](../Tests/TestNativeBoundProcedure.lean) establishes return value 1 and the same final heap. This variant occupies slot 6 in a separate extension of the original library.

### Binding a returned pointer

What does the continuation know after a call writes to memory? [`Procedure.Route`](../LeanC/Contract/ProcedurePair.lean) indexes the first function reference by its return type. The count route replaces the unsigned length. The address route replaces the writable pointer and keeps the length. Each call evaluates its own signed scalar. [The Clight body](../LeanC/Native/ProcedureSequence.lean) makes the order explicit in two call statements. It relies on no evaluation order between C arguments.

The [fill adapter](../LeanC/Contract/FillSemantics.lean) presents an unchanged length to the prefix rule. [`Invocation.address_result`](../LeanC/Contract/ProcedureSemantics.lean) recovers the actual writer execution, its ordered stores and the destination it returned. [`Pair.checked_address`](../LeanC/Contract/ProcedurePairArguments.lean) ties that result to the second call’s pointer and obtains its bytes from the writer’s final state. `Pair.reject_address` excludes every different allocation or offset, even if the bytes agree.

[The construction](../Examples/WriterArgument.lean) uses `thenLinear` to call fill with 3 and then consume through the saved delimiter. The [source tests](../Tests/TestWriterArgument.lean) establish a miss on 7 and a first-byte hit on 3 after filling `[7,3,3]`. [`LibraryRegistry.procedureAtRun`](../LeanC/Native/RegisteredProcedure.lean) combines a source witness, determinism and the registered implementation to prove the returned length and final contents in [both linked runs](../Tests/TestNativeWriterArgument.lean).

Both routes currently take a writable pointer, a signed scalar and an unsigned count. The composite returns a count. Fill is the supported address provider. The arithmetic operands themselves are pure and call-free. Arbitrary parameter lists and results that designate a new allocation require further evidence about argument evaluation and lifetimes.

### Executable bounded traversals

[`CFunc.withTraversal`](../LeanC/Func.lean) stores a source operation and its admission for each size. [The operation](../LeanC/Traversal.lean) fixes the typed probe, public parameters, U64 count position, result and saved cells. The common scan and activation rules derive the bounds. The search body returns an optional index at source level. The implementation returns its corresponding live address or null. Comparison retains the first nonzero difference and returns zero on exhaustion.

The registry stores `Option (Nat → SourceCosts)`. For each executable definition, `CFunc.price` and `ProgramMeetsSpec.prices` take the size explicitly. The original five families have constant activation prices in a fixed model. [The accounting rule](../LeanC/Contract/SizedCall.lean) requires coverage at the given size through `AccountedAt`. Without a size witness, `Accounted` requires coverage for every size. A leaf still has no stored charge and cannot be an executable definition.

[The registered call rule](../LeanC/Contract/Traversal.lean) requires exact lookup, agreement with the call site and a checked invocation at the stored count position. It recovers the body's source contract, coverage and the registry price at that length. [The two tests](../Tests/TestLibcActivation.lean) recover `n` and `2n` byte loads from the checked program and identify the lowered functions in the joint image. [The implementation theorem](../LeanC/Native/Traversal.lean) checks each prototype and proves execution on valid inputs in any global environment.

[The substitution test](../Tests/TestLibcBody.lean) rules out two shortcuts. The raw comparison probe costs nine work units even at length zero, where the activation permits four. A measured return of zero passes signature, count, work, memory and extra price checks but fails executable admission. On single bytes 7 and 3 the specified difference is 4. Among today's executable cases the two linear work functions identify their respective traversals. This fact depends on the small set of constructors. The [counted publication rule](../LeanC/Contract/Counted.lean) instead uses exact lookup and refinement of the traversal contract. [Both clients](../Tests/TestCountedSubstitution.lean) retain the first-hit result while weakening the precise visit history to a length cap. The tests reject a comparison promising zero on unequal slices and a search promising no visits on a nonempty slice. The rule covers isolated calls with saved variable arguments.

### Which buffer did the caller pass?

[Argument binding](../LeanC/Contract/Arguments.lean) reads the variable slots of the original typed invocation. A frame gives each slot at most one value. A pointer supplies an allocation generation and a byte offset. The caller supplies the live heap, valid contents and an initialized slice at that address. Within that heap and those contents, `PointerAt.slice_unique` shows that two views of the same operand at equal length agree on every byte. Two operands may refer to overlapping slices.

[`Counted.VerifiedInvocation`](../LeanC/Contract/Counted.lean) ties the published behavior, arguments and existing `SizedCall.Checked` proof to the same call. For search the saved integer also supplies the initial needle. `guarantees` recovers a run at the actual entry and the price, work, scratch and additional resource bounds at the saved count. [The regression](../Tests/TestArgumentBinding.lean) keeps a two-byte search at 28 work units, four cells and three load and dispatch units. Even an identical copy of the bytes in a second live allocation fails admission. An empty slice one past the end succeeds.

[Clight preservation](../LeanC/Native/SavedArguments.lean) relates the source frame to one temporary environment. Under heap realization, a saved pointer matches another live address precisely when the allocation and offset agree. The [linked calls](../Tests/TestArgumentLowering.lean) also require the target memory to agree with the source contents. The proof of `realized_search` constructs that memory and a matching environment for the three live buffers. The search executes in the same environment that excludes the identical copy. Computed operands and effects between argument evaluations remain open.

### Using the returned pointer

[The source caller](../Tests/TestSearchSource.lean) saves the result of one `memchr` call in `p` and evaluates `!p ? 0 : (int)*(uint8_t *)p`. The [first-hit proof](../LeanC/Contract/SearchResult.lean) uses the required postcondition to identify the returned index. An initialized slice supplies the byte at that offset in the original allocation. The cast alone grants no access.

[The caller contract](../LeanC/Contract/SearchRead.lean) distinguishes the traversal's relative visits from the consumer's absolute offsets in that allocation. A null result selects the literal and the consumer records no read. A hit at index `i` records exactly `[start + i]`. A search for 256 can match a zero byte, so the result integer alone cannot tell which arm ran. A one-past input at length zero is admissible. Treating the one-past address as a hit fails.

[The source budget](../Tests/TestSearchBudget.lean) includes the arguments, one dispatch, the activation and the guarded expression. Its uniform caps are `10n + 15` work, four reusable cells and `n + 2` byte loads and dispatches combined. The existing caller register lies outside the scratch bound. Both arms share the same bound even when the input is empty. The work is in O(n) and the reusable space in O(1).

[The linked statement](../Tests/TestSearchLowering.lean) uses the saved result and the memory after the call. [The branch proof](../LeanC/Native/GuardedRead.lean) shows that the only successor on null assigns a literal. The statement takes at most `6n + 13` Clight transitions and needs at most 20 additional accessible bytes, with zero retained. The proof covers the linked statement on the current target. A stored caller and verified printing of the whole client remain open.

[The local binding experiment](backend_boundary.md#what-does-binding-buy-us) keeps the pointer in a fresh slot and adds the enclosing return. The same caller now requires eight cells and `10n + 16` work. Replacing the guarded read with a null test removes one possible load. [Both statement proofs](../Tests/TestSearchAgreement.lean) consume the same returned pointer.

[The function tests](../Tests/TestSearchFunction.lean) now obtain the parameters from a fresh frame and run through release and return in a library containing both traversals. The guarded read costs at most `6n + 17` transitions and the null test at most `6n + 16`. Each preserves old memory with at most 40 additional peak bytes and zero retained bytes. The internal read offsets remain source observations.

[Stored bindings](backend_boundary.md#what-survives-registration) retain both clients through source registry lookup. The [linked image](../Tests/TestSearchFunction.lean) derives the executable caller from that same registration. The input length governs its own price and the price of the search activation. One dispatch and up to `n` probe reads are charged in both cases. Only the guarded read reserves the extra consumer load.

[The post-state rule](../LeanC/Contract/LiveBinding.lean) characterizes the evidence needed to reuse the original contract on another valid heap. On a hit both consumers require the same live generation. A guarded read additionally requires the original value at the saved offset. [Changing another byte in the searched slice](../Tests/TestLiveBinding.lean) preserves the result even though the entire original slice no longer agrees. A miss does no load and needs no preserved byte. The theorem accounts for the consumer. An intervening effect must separately justify its transition and costs.

## From a registered function to a checked expression

Can a caller use a stronger contract without changing `CFunc` or `CExpr`? For the [registered table writer](../Tests/TestRegisteredContract.lean), a proof of `Publishes p slot ctx c` pairs a function satisfying `c` with equality to the definition at that slot. Given a successful lookup of a stored table body, `lookup_iff` proves that publishing the contract is equivalent to establishing it for that exact body. Lookup alone supplies no extra guarantees. One definition may satisfy several contracts.

The expression is `table[f()]`. The existing context supplies the typed function slot and resource requirements. The table is a mutable three-cell U16 array. The admissible inputs allow any valid contents with the first cell in the range 0 through 2. The caller uses the contract to prove that the returned index is in range and that the selected cell in the **updated** table equals the original first cell.

| Implementation of `f` | Writes in order | Result of the expression on `[2, 0, 1]` |
|---|---|---|
| Original | First cell to middle, then middle to last | 2 |
| Replacement | First cell to middle, then first to last | 2 |
| Rejected by the contract | Last cell to middle, then middle to last | 1 |

All three pass the existing program checks and have identical caller syntax. The first two satisfy the same six clauses and return dependency extension. The caller proof gives a bound of 17 work units and three cells. Transferring the dependency to the enclosing load requires a proof about the selected value in the resulting table. Knowing the index alone would leave that value unconstrained.

The [Clight experiment](../Tests/TestExpressionContract.lean) uses the existing single-callee image for each definition. Both accepted definitions give the same caller statement. Every matching execution satisfies the value and final table guarantees within 13 Clight transitions, with an empty event trace, the actual stores and zero additional accessible bytes. The third image executes that same statement with a different result. These are statement proofs in linked images. General expression substitution and preservation in larger programs remain open.

## Which guarantees transfer?

The [shared contract](../LeanC/Contract.lean) gives a run five components. These are its typed input, initial state, result, final state and history. Each family fixes the meaning of a write, the actual runs and the source charges. `Holds` checks coverage of the admitted domain, the six clauses and the requested extensions. It describes completed runs. The existing source rules still have to establish definedness, compute the charges and supply evidence of termination where promised. A skipped branch can have an empty domain. Publishing a function still requires an inhabited domain.

The [table equivalence](../Tests/TestUnifiedTable.lean) proves that the shared judgment together with source admission, context resources, valid inputs and nonempty domain recovers the original prototype in both directions, including every extension. This leaves the existing `CFunc` and `CExpr` declarations unchanged.

Three separate questions determine whether an extension transfers.

| Where the clause is used | Proof required | Checked example |
|---|---|---|
| [At a call](../Tests/TestContractRegistry.lean) | Show that the clause holds on the subset of runs selected by the converted arguments. A clause preserved under all restrictions is called hereditary here. | A nonzero U8 identity rejects the argument 256 after conversion. Calling with 257 selects 1. Determinism survives, while the possibility of returning 2 disappears. A postcondition that fixes the result gives equal returns across registered implementations on equal converted inputs. |
| [In a larger expression](../Tests/TestContractComposition.lean) | Show that the clause holds after sequencing in the intermediate state and combining histories. Prove the next precondition and definedness of the operator. | Deterministic return values alone can hide different intermediate states that a later read distinguishes. Determinism of the whole run composes. The shared rule covers ordered integer operations with reusable scratch space. The ternary proof connects it to actual `Control.EvalIn` and recovers `Control.Prepared` with the required resource evidence. |
| [After lowering](../Tests/TestContractPreservation.lean) | Identify which source observations the target preserves. A clause can be recovered from those observations alone exactly when it agrees on all behaviors with identical observations. | For table functions the observed Clight calls match the source on entry contents, return value, final contents and external trace. The return dependency survives. Reversing two independent writes preserves those observations, so they cannot establish write order. |

The [context experiment](../Tests/TestContractContext.lean) connects these questions to construction. The existing resource traversal counts every destination in a straight-line copy history, including writes that leave values unchanged. Adding a write cap through `ScopedDraft.limiting` is equivalent to keeping the previous preparation and adding the corresponding history clause on an inhabited, checked domain. For **any** registered implementation of the two-copy contract, `published_limits` proves that the caller's subscript is admitted exactly when the caps allow 17 work units, three cells and two writes. The write count alone cannot guarantee which entry cell determines the return.

### Reusing selected observations

Choose a function `view` of a completed run. The [observation rule](../LeanC/Contract/Observation.lean) keeps the input and initial state and records which values of `view` occur. If the contract's pointwise clauses determine that value at each entry, coverage forces every satisfying implementation to realize exactly the permitted observations. A caller can then prove any clause about those observations once, even one requiring a witness. Each replacement must still meet its context's resource requirements. For an inhabited contract with no extensions, `Holds.determines_iff` proves necessity as well when quantifying over all abstract satisfying behaviors. Some of those behaviors may lack executable implementations.

[The tests](../Tests/TestEffectObservations.lean) distinguish what a client sees from hidden effects. Two address implementations agree on the address and selector cell but can write once or twice. A same-size resize must realize a grant and retirement even when the live cell count stays fixed. For two registered table reads, `Sequence.exact_observations` transfers the result and middle cell when several histories are permitted. These are source statements. Each target still needs its own proof connecting the observed data to execution.

### Proving a clause for a sequence

The [sequence rules](../LeanC/Contract/Sequence.lean) in `LeanC.Contracts.Sequence` let a caller check a clause once for all replacements when the following conditions hold. For two ordered integer computations, form the set of runs each contract permits using its precondition, postcondition, write permissions and history predicate. Compose the two sets at equal intermediate states and concatenate the histories. This can overestimate the possible runs because it drops restrictions that relate multiple runs.

- `inclusion_iff` shows that a clause transfers under arbitrary shrinking of the two sets exactly when it is hereditary. Prove it on the composed set. The operands can have different guarantees.
- `exact_join` gives a sufficient condition for **every** clause. The first postcondition must establish the second precondition. If the composed specification allows at most one complete run per admitted entry, coverage forces that run to occur. This also supports clauses demanding that a particular outcome be possible.
- `satisfies_iff` checks the actual joined runs and the existing `SequenceProof` when the next precondition follows. The memory rule assumes reusable scratch. `CExpr.SequenceProof.limit_substitute` uses the resource model's sequencing law to accept cheaper replacements under a new limit. The earlier context must still admit the pair. For a registered table read, [`CExpr.VerifiedTableRead.limiting_iff`](../LeanC/Contract/TableRead.lean) requires the invocation price to cover the body and the new limit to cover both the call and the read.

In the [two-read example](../Tests/TestSequenceExtensions.lean), the caller requires exactly four writes to the same destination and the existence of a run returning zero with that history. Each read performs only two writes. Under the existing 34-work-unit and three-cell budget, the extra write cap must be at least two for a single read and four for the pair.

## Stateful contracts across calls

Use [`LeanC.Contracts`](../LeanC/Contracts.lean) to establish the source obligations. Import [`LeanC.Native.Contracts`](../LeanC/Native/Contracts.lean) for the Clight proofs below.

**How does a client compute a stateful call?** [`CFunc.VerifiedSteps.Published.resolve`](../LeanC/Contract/TableBinding.lean) inspects the actual registered function. The stored table body already acts on all input contents, so resolving it produces a typed `Copy.Producer` without an extra input selector. `read_iff` checks the actual charges and the requested extensions on the loaded result. `read` derives sufficient resource bounds from the provider's advertised contract.

[Two providers](../Tests/TestStatefulBinding.lean) give the same read expression and preserve the dependency on the first cell. For the original provider the exact admission thresholds are 17 work units and three source cells. An incompatible definition at the old slot fails after prepending a module. Another test rejects a dependency that holds for the writer's return but fails for the subsequent load, regardless of the budget. [Delivery](../Tests/TestStatefulBindingDelivery.lean) uses the single-writer image and proves the read value, the two ordered destinations, a silent trace and a bound of 13 Clight transitions. It does not link the larger source registry's mutable storage.

**Which state establishes the next precondition?** The [argument proof](../LeanC/Contract/TableArguments.lean) covers a finite list of fixed-width integer arguments produced by calls on one mutable table. At each position, a caller-supplied invariant must imply the next precondition. The producer's postcondition and frame must establish the converted argument and the next invariant. Induction then determines the complete tuple and final invariant, including repeated use of one producer. The [Clight dispatch proof](../LeanC/Native/Contract/TableArguments.lean) preserves the caller's saved temporaries.

In the [linked test](../Tests/TestStatefulComposition.lean) the initial table is `[2,0,1]`. The second writer requires the middle and first cells to agree. Either of two implementations of the first writer establishes this condition. Both give the same consumer expression the arguments `[2,2]`, so it returns 4. The source budgets of 34 work units and three cells suffice for both. This substitution theorem uses numerical limits. Other resource models still require their own admission evidence.

**What if a replacement initializes more cells?** With [`Contracts.Pointer.substitute`](../LeanC/Contract/Pointer.lean), the caller proves once that the pointer's postcondition and frame establish the contents needed by the value operand. `strengthen` proves that learning more cell values preserves that operand's result and ordered destinations. The [dispatch proof](../LeanC/Native/Contract/Pointer.lean) uses the saved address after the value operand overwrites the selector. In the [replacement example](../Tests/TestPointerSubstitution.lean) both pointers satisfy the same specification. The enclosing work changes from 35 to 46 units, both need two scratch cells, and the additional count of stores, returns, dispatches and pointer additions changes from 12 to 16. The old work budget rejects the replacement. This covers one live root and a single fixed-width writer. The destination list here is a source observation.

**Can the caller budget once?** [`Pointer.invocation_resources`](../LeanC/Contract/Pointer.lean) combines the pointer contract's upper bounds with the derived cost of the value operand, writer and dispatch. `Pointer.limit_invocation` adds a resource to an already admitted call given an upper bound for the pointer under that model. In the [uniform budget test](../Tests/TestPointerBudget.lean) the pointer specification allows 23 work units and two cells. Given an additional pointer price of at most eight, the full call fits for every qualifying replacement exactly when the caller allows at least 46 work units, two scratch cells and 16 counted operations. The more expensive replacement witnesses necessity.

**Can the caller derive all six clauses?** In the [invocation experiment](../Tests/TestPointerContractComposition.lean), the address contract and frame must imply the chosen destination and all contents required by the fixed value operand. The caller also proves joint resource admission and coverage of the writer. The enclosing contract specifies the return, known final cells, untouched locations and the ordered concatenation of address writes, value writes and the final store. It computes the time and memory bounds from those components.

An extra clause that survives restriction to any subset of runs can be proved once on all permitted runs. Both replacements meet the resulting requirement that equal payloads yield equal results. Only the original meets an extension requiring exactly three writes. [The linked test](../Tests/TestPointerInvocationHistory.lean) recovers the complete list from the same Clight execution that returns the payload. For selector `s`, the original writes `[0,0,s]` and the replacement writes `[0,s,0,s]`. These are internal assignments. Both external event traces are empty.

**Which extensions survive lowering?** For the single-root writer family with integer results, [the complete-path experiment](../Tests/TestPointerExtensionTransport.lean) decodes the return temporary, ordered assignment destinations and partial final heap. It reads written cells from the final memory and retains the initial description elsewhere. Untouched unknown cells stay unknown. This decoding uses no expected result or log.

At any [boundary that cannot be revisited](../Tests/TestCallerBoundary.lean), every path to that boundary has one such decoding, and coverage realizes every source run. This includes `Kstop` and an entry caller about to return the expression's result slot. The guarantee ends before the return executes. An actual three-step loop reaches the same state again, so arbitrary looping callers need the original segment or another proof of first completion. The two sets are equal. Consequently `satisfies_iff` transports the full judgment, including any clause that compares several runs. `extension_iff` also applies to existential clauses. The source charges and the target execution budget retain their original units.

The permitted set can be larger than either implementation's actual set. For example, “some run writes a number of times other than three” holds on the permitted set and on the four-write replacement. It fails on the original. This is why the rule from a larger permitted set uses closure under restriction.

**What can the caller infer from a returned index?** The [propagation proof](../LeanC/Contract/TableRead.lean) projects a callee run by restricting the input domain and replacing the index with the value at that index in the updated table. For any clause Q about this set of read results, `request_iff` gives the exact equivalent request on the callee. Apply Q to the projected set of callee runs. This works for clauses comparing several executions. `propagation_iff` keeps every extension, checks the call price against the body and retains separate admission for the invocation and enclosing read.

In the [counterexample](../Tests/TestContractPropagation.lean), take `[1,0,1]` and `[1,2,1]`. The writer copies the first cell into the last and returns 1 on both. Its write history is identical. The two reads return 0 and 2. Dependence on just the first cell is hereditary under restriction to fewer runs, yet fails here even on the original domain because the observation changed.

**Which writes did Clight execute?** The [history proof](../LeanC/Native/Contract/WriteHistory.lean) uses the actual assignment states, resolved lvalues, byte offsets and successor memories. For any admitted straight-line table writer the decoded complete calls in its single-callee image give exactly the source runs, including ordered destinations. [Two self-copies](../Tests/TestWriteHistory.lean) leave the table unchanged and record the destination twice. Reversing independent assignments changes this history even when the return, final table and external trace coincide.

The same rule isolates an invocation ending at `Kstop` or returning to its caller through `Kcall`. [`Nested`](../LeanC/Native/Contract/Nested.lean) identifies the saved caller frame at dispatch. The first return from that frame ends the segment. `Nested.append_iff` proves that later caller steps, even another call to the same writer, preserve the first invocation's exact list of destinations.

For `table[f()]`, [`CExpr.VerifiedTableRead.implements`](../LeanC/Native/Contract/TableRead.lean) relates the loaded result, final table and ordered writes to **one execution of the delivered statement** in the existing single-callee image. The external trace is empty. With w copies the bound is 3w + 7 Clight transitions. The [projected read](../Tests/TestProjectedRead.lean) checks the two distinct loads above. The [two-call test](../Tests/TestNestedHistory.lean) runs the same read twice from initialized memory and recovers two writes per invocation even though all four stores leave the table unchanged. The pair costs 34 LeanC work units and peaks at three source cells.

**Which writes belong to each argument?** [Arguments.executeRecorded](../LeanC/Native/Arguments.lean) retains the actual Clight steps for each operand. [The history rule](../LeanC/Native/Contract/ArgumentHistory.lean) uses that evidence for finite lists of parameterless straight-line table producers, including repeated positions. The [linked examples](../Tests/TestArgumentHistoryClient.lean) both return 2 from the initializer `[2,0,1]`. Reusing the same producer gives `[[last,middle],[last,middle]]`. Selecting two different producers gives `[[last,middle],[last]]`. The first return and the next two caller transitions determine the next argument's history. The existing transition budget excludes a later resumption. For these straight-line producers, `Traced.position` recovers the log at each position and `Traced.unique` proves uniqueness at a given arity. Without arity, [each prefix qualifies](../Tests/TestArgumentHistory.lean). The second example rejects `[[last],[middle,last]]` even though concatenating the lists gives the same three writes.

**What changes with nested calls?** [The continuation experiment](../Tests/TestNestedArgumentHistory.lean) shows why the first return can stop too early. The first drop in call depth resumes the saved caller, even if the producer contains other calls. For a direct call this matches the recorded argument boundary exactly when the argument stops on that resumption. [The nested write proof](../Tests/TestNestedWriteSegments.lean) gives a sufficient condition. The direct-call producer must preserve its return frame and establish the ordinary argument result and the assignment list together. `Arguments.executeObserved` retains both on the same path. With the arity fixed, the observed lists are then unique. The step cap can have slack. The linked trial checks the producer call in isolation.

**Which allocation history is available?** The [allocation rules](../LeanC/Contract/Allocation.lean) derive the shared judgment from the existing preparations for fresh allocation, resize and release. A grant records the new generation and a successful resize retires the old one. A refusal preserves metadata. [Replacing one cell by one cell](../Tests/TestAllocationContract.lean) requires a reservation despite zero net growth. The [Clight contract](../LeanC/Native/Contract/Allocation.lean) establishes the peak increase in accessible bytes on grants and guard refusals and observes a standalone release at the actual return from `free`. The [resize proof](../LeanC/Native/Contract/Resize.lean) also identifies the ordered byte copies between the allocation and release.

## When time proves termination

Fix an admitted input and a matching initial state. Suppose every finite execution prefix has length at most `T(n)`, where length counts transitions. If a reachable state has no valid exit, require a next step. At length `T(n)` a further step would violate the bound. Induction on the remaining allowance proves that every execution reaches a valid exit. The argument also covers nondeterministic choices because the bound and the progress condition hold after **every** possible step.

[The checked equivalence](../Tests/TestTimeBound.lean) uses Clight's actual histories and LeanC's [inductive total correctness judgment](../LeanC/Native/Resources.lean). For arbitrary history predicate Q and finite cap, bounded total correctness is equivalent to both of the following holding on every prefix.

1. Its length is at most the cap.
2. Its endpoint is a final state satisfying Q, or a transition is possible.

A stuck nonfinal state can satisfy a zero-step cap. The test exhibits a Clight return state with an undefined value where an integer exit is required. Conversely, a bound checked only on completed executions makes no assertion about an infinite loop. Neither example requires adding an independent termination clause when the time guarantee already gives the induction measure and the semantics supplies progress.

**Which clock?** LeanC charges [source operations](../LeanC/ExprUsage.lean). A Clight step can evaluate an entire expression, and administrative steps can consume no source work. [`work_implies_total`](../Tests/TestTimeBound.lean) gives a sufficient condition. For this implementation and input, prove a finite bound on prefix length whenever the prefix's work fits `T(n)`. For example, a bound of `a * T(n) + b` on transitions suffices. This bridge is a hypothesis of the theorem. The current source usage relation alone does not establish it. An asymptotic upper bound alone also leaves sizes below its threshold to justify.

Two checked examples separate the obligations.

- [Division by zero](../Examples/AllocationOperands.lean#L237) fits a constant source work and memory budget. The body constructor rejects it because no defined result exists. The same division is admissible in a skipped operand.
- In the [C file experiment](../Tests/TestPrinterBytes.lean), both implementations return 3 silently and preserve memory. The same source computation takes two transitions in the delivered Clight program and four after the candidate translation. The [four-step lower bound](../Tests/TestPrinterLowerBound.lean) holds for all translated internal entries that exit with an integer. A promise of two transitions fails even though both programs terminate.

## What the program must establish

For each intended input, establish initial-state existence and the entry precondition. Every allowed initial state and execution must satisfy the contract. Show that reachable operations are defined and preserve the relevant invariants. For a write restriction, identify which accesses the semantics records or use a separate proof of the writes. A postcondition on the final heap alone cannot supply a write history. State which external functions, allocator behavior, target properties and other environmental assumptions the proof relies on. Prove exact linkage and preservation through each translation for which a guarantee is claimed.

A weak specification can still leave the intended computation unconstrained. For example, a sorting contract requiring only an ordered result admits a constant array. Requiring a permutation of the input rules that out. A service intended to run indefinitely needs a different claim, such as a progress condition and a finite bound per request under stated assumptions about incoming events.

## Established results and LeanC's open question

- The [JML Reference Manual, chapter 8](https://www.openjml.org/documentation/JML_Reference_Manual.pdf#page=122) brings five of the six ideas together in method contracts with `requires`, `ensures`, `assignable`, `duration` and `working_space`. It also specifies divergence separately. Deriving termination from the time clause in LeanC depends on the prefix and progress argument above.
- [Hoare, *An Axiomatic Basis for Computer Programming*](https://sites.cs.ucsb.edu/~kemm/courses/cs266/acmhoare69.pdf) develops reasoning with assertions before and after commands. [ACSL, sections 2.3, 2.5 and 2.7](https://www.frama-c.com/download/acsl_1.10.pdf) gives C contracts with termination, frame, allocation and lifetime clauses.
- [Reynolds, *An Overview of Separation Logic*](https://www.cs.cmu.edu/afs/cs/user/jcr/ftp/seplogoverview.pdf) explains local reasoning about mutable storage. [Verifiable C](https://vst.cs.princeton.edu/veric/) connects a program logic for C to CompCert's operational semantics.
- [Malecha, Morrisett and Wisnesky, *Trace-based verification of imperative programs with I/O*](https://www.sciencedirect.com/science/article/pii/S0747717110001343) extend Hoare logic with event traces for reasoning about interaction protocols.
- [Mével, Jourdan and Pottier, *Time Credits and Time Receipts in Iris*](https://link.springer.com/chapter/10.1007/978-3-030-17184-1_1) use credits consumed by execution steps to prove upper bounds. [*Transfinite Iris*](https://cs.au.dk/~birke/papers/2021-pldi-transfinite-iris-final.pdf#page=10) explains how termination can hold even when a single uniform finite budget is unavailable.
- [Moine, Charguéraud and Pottier, *A High-Level Separation Logic for Heap Space under Garbage Collection*](https://popl23.sigplan.org/details/POPL-2023-popl-research-papers/25/A-High-Level-Separation-Logic-for-Heap-Space-under-Garbage-Collection) use space credits under garbage collection. For LeanC, reuse of heap space must follow from the rules for explicit release and resize.
- [CompCert's whole-program behaviors](https://compcert.org/doc/html/compcert.common.Behaviors.html) distinguish termination, silent divergence after a finite trace, ongoing interaction and going wrong. This distinction matters when choosing what successful execution means.

The open LeanC question is how to derive these obligations from the same construction, including nested effects and all requested resource models, then transport them to the exact linked code. The [five checks](roadmap.md#five-construction-and-delivery-checks) give current evidence and its limits.
