# Computational complexity and publication artifacts

LeanC can already express a claim of the form “this resource function grows at most as fast as this representative.” That is a useful component of an algorithm paper. A theory of computational complexity also needs to say **which problem is being solved, by which model, over which inputs and with which quantifiers**. Extending a list of growth rates alone cannot express those statements. The long-term aim is to formalize contributions across the discipline and release executable constructions from a paper as production code at publication time when their target and proofs are available.

[The structural integrity audit](structural_integrity.md) tests which quantities the device query measures, why fixed prices lose frame and lifetime information, and when two additional numerical limits give sharp bounds on the same scan.

## Resources at expression construction

[The project intent](ideas.md#computational-complexity-belongs-to-leanc) requires **time and memory for every certified expression**. Additional resources come from the context. The author states the input domain, size measure and units. Constructors compose the bounds before lowering. A change in the number of Clight statements must leave the standard LeanC cost unchanged for the same expression and contracts.

[The generic traversal](../LeanC/ExprResource.lean) takes an operation charge and the existing `CResource` instance. It applies `seqCombine` to operands in order and `branchCombine` to alternatives. `CExpr.standard` proves that the two standard instances reproduce LeanC's cost functions for every expression and input size. `CExpr.costs_get` proves the two projections and preservation of the caller's other entries. An extension still needs to justify the meaning of its charges and composition laws.

[Nested fields](../LeanC/FieldConstruction.lean) charge the variable and each field selection. [Array reads](../LeanC/ArrayConstruction.lean) add the indexing operation and, for a computed index, the cost of its expression. [Integer assignments](../LeanC/ScalarConstruction.lean) use the same rule for indirect destinations and packed members. They charge both operands and the store. The [nested write and read](../Examples/NativeUpdates.lean) also require a zero-event bound. Their constant scratch space assumes that the 16-byte local already exists. The enclosing computation must account for the local and its initialization.

[Sequential source proofs](../LeanC/OperationSequence.lean) use `CResource.seqCombine` on the actual operation charges. Work adds and reusable scratch takes a maximum. Each component must satisfy its own requirement and the pair must satisfy the combined requirement. Two constant work and scratch proofs compose automatically. This rule measures reusable storage. A retained allocation also needs [live storage accounting](allocation_contract.md#resource-proofs-before-lowering).

**Static publication.** [Finite alternatives](function_contracts.md#publishing-an-outcome-dependent-price) use `CResource.merge`. It defaults to `branchCombine` for models that use the same bound for both operations. Override it when the branch adds a decision charge. Resource authors now supply `SourceLaw.merge`, proving that each input is covered by the merged bound. Existing `SourceLaw` definitions need this additional field. A model without a common bound for two charges cannot justify a single published price for arbitrary finite alternatives.

**A count returned by a call.** For [two calls on a live prefix](function_contracts.md#composing-callable-procedures), the second activation is priced at the returned length `k ≤ n`. [`Pair.limiting_iff`](../LeanC/Contract/ProcedurePricing.lean) gives the exact obligations when adding an extension. An arbitrary model can charge a shorter prefix more. If merge computes a least upper bound and the second price at `n` covers every smaller price, `Pair.full_iff` reduces the uniform cap proof to the unchanged-length case. [Counting dereferences and dispatches](../Tests/TestProcedureComposition.lean) gives a tight published bound of 4 at zero and `6n + 6` for positive lengths. At three bytes each call fits a cap of 23, while the complete callable pair needs 24.

**Computed call operands.** The [source pair](../LeanC/Contract/ProcedurePair.lean) adds both scalar expression costs to the two provider bounds, plus seven units for four pointer and count reads, two dispatches and the return. The standard peak is the larger provider peak plus three live parameter cells. [The saved scalar example](../Examples/BoundProcedure.lean) costs `104n + 131` work and 16 cells. Its first literal is free in the standard model and its second argument reads two variables, converts the count and combines the values. Forwarding twice costs `104n + 129` and fails to cover this body. Clight evaluates a pure expression within a transition, so the target transition count need not grow with the source work.

**A writer as an argument.** The [fill and consume example](../Examples/WriterArgument.lean) supplies the second call’s pointer and preserves the count. The same composition rule derives `61n + 71` work and 16 cells. For the extension counting dereferences and dispatches, [the registry test](../Tests/TestWriterPricing.lean) proves that a cap suffices exactly when it covers 3 at zero and `4n + 4` otherwise. Fill contributes `n`, the two outer calls contribute 2 and the consumer contributes 1 or `3n + 2`. The general price covers all prefix lengths up to `n`. For this monotone model, the full-length case suffices.

**When does one check suffice for an extra resource?** [`SourceLaw.joint_implies_parts_iff`](../LeanC/Contract/Sequence.lean) proves that a bound on a sequence implies both component bounds for all charges exactly when combining any charge with zero on either side covers that charge. The sequencing law then extends the result to any partner. `CExpr.SequenceProof.one_check` applies this to an already admitted pair, including assignments. A [model that keeps only the last operation's value](../Tests/TestSequenceExtensions.lean) satisfies the existing resource laws and fails this test. The pair `(1, 0)` meets a zero cap while its first operation exceeds it. A call still needs separate evidence that its price covers the registered body.

For the [nested byte assignment](../Examples/SourceStore.lean), the address costs four units, the U64 input and conversion cost two, and the write costs one. Recomputing the location for the read costs four more. Lean proves that a work limit of seven accepts each operation separately and that the pair requires at least eleven in this model. [The target proof](../Examples/NativeStore.lean) also checks the combined event limit.

[Two calls in a store](../Examples/SourceDoubleCall.lean) require 19 work units. Computing the location costs twelve, the value call costs five, and the narrowing conversion and store cost one each. The reload costs another twelve. `Examples.DoubleCall.fits_iff` proves that the combined operation is admissible exactly when the budget allows at least 31 work units and one reusable cell. The array already exists at entry. The same pair of calls in a sum costs 13 LeanC work units. [The Clight proof](../Examples/NativeDoubleCall.lean) bounds both the sum and the store by 19 transitions each.

For [a call in the address](../Examples/SourceCallStore.lean), computing and dereferencing the pointer costs twelve units. The checked right operand costs two more and the write costs one. A reload computes the address again. `Examples.HeapCall.pair_fits_iff` proves that the combined construction requires at least 27 work units and one reusable cell. A 26-unit budget fails even if each part fits on its own. [The execution theorem](../Examples/NativeCallStore.lean) accounts separately for the two eight-byte parameter frames. Each is released before the next operation.

[Computed pointers](../LeanC/PointerConstruction.lean) charge the base, each displacement and the requested operation in LeanC. A store includes its right operand. The [source example](../Examples/SourcePointers.lean) proves constant work and reusable storage for each of three operations on an existing array. The array itself grows with the count. Its creation and release belong to the enclosing computation. Constructing a witness for the [input memory](../LeanC/Native/HeapCoverage.lean) adds no operations to the generated access.

[Allocation and resize](allocation_contract.md#resource-proofs-before-lowering) use [storage composition](../LeanC/Storage.lean) for both peak and retained cells. The previous heap stays live during copying. A successful resize needs additional cells for the entire new allocation even when the final heap shrinks. The [source constructors](../LeanC/AllocationConstruction.lean) accept a size measure and a capacity function with a proof covering every granted request. A constant capacity yields constant bounds for these fixed pure operands.

[Source path costs](../LeanC/ExprUsage.lean) describe pairs of work and peak reusable cells. `CExpr.resource_fits` proves that the relation is inhabited and both projections bound every modeled path, for every input size. It conservatively allows either branch and permits a logical right operand to be skipped. [Integer control](../LeanC/ControlUsage.lean) refines the choices using the existing guard evaluations. [Guarded division](../Examples/AllocationOperands.lean) uses exactly two source units at zero and five otherwise. [The delivered statement](../Examples/NativeControl.lean) takes two or three Clight steps respectively. [Floating conditional paths](../LeanC/FloatControl.lean) use those same guards and charge only the selected arm. A path in the general cost model alone says nothing about the definedness of a value.

[Construction](../LeanC/Construction.lean) uses `ScopedDraft.requiring` to add a predicate on the two source costs. Adding a requirement preserves existing ones. `CExpr.ResourceProof` includes the proof of that predicate and the bound for every modeled path. The `sourceResources` tactic term derives both bounds and proves constant growth when the charges reduce to constants for all sizes. `constructConstantI32` works for an arbitrary expression given its source derivations. [Checked scalars](../LeanC/ScalarConstruction.lean) have one exact charge at every size. [Pure control](../LeanC/ControlConstruction.lean) can follow different paths on different inputs. Both families and floating-point control have a `prepareConstant` theorem for constant work and zero reusable scratch cells. The bound excludes the storage of the inputs. New growth arguments can use the existing `CostSpec` interface. The `CExpr.complexity` theorem gives two uniform multipliers for all paths and sizes. A missing proof prevents a certificate in that context, even if the proposed target postcondition is trivial.

[The program constructor](../LeanC/Program.lean) also checks a requested predicate on the maxima of the registered function contracts. `ProgramMeetsSpec.usage` transfers these concrete bounds to every modeled path of each registered function. [The arithmetic program](../Tests/TestProgram.lean) requests constant time and memory. Lean discharges those two obligations automatically. Requiring zero work instead makes its `ProgramMeetsSpec` impossible. For [`CFunc.withBody`](../LeanC/Func.lean), `bodyTime` and `bodyMem` cover the expression. `declaredTime` includes the return. `declaredMem` adds one live cell per parameter. [`CFunc.return_usage`](../LeanC/CallUsage.lean) carries the same distinction through each path. The caller separately pays for the converted arguments and dispatch. An external assumption or `measureFunc` suffices for analysis but cannot supply an executable program. [The rejected division](../Examples/AllocationOperands.lean) has constant time and memory yet lacks a defined result.

[The activation proof](../LeanC/CallUsage.lean#L65) distinguishes the cost of the selected path from a bound that covers every input. In [the guarded activation](../Examples/AllocationOperands.lean#L122) for `n && (n / n)`, the expression costs two work units at zero and five otherwise. Returning adds one, so six units and one live parameter cell cover every admitted input. The proof derives the path from the existing evaluation judgment. The generic usage relation can also contain costs of other paths.

The [three-function example](../Examples/AllocationOperands.lean#L296) checks the full registry before requesting code. Its selected entry needs one work unit. A different slot needs three. Lean proves that the program requires at least three units and zero scratch cells suffice. The [delivered Clight execution](../Examples/NativeControl.lean#L175) from the selected entry takes two transitions and gains no live bytes. Both statements hold for the same construction. [Program proof](clight.md#closed-expression-registries)

A [caller of the first slot](../Examples/AllocationOperands.lean#L336) requires a bound of four units, including dispatch. [The selected path](../Examples/AllocationOperands.lean#L357) through `0 && (1 / 0)` costs one for the expression, one for return and one for dispatch. The uniform charge still covers the more expensive alternative. The registry derives the callee’s price under the supplied resource model. For a model that counts returns and dispatches, [two units are necessary and sufficient](../Examples/SourceCall.lean#L617). [Setting the callee price to zero](../Examples/SourceCall.lean#L624) fails for every outer cap. This calculation uses the absence of nested calls in the body selected by the caller. [The call theorem](clight.md#calling-a-registered-expression) counts Clight transitions separately.

[Storing the caller](clight.md#a-stored-caller-as-the-program-entry) adds its own return. [The example](../Examples/AllocationOperands.lean#L384) needs a uniform bound of five work units, with four on the selected path. Three visible global function declarations add zero live parameter cells. [A four-unit caller budget](../Examples/AllocationOperands.lean#L392) covers the invocation alone. Even when the caller allows five, [a program budget of three](../Examples/AllocationOperands.lean#L401) still prevents admission. [`envelope`](../LeanC/Program.lean#L1228) proves the new maxima from the previous registry and the caller.

For an additional resource, [`Entry.limiting_iff`](../LeanC/Program.lean#L1264) requires the bound for the invocation and for its complete activation. The library cannot assume that adding a return increases every user-defined resource. [One dispatch and two returns](../Examples/SourceCall.lean#L639) require exactly three units in the example count model. [`stored_price`](../LeanC/Program.lean#L1200) proves that charging the stored function from its actual definition gives the same result as using the checked registry prices.

[The source-only example](../Examples/SourceComplexity.lean) proves that `a + f(x)` for variable operands takes `T_f(n) + 4` units under the declared contract. The four units cover two variable reads, dispatch and addition. Any growth bound for `T_f` carries over to the expression. With a linear leaf contract charging `n` units and two reusable cells, `f(f(x))` has a bound of `2n + 3` units and two cells. The selected `ExactCount` resource also counts two invocation sites. Both calls use the enclosing size. `nested_path` exhibits a path allowed by those contracts and `nested_rejected` proves that no constant bound suffices. This is a conclusion about the contract. An implementation with a tighter proved contract could qualify. [The call rule](../LeanC/CallUsage.lean) also covers a stored function body and a change of size justified by inequalities for time and storage. `wrapper_path` applies that rule to a smaller argument.

[LeanC source costs](../LeanC/CostSpec.lean) use unit work for fixed-width arithmetic, conversions, memory accesses and indexing. The source expressions for the base, index and operands contribute their own costs. A conditional adds the guard and a decision to the larger arm bound. The logical binary bound conservatively includes both operands. `CellCost` takes a maximum for reusable storage. A proof about retained allocation must also account for everything left live.

[Typed calls](../LeanC/Func.lean) use the declared `CFunc` contract. `exprTimeFn` adds all converted argument costs, callee work and one dispatch. `exprMemFn` takes the maximum reusable cell requirement. Both functions traverse nested invocations. `CFunc.invoke_bounds` proves coverage of the measured body under its contract. A leaf supplies an assumption. A closed program must justify the choice of size for the actual arguments, resolve the contract to the implementation and discharge external assumptions. A local asymptotic calculation alone cannot do that.

### Requesting an additional source bound

Use [`ScopedDraft.limiting`](../LeanC/Context.lean#L197) to require a bound in the source context. Use `ScopedDraft.requiring` for a predicate on mandatory work and cells. Each operation preserves the earlier requirements. The [two-call example](../Examples/SourceCall.lean#L580) uses both mechanisms. The expression itself determines all four charges.

| Requested resource | Least sufficient cap in this example | What contributes |
|---|---:|---|
| Work | 31 | Two sample calls, argument conversions, addition body, return and dispatch |
| Reusable cells | 2 | Two formal parameters |
| Observable events | 6 | At most three per sample |
| Dispatches | 3 | Two samples and one outer call |

[`stacked_iff`](../Examples/SourceCall.lean#L574) proves necessity and sufficiency for every combination of caps. `sourceResources` discharges the concrete case by reduction. [Five events](../Examples/NativeArguments.lean#L55) exclude even a certificate with arbitrary target estimates, input type and postcondition. [Two individually affordable operations](../Examples/SourceCall.lean#L584) can exceed a joint cap. A [zero return budget](../Examples/SourceCall.lean#L596) can allow the expression while preventing its use as a stored body.

For [pure conditional expressions](clight.md#what-a-guarded-expression-proves), LeanC also proves a unique result and exact path charge for each input. The work may depend on the guard even when its upper bound is constant. This exactness result concerns the standard work and cell model. An arbitrary extra resource still has the bound guaranteed by its law.

**What a resource author supplies.** [`SourceCharges`](../LeanC/Context.lean#L137) assigns local charges to typed operations, including stores, returns, dispatch and callee contracts. Models also supply [reservation, prefix copy and release prices](allocation_contract.md#resource-proofs-before-lowering). [`SourceLaw`](../LeanC/Context.lean#L165) defines the bound relation and the price of selecting one arm. Its proofs cover reflexivity, transitivity, skipping an operand, sequencing and each choice. Sequencing and joining use the resource’s existing `CResource` instance. `R` can itself carry a function of input size.

**What LeanC proves once.** [`paths_fits`](../LeanC/ExprUsage.lean#L333) interprets the same resource traversal as a bound and as a set of possible path charges. Each set is inhabited. A logical operand may be skipped, one alternative is taken and a call can consume any amount covered by its contract. The proof applies to every expression tree. [`ResourceProof.paths`](../LeanC/ExprUsage.lean#L391) transfers that result to the requested limit for reads and writes. [Sequences](../LeanC/OperationSequence.lean#L57) and [returns](../LeanC/Func.lean#L160) have corresponding proofs. This bounds paths in the resource model. Value definedness and the connection to actual target observations have their own proofs.

**How a call price is justified.** [`CFunc.price`](../LeanC/Func.lean#L851) computes the cost of an executable definition. [`CFunc.Accounted`](../LeanC/Func.lean#L866) requires each selected model’s call price to cover the body at the supplied slot, signature and declared costs. Dispatch is extra. For [the two table-writing arguments](../Examples/SourceCall.lean#L429), the model charges one per write, return and dispatch. The producer costs three before dispatch and runs twice. The consumer costs one before dispatch. [Ten](../Examples/SourceCall.lean#L434) is the exact threshold. [Pricing the producer at zero](../Examples/SourceCall.lean#L445) prevents admission at every outer cap. [The resulting code and image](../Examples/NativeArrayAfter.lean#L159) are identical to those obtained with only the work and cell requirements.

For this family [`Applied.prices`](../LeanC/StaticConstruction.lean#L569) derives the pricing function for the selected scope from the typed slots and executable bodies. [`producer_price`](../LeanC/StaticConstruction.lean#L586) and [`consumer_price`](../LeanC/StaticConstruction.lean#L609) prove agreement. The bodies contain no nested calls, so looking up the new prices cannot recursively change the cost of either body. [`limiting_iff`](../LeanC/StaticConstruction.lean#L623) preserves previous requirements and reduces admission to the extra bounds. This rule handles the calls in the enclosing expression. The lookup uses slot numbers within this application. Reusing those numbers across scopes or pricing recursive calls needs a separate justification. [Changing the resource requirements](../LeanC/Native/CallIndex.lean#L593) preserves the delivered code whenever both contexts admit the same construction.

**Scope.** A bare `CExpr.invoke` contains a reference and declared costs. Its price is conditional on the call contract. The checked call constructors require the body comparison for definitions. A `CFunc.leaf` supplies an assumption. For the sampler, [the Clight execution theorem](../Examples/NativeArguments.lean#L173) separately bounds the actual trace. Registering a source limit does not prove a physical observation law. `CContext.setResource` stores a value in the typed `RStore`. Adding a source limit requires the prices, law and bound. Target history rules use the store and require evidence about Clight executions. Whole-program propagation to arbitrary registries and derivation of general external contracts remain open.

### Pricing a mixed parameter frame

[The source constructor](../LeanC/IntegerCall.lean#L33) applies the same activation rule to a pure scalar result for any list of scalar parameters. An inhabited input family and a fixed expression suffice for [constant work and memory](../LeanC/IntegerCall.lean#L27). A stricter context can require smaller bounds or additional resources. Each slot contributes one live cell, even if its value is never read.

For the [body computing `x + (double)n < limit`](../Examples/SourceScalar.lean#L242), LeanC counts three reads, one explicit conversion, two common-format conversions and an operation for each of the sum and comparison, and one return. Lean [proves the exact thresholds](../Examples/SourceScalar.lean#L257) of 11 work units and four cells for the declared prototype. The [delivery equivalence](../Examples/NativeScalar.lean#L119) rules out certified delivery with ten units or three cells. These charges describe the callee. A caller must also pay for its argument expressions and dispatch. The [Clight frame proof](clight.md#mixed-scalar-parameters) accounts for bytes and transitions separately.

### Charging a mixed call

The [registered example](clight.md#registered-calls-with-mixed-scalar-arguments) computes every argument with a call. The [caller’s context](../Examples/SourceCall.lean#L1266) requires work, live cells and a bound on dispatches and returns combined. The library derives the following totals from the operands. These figures explain the proof. The author only supplies limits.

| Operation | Work | Dispatches and returns |
|---|---:|---:|
| Compute binary32 −1 via a helper with two nested calls | 20 | 6 |
| Obtain and convert three further results, including the unused U16 | 9 | 6 |
| Dispatch the comparison and execute its return | 12 | 2 |
| Return from the entry | 1 | 1 |
| Total | 42 | 15 |

The one-cell frame used by the helper has been released when the four-cell comparison frame becomes live. The peak is four cells. [Admission](../Examples/SourceCall.lean#L1297) and [certified delivery](../Examples/NativeScalar.lean#L434) have the same thresholds in all three dimensions. Reducing any one excludes this construction in that context. The target proof independently bounds Clight frame bytes and steps.

### Pricing a registered scalar helper

[The registry](clight.md#registering-scalar-functions-with-parameters) keeps an I32 entry and adds three helpers. Its program requirement takes the maximum over the declared activations at each size. One body needs 12 units of work and another needs two cells. Both requirements must hold. The [equivalence](../Examples/SourceCall.lean#L811) rules out a limit of 11 units or one cell. This maximum describes the installed definitions. An enclosing expression must also pay for its operands and the invocations it actually contains.

For the U64-to-binary64 helper the [caller](../Examples/SourceCall.lean#L848) must allow 15 work units, one parameter cell and a combined count of at least two dispatches and returns. The count is one dispatch and one return. The context requests this extra limit through `limiting`. [`bodyPrice`](../LeanC/Program.lean#L486) proves that the registry price is exactly the activation charge for a body without calls, including the model's price for a return with all formals live. [`scalarAccounted`](../LeanC/Program.lean#L503) therefore derives coverage under any such additional resource model while preserving earlier obligations.

With a model that assigns the callee zero, [no cap suffices](../Examples/SourceCall.lean#L858). With the registered price, [the generated statement is identical](../Examples/NativeScalar.lean#L150) with or without the added limit. The [Clight proof](../Examples/NativeScalar.lean#L154) tracks allocation and release separately. Returning releases the frame and preserves previously valid blocks. It need not restore an identical CompCert memory value.

### Pricing a chain of direct returns

For a [checked scalar leaf and a finite chain of parameterless callers](clight.md#finite-chains-of-direct-returns), the [source derivation](../LeanC/Func.lean#L364) determines the price of each caller. The starting price includes the expression and its return. Each step composes the previous activation, dispatch and its own return, in that order. [`price_step`](../LeanC/Func.lean#L916) proves this for any selected resource using its own sequencing operation. The [registry](../LeanC/Program.lean#L465) supplies the prices of the executable definitions at the selected slots.

For fixed depth `d`, the work bound is the leaf expression bound plus `1 + 2*d`. The [selected path](../LeanC/CallUsage.lean#L137) uses the same formula with the work of the chosen branch. No global slot counts as a parameter cell. [`constant`](../LeanC/Program.lean#L764) proves both standard bounds are O(1) in input size for a fixed program. A family of programs whose depth grows with input size would have to account for that growth. The cell bound makes no claim about native stack bytes.

The [two-link example](../Examples/AllocationOperands.lean#L455) has uniform work 7 and selected work 6. [A cap of 6](../Examples/AllocationOperands.lean#L461) excludes the outer activation under the uniform requirement. The [additional counting resource](../Examples/SourceCall.lean#L657) charges two dispatches and three returns. Cap 4 fails. Even an unlimited outer allowance cannot make a [zero price for the intermediate caller](../Examples/SourceCall.lean#L668) cover its actual price of 3.

### Charging repeated calls inside operators

For [stored integer returns](clight.md#stored-integer-operations-over-registered-calls), the integer specialization of `CExpr.ComputesScalar` ties the calculation to the original expression. The context must cover each callee's price at its typed slot. The [source price](../LeanC/Func.lean#L655) composes the actual body and dispatch at each occurrence, then the local operator price. [`charges_eq`](../LeanC/Program.lean#L525) proves for every resource model that this gives the same charge as traversing the original expression with the installed prices. A call can refer to a direct chain, another stored scalar computation or a registered helper whose [scalar arguments](clight.md#registered-calls-with-mixed-scalar-arguments) may each be computations. Every use is charged, even if the Lean value describing an operand is shared.

| Part of [the example](../Examples/AllocationOperands.lean#L486) | Uniform work | Selected work | Dispatches and returns |
|---|---:|---:|---:|
| Two uses of slot 2 | 4 | 4 | 4 |
| One use of slot 3, including slot 0 | 6 | 5 | 4 |
| Four conversions, negation, addition and subtraction | 7 | 7 | 0 |
| Return from the entry | 1 | 1 | 1 |
| Total | 18 | 17 | 9 |

[The work threshold](../Examples/AllocationOperands.lean#L498) is necessary and sufficient under the uniform requirement. The [selected path](../Examples/AllocationOperands.lean#L522) saves one unit when slot 0 skips the division. [The additional limit](../Examples/SourceCall.lean#L687) must cover all nine dispatches and returns. Enforcing it [leaves the image unchanged](../Examples/NativeControl.lean#L296). No parameter or scratch cells are needed in the source model. Three Clight temporaries hold the intermediate results. This example makes no claim about physical registers or machine stack size.

[`Prepared.activation`](../LeanC/CallUsage.lean#L450) relates the selected work and peak cells to the stored definition's usage and bounds for every size. [`Prepared.constant`](../LeanC/CallUsage.lean#L469) proves O(1) work and memory for each fixed construction in this family. The result uses the fixed work bounds of the admitted callees and the finite expression tree.

### Reusing cells across nested calls

The [stored entry](clight.md#computed-arguments-in-stored-entries) calls the identity function on an unsigned byte three times. It also calls the identity function on a signed I64 and a parameterless function returning 37. The argument of each identity call finishes before its parameter becomes live. One source cell therefore suffices, including for `wide(byte(seed()))`.

| Source calculation | Work | Dispatches and returns |
|---|---:|---:|
| Four identity calls, each with an argument conversion, parameter read, return and dispatch | 16 | 8 |
| Call returning the literal 37 | 2 | 2 |
| Conditional, two result conversions, addition and enclosing return | 5 | 1 |
| Total | 23 | 11 |

[Admission](../Examples/SourceCall.lean#L908) and [delivery](../Examples/NativeScalar.lean#L215) require the same three bounds. The standard units and the chosen extension come from the source construction. [The Clight proof](../Examples/NativeScalar.lean#L204) separately bounds the fresh bytes by eight and the retained bytes by zero. The larger parameter determines that peak.

[When the result supplies the right operand of logical AND](../Examples/SourceCall.lean#L957), the enclosing construction needs a uniform budget of 26 units and one cell. A false left operand skips every call and selects two units and zero cells. A true left operand selects 26 units and one cell.

### Several computed arguments in a stored entry

In [the two-parameter example](clight.md#computed-arguments-in-stored-entries), every helper receives a U8 and a U16. Slot 0 supplies 37 twice. Its two calls contribute four units of work, including dispatch. The literal 300 contributes no work before conversion. Both uses of the sum helper and the use of the first-parameter helper pay for two argument conversions each.

| Source component | Work | Dispatches and returns |
|---|---:|---:|
| Two calls to slot 0 | 4 | 4 |
| Six argument conversions | 6 | 0 |
| Two calls to slot 2, each paying six units for the body and return plus one dispatch | 14 | 4 |
| One call to slot 3, with a parameter read, promotion, return and dispatch | 4 | 2 |
| Entry return | 1 | 1 |
| Total | 29 | 11 |

The two parameters are live together, including the one the body ignores. The next activation reuses the two-cell allowance. [The source theorem](../Examples/SourceCall.lean#L1014) proves necessity and sufficiency for all three limits. Lowering requires that admission. [The Clight execution](../Examples/NativeScalar.lean#L256) independently bounds fresh storage by three bytes. The model counts live parameter cells separately from Clight temporaries. This gives no hardware stack or timing bound.

### Charging a stored floating result

In [the floating example](clight.md#floating-results-in-stored-computations), the return format determines the conversion and logical operations available to the caller. Model prices follow these source operations. The number of Clight transitions is a separate claim.

| Source calculation | Work | Dispatches and returns |
|---|---:|---:|
| Slot 0 returns 37, including dispatch | 2 | 2 |
| U64 argument conversion, slot 1 activation and dispatch | 14 | 2 |
| Negate, narrow to F32 and return from slot 2 | 3 | 1 |
| Complete slot 2 activation | 19 | 5 |
| Two uses of slot 2 including their dispatches | 40 | 12 |
| Signed conversion, logical negation, addition and entry return | 4 | 1 |
| Complete entry | 44 | 13 |

Only the U64 parameter requires a source cell. Both calls to the same helper use the stored computation's complete cost, and the cell is reusable. [The source proof](../Examples/SourceCall.lean#L1071) requires at least 44 work units, one cell and 13 dispatches and returns combined. [The delivery theorem](../Examples/NativeScalar.lean#L314) proves that a stricter limit on any of these quantities prevents the certified image from existing in this context.

### Charging both floating operands

[The mixed comparison](clight.md#binary-operations-over-returned-floats) calls the same slot 2 once and a new constant function at slot 3 twice. The [resource theorem](../LeanC/CallUsage.lean#L179) composes both operands, then the local operator under any source pricing model. [Standard work adds and scratch storage takes the maximum](../LeanC/CallUsage.lean#L193). Each common-format operation includes two source casts. [Lean proves the combined formula](../Clight/CompCert4LeanProbe.lean#L3051) for arbitrary operands, together with the exact preparation and linkage conditions.

| Contribution | Work | Dispatches and returns |
|---|---:|---:|
| Slot 2 including dispatch | 20 | 6 |
| Two calls to slot 3, each with dispatch, a zero-work literal and return | 4 | 4 |
| Four conversions, one sum and one comparison | 6 | 0 |
| Entry return | 1 | 1 |
| Total | 31 | 11 |

[Source admission](../Examples/SourceCall.lean#L1161) and [unique delivery](../Examples/NativeScalar.lean#L356) both require at least 31 work units, one live cell and 11 dispatches and returns combined. The concrete construction uses [automatic preparation](../Examples/SourceCall.lean#L1158). The table explains the derived limits. Only the theorem characterizing **all** possible limits needs to state the arithmetic explicitly.

The [NaN comparison](../Examples/SourceCall.lean#L1174) evaluates four calls to a constant. Work is 8 for the calls, 6 for the conversions, 3 for the two divisions and comparison, and 1 for return. It fits 18 units, zero cells and nine dispatches and returns. Neither example uses a count of Clight transitions to establish source admission.

### Replacing a literal with a call

[The same source expression](../Examples/SourceCall.lean#L1210) takes either a literal 37 or a typed call returning 37. In both versions the comparison and multiplication each cost three units for two common-format conversions and one operation. Converting the integer to binary64 and the product back to I32 costs two more units. The final addition and entry return bring the total to ten. A call to slot 0 adds one dispatch and the return of its literal. Neither case needs a parameter cell.

[Automatic preparation](../Examples/SourceCall.lean#L1226) derives both bounds, including the context’s extra count of dispatches, stores and returns. With no stores, that count is one for the literal and three for the caller. [The admission equivalences](../Examples/SourceCall.lean#L1229) show that lowering either applicable limit by one rules out its construction. The [Clight execution bounds](clight.md#direct-scalar-operands-in-stored-expressions) use a different unit and appear only after admission.

### Nested computed returns

When [a second entry](clight.md#calling-a-stored-integer-computation) calls slot 4 twice, the caller pays the previous return price twice. The two uses also pay their own dispatch. The source code reuses the same typed operand value on both sides of the addition.

| Bound | Calculation | Lean evidence |
|---|---|---|
| Uniform work | 2 × (18 + 1) + 1 addition + 1 return = 40 | [Admission iff the work cap is at least 40](../Examples/AllocationOperands.lean#L571) |
| Selected work | 2 × (17 + 1) + 1 addition + 1 return = 38 | [Selected path, slot list and zero source scratch cells](../Examples/AllocationOperands.lean#L588) |
| Dispatches and returns | 2 × (9 + 1) + 1 return = 21 | [Admission under the added limit](../Examples/SourceCall.lean#L703) and [unchanged Clight image](../Examples/NativeControl.lean#L333) |

[`Accounted`](../LeanC/Func.lean#L712) checks each reference under the models selected in its own scope, including the requirements on nested calls. [`Prepared.invoke_accounted_iff`](../LeanC/Program.lean#L729) reduces the caller’s extra obligation to covering the actual activation at that slot. [A zero price](../Examples/SourceCall.lean#L712) fails this condition at every cap. The program budget separately takes the pointwise maximum over definitions. Earlier bodies have already contributed to the caller's derived price.

### Calls inside guarded operands

For [the guarded sum](clight.md#calls-in-guards-and-branches), the [source path calculation](../LeanC/CallUsage.lean#L317) follows the value of the left operand. It skips the division and the unselected computed return. The uniform bound includes the right side of each logical operator and the larger conditional arm. The additional model counts dispatches and returns. Its `branchCombine` takes a maximum here.

| Part of the computation | Work on the selected path | Uniform work | Uniform dispatches and returns |
|---|---:|---:|---:|
| Zero call, possible quotient and logical AND | 3 + 1 = 4 | 4 + (2 + 4 + 1) + 1 = 12 | 6 |
| Right side of logical OR and the operator | 2 + 1 = 3 | 2 + 1 = 3 | 2 |
| Conditional arm, conversions and choice | 2 + 2 + 1 = 5 | max(2 + 2, 19 + 1) + 1 = 21 | max(2, 10) = 10 |
| Last call, addition and return | 2 + 1 + 1 = 4 | 2 + 1 + 1 = 4 | 3 |
| **Total** | **16** | **40** | **21** |

[Lean proves the exact criterion](../Examples/SourceCall.lean#L753) for this constructor with zero scratch cells. Its work limit must be at least 40 and the additional limit at least 21. [The selected path](../Examples/SourceCall.lean#L767) uses 16 work units including the enclosing return. A work limit of 16 therefore fails under the present uniform pricing rule. The table explains the derived values. The author supplies neither the table nor a Clight instruction count to the constructor. [Constant growth](../LeanC/CallUsage.lean#L469) holds for a fixed finite tree of these closed computations. It does not bound the size of a family of growing trees.

### Consecutive packed assignments

[The source example](../Examples/SourcePackedCall.lean#L174) writes the result of a unary call into a five-bit field, then writes a caller value through an overlapping three-bit field. The existing word is already live. Each invocation releases its parameter cell before the next use. The context also counts [stores, returns and dispatches](../Examples/SourceCall.lean#L404). The example selects the body price by typed slot and computes it from the checked definition.

| Second value | LeanC work | Peak scratch cells | Extra count |
|---|---:|---:|---:|
| Caller temporary | 14 | 1 | 4 |
| Result of an identity call | 18 | 1 | 6 |

[A cap of three](../Examples/SourcePackedCall.lean#L191) admits either assignment in the first row on its own and excludes their sequence. For the second row, [construction](../Examples/SourcePackedCall.lean#L210) succeeds at the displayed bounds. [`required`](../Examples/SourcePackedCall.lean#L218) excludes any smaller allowance in this model. The [Clight theorem](clight.md#writing-a-packed-field) separately bounds transitions and live bytes.

### Charging a call that writes through a pointer

The [source constructor](../LeanC/CallStore.lean#L280) uses the existing sequence rule for an assignment and a read. It derives the activation from that sequence. Both parameters stay live until return. The input heap already exists and the assignment creates no new allocation.

| Operation | Additional work | Running total | Peak additional cells so far |
|---|---:|---:|---:|
| Read the two caller variables | 2 | 2 | 0 |
| Dispatch | 1 | 3 | 0 |
| Evaluate the destination, read the value and store | 4 | 7 | 2 |
| Read through the pointer again and return | 3 | 10 | 2 |
| Read again in the caller | 2 | 12 | 2 |

[`activation`](../LeanC/CallStore.lean#L292) bounds source usage and [`bounds`](../LeanC/CallStore.lean#L419) computes the projections for any supported scalar declaration. The [U16 example](../Examples/SourceCallStore.lean#L329) proves an equivalence for arbitrary caps. The combined construction exists exactly when work is at least 12 and storage at least two cells. A cap of ten permits the call alone. The cost of preparing the caller’s inputs belongs to the enclosing computation.

[Additional resources](../LeanC/CallStore.lean#L439) derive the price of the selected slot from the same assignment, read and return. [`counted_iff`](../Examples/SourceCallStore.lean#L351) uses a resource that counts stores, returns and dispatches. Three units suffice and are necessary. Pricing the body at zero fails `coversCall` even with an arbitrarily generous outer limit. [The generated call](../Examples/NativeCallStore.lean#L163) is identical under the additional requirement. [Clight transitions and frame bytes](clight.md#a-callee-that-writes-through-a-pointer) are proved separately.

**Adding a consumer.** Write `w` for LeanC’s derived work of the consumer’s scalar expression. [The source theorem](../LeanC/CallStore.lean#L918) proves exact admission thresholds once the body and input map are justified. For two caller variables the operands cost 12 units, the consumer costs `w + 1` including return, and dispatch adds one. The peak stays at two cells because the first frame has been released. [The shared parameter context](../LeanC/IntegerCall.lean#L7) retains the caller’s resource model and obligations.

[The binary32 sum](../Examples/SourceCallStore.lean#L378) fits exactly at 21 work units and two cells. [The extension rule](../LeanC/CallStore.lean#L989) checks both operands, their sequence, the consumer expression and activation, and the complete nested call under the same model. The [counting example](../Examples/SourceCallStore.lean#L388) needs five units for one store, two returns and two dispatches. [Omitting the consumer price](../Examples/SourceCallStore.lean#L398) prevents construction at every limit. [Both threshold theorems for delivery](../Examples/NativeCallStore.lean#L188) refer to the same statement. These calculations require no Clight transition counts.

**Computed arguments.** Let `p` be the work of the pointer expression, `v` the work of the scalar value including conversions, and `w` the consumer expression’s work. [The writer](../LeanC/CallStore.lean#L373) costs `p + v + 7 + 1`. The caller then evaluates the address again and loads, costing `p + 1`. [The consumer](../LeanC/CallStore.lean#L792) adds `w + 1 + 1`. Peak additional storage remains two cells. [The selected path theorem](../LeanC/CallStore.lean#L906) uses the pointer evaluation proof to fix the same branch on both visits. The uniform bound covers all admitted inputs.

| [U16 example](../Examples/SourceCallStore.lean#L473) | Address work per visit | Writer including arguments | Reload | Consumer including dispatch | Total work |
|---|---:|---:|---:|---:|---:|
| Length one | 5 | 15 | 6 | 9 | 30 |
| Length at least two | 7 | 17 | 8 | 9 | 34 |

[The delivery equivalences](../Examples/NativeCallStore.lean#L231) show that a 33-unit cap excludes the whole input domain from certification as one program. A context that counts pointer additions in addition to stores, returns and dispatches needs seven units. The two address evaluations account for the two additional charges. Admitting either requirement leaves the statement unchanged.

#### Two calls to one writer

[The combined source proof](../LeanC/CallStore.lean#L599) adds both invocations’ work and takes the maximum of the two scratch bounds. Each parameter frame uses two cells and its lifetime ends before the next call. The array already exists at entry. [The path proof](../LeanC/CallStore.lean#L614) derives each selected address cost from the original caller inputs. [The threshold theorem](../LeanC/CallStore.lean#L632) characterizes admission once the addresses, values and compatible roots are justified.

In [the example](../Examples/SourceCallStore.lean#L500), the first call needs at most 17 units. The second costs 12 for a pointer variable, the converted difference `n - 1`, the writer body and dispatch. Over the full domain Lean [rejects](../Examples/SourceCallStore.lean#L532) a work cap of 28 or a cell cap of one. [An additional resource](../LeanC/CallStore.lean#L661) checks both calls and their composition. Counting only stores, returns and dispatches requires six units. [The proof](../Examples/SourceCallStore.lean#L539) also rejects omitting the writer price even if the outer limit is arbitrarily large. The [identical Clight statement](../Examples/NativeCallStore.lean#L286) is available exactly at or above the corresponding thresholds.

**Passing the saved pair to a consumer.** [The shared constructor](../LeanC/CallStore.lean#L818) derives the combined work as the sum of the two operand costs, the consumer body, one return and one dispatch. [The path theorem](../LeanC/CallStore.lean#L1054) uses each operand’s own pointer evaluation. Only one of the three two-parameter frames is live at a time.

For [the binary32 sum](../Examples/SourceCallStore.lean#L551), the consumer adds nine units. A singleton takes 36 work units. Longer arrays take 38. [A cap of 37 or a single cell fails](../Examples/SourceCallStore.lean#L580) for the full domain even though the two writes alone fit in 29 work units and two cells. [The counting model](../Examples/SourceCallStore.lean#L589) requires eight units for two stores, three returns and three dispatches. Omitting the consumer price fails at every outer limit. [The delivery equivalences](../Examples/NativeCallStore.lean#L334) show that meeting either set of requirements preserves the actual statement.

#### Nested writers

[The recursive judgment](../LeanC/CallStore.lean#L1087) uses the ordinary `CExpr` costs. For a write through a pointer, add the work of the address, the work of the value, seven units for the body including return, and one for dispatch. Take the maximum of both operand peaks and two parameter cells. Both inner calls finish before the outer activation starts. The [proof](../LeanC/CallStore.lean#L1278) shows that the standard bounds hold and are attained together for any fixed admitted tree. This counts auxiliary parameter storage. The caller already owns the array.

In [the three-call example](clight.md#nested-writes-in-both-arguments), the address costs 12 units, the value costs 15 and the last activation with dispatch costs eight. [Admission](../Examples/SourceCallStore.lean#L684) requires at least **35 work units and two cells**. The [additional resource](../Examples/SourceCallStore.lean#L481) counts pointer additions, dispatches, stores and returns. Three of each require a limit of at least 12. [Omitting the writer price](../Examples/SourceCallStore.lean#L704) prevents construction even if the outer limit is raised. [Delivery](../Examples/NativeCallStore.lean#L422) has the same thresholds through this interface. The separate target step and byte bounds describe the particular Clight schedule.

#### The cost of a packed writer

For a [field path through a pointer parameter](clight.md#a-packed-field-reached-through-a-pointer-parameter), let `p` be the work LeanC derives for one evaluation of the selected location. [The sequence](../LeanC/PackedCall.lean#L241) charges `p + 2` for that location, the integer argument read and the store. Reloading costs another `p`. The return, the caller’s two arguments and dispatch add four units. [The call therefore costs](../LeanC/PackedCall.lean#L278) `2p + 6` and uses two additional parameter cells. The caller already owns the aggregate.

[Three selections](../Examples/SourcePackedCall.lean#L617) after reading and dereferencing a pointer give `p = 5`. [Admission is equivalent](../Examples/SourcePackedCall.lean#L634) to allowing at least 16 work units and two cells. A [context extension](../Examples/SourcePackedCall.lean#L642) counts six selections, two dereferences, a store, a return and a dispatch. A cap of ten rejects this construction. Eleven suffices. The [general theorem](../LeanC/PackedCall.lean#L354) derives the charge for the selected function slot under the context’s own prices.

### Charging a load inside a call

[`SequenceProof.admission`](../LeanC/OperationSequence.lean#L41) exposes `time`, `cells` and `charges` for the original two operations. A client can inspect these directly. For a store followed by a call on a read, the first charge includes the destination, the right operand and the store. The second charge includes the read as the argument. A separate charge for an intermediate reload would count it twice.

[`argumentCharges`](../LeanC/IntegerCall.lean#L258) proves that the unary invocation contributes the argument work, one conversion, the checked body work, one return and one dispatch. The scratch bound is the maximum of the argument’s scratch and one parameter cell. This rule applies to the fixed integer bodies in this family. [`fixedInvocation`](../LeanC/IntegerCall.lean#L267) derives constant work and storage for a fixed operand with zero scratch. The source sequence rule combines the two bounds.

| First operation and consumer | LeanC work | Peak scratch cells | Additional source requirement |
|---|---:|---:|---|
| [Write the negation, read the overlapping field and negate again](../Examples/SourcePackedCall.lean#L282) | 18 | 1 | 5 stores, dispatches and returns in total |
| Same write and read with a U64 identity consumer | 16 | 1 | 5 in total |
| [Store in the nested record and call on the separate field](../Examples/SourcePackedCall.lean#L399) | 21 | 1 | 5 in total |
| [Store call results in both records](../Examples/SourcePackedCall.lean#L437) | 23 | 1 | 6 in total |
| [Write through a computed pointer, read the element and return it](../Examples/SourceCallStore.lean#L182) | 29 | 1 | None selected |
| Same heap access with a second negation | 31 | 1 | None selected |
| [Step back to write, step forward to read and negate again](../Examples/SourceCallStore.lean#L256) | 31 | 1 | None selected |
| [Use the same write, read the first element and return it](../Examples/SourceCallStore.lean#L266) | 23 | 1 | None selected |

[Smaller caps](../Examples/SourcePackedCall.lean#L317) exclude the first construction. [Underpricing the callee](../Examples/SourcePackedCall.lean#L325) also excludes it, even if the added cap is arbitrarily large. The heap proof covers [the exact numeric threshold](../Examples/SourceCallStore.lean#L195) for repeated negation, including both evaluations of the pointer. The first-element variant saves six units relative to the 29-unit identity case because the read needs only the base pointer. [Admission requires at least 23 units and one cell](../Examples/SourceCallStore.lean#L270) even on inputs where the two paths reach the same cell. The [Clight proof](clight.md#passing-an-updated-value-to-a-call) counts frame bytes and transitions separately.

For [the two nested paths](clight.md#packed-fields-in-separate-storage-units), the first invocation and store cost 12 work units. The second invocation costs nine when it consumes a field read. [Lean rules out every smaller cap](../Examples/SourcePackedCall.lean#L404) for work, cells or the additional count. One store, two dispatches and two returns contribute five to that count. The second store variant has another assignment. The live parameter cell is reused. The existing object belongs to the caller’s entry state. [The Clight statement](../Examples/NativePackedCall.lean#L227) is identical under the finite limits and the constant growth requirements.

The [one-byte and two-byte views](clight.md#overlapping-storage-units-of-different-sizes) use the same cost rules. [Writing the byte first](../Examples/SourcePackedCall.lean#L548) and [writing the word first](../Examples/SourcePackedCall.lean#L563) both require the constant time and memory proofs for the whole sequence. The byte calculation in the source semantics describes the result of the load. It introduces no loop in the source algorithm. [Lean also proves](../Clight/CompCert4LeanProbe.lean#L2495) that the ordinary packed read following a store uses the two original statements.

### Separate evidence about the Clight lowering

The [certified interface](../LeanC/Native/CertifiedExpression.lean) implements this rule for the existing checked x86-64 scalar expressions, pure integer and floating-point control, addresses of scalar locals, initialized nonvolatile field reads, [ordinary scalar stores](clight.md#ordinary-scalar-stores-and-reloads), packed integer assignments, static literals, both constant and computed indexing, [scalar heap reads](../LeanC/Native/CertifiedPointer.lean) and [integer stores through pointers](../LeanC/Native/HeapAssignment.lean), including [computed addresses](../LeanC/Native/CertifiedOffset.lean). [Volatile scalar constructors](../LeanC/Native/CertifiedVolatile.lean) use the same interface. `certifyScalarIn`, `certifyControlIn`, `certifyLocalAddressIn`, [`certifyFieldReadIn`](../LeanC/Native/CertifiedField.lean), [`certifyBitUpdateIn`](../LeanC/Native/CertifiedUpdate.lean), [`certifyStaticIn` and `certifyStaticIndexIn`](../LeanC/Native/CertifiedStatic.lean) and [`certifyComputedIndexIn`](../LeanC/Native/CertifiedComputedIndex.lean) reuse the original evidence. The address proof begins with an allocated frame. It charges the expression for obtaining the pointer. Frame allocation is a separate operation. The field proof starts after initialization and includes the entire nested read and destination assignment. The [nested read theorem](../Examples/NativeResources.lean) also constructs the initial state from allocation and a carrier store. For a static string or table, `globalBytes_exact` identifies the global storage cost with the size of its CompCert initializer. A read adds zero live bytes because the global already exists. The resulting `Certified` value exposes LeanC work and reusable cells as `time` and `cells`. For assignments it includes the right-hand side and store. It also carries the Clight statement, the original correctness theorem, the transition and byte bounds (`steps` and `space`), and the execution proof. `Certified.guarantees` yields the result, budget and all context obligations together. The older syntax and individual lowering theorems remain available. Requiring this interface at every public export belongs to milestone 8.

- **Target steps** count Clight transitions through the final assignment. Clight evaluates a pure scalar tree inside one transition. The certificate for integer control or a computed static index uses `maxTests p + 1`. The argument to `controlCosts` is now the structural `Control` proof `p`. Arithmetic leaves add no tests. A conditional adds its guard's tests, one branch decision and the larger arm bound. Logical operators allow two decisions plus their operands' tests. The [guarded index example](../Examples/NativeIndex.lean) proves the exact count on both paths. Lean also proves the coarser upper bound `2 * exprTimeFn expression size + 1` for this control fragment. Logical normalization can require a second test. [Expression proofs](../LeanC/Native/ExpressionResources.lean)
- **Target storage** counts distinct bytes with current CompCert permission that lacked it on entry. It bounds both the peak at transition boundaries and the bytes retained on return. For phases A and B the peak bound is `max(peakA, retainedA + peakB)` and the retained bound is `retainedA + retainedB`. Using just the maximum is sound when the earlier phase releases all new storage. Pure steps preserve the entire CompCert memory. [Execution and budgets](../LeanC/Native/Resources.lean)
- **Target extensions** use the existing `CResource`, `CContext` and `RStore`. A [law](../LeanC/Native/ResourceLaw.lean) supplies a predicate on actual executions and proves sequencing and branch joins. [Rules](../LeanC/Native/ResourceStore.lean) apply the laws to every requested slot. A constructor supplies facts about the history. `HistoryLaw` proves one resource from those facts and the actual Clight steps. `Supports` combines these proofs across the context. A `PureLaw` instance supplies this rule for pure executions. [Store rules](../LeanC/Native/StoreResources.lean) use evidence of a silent transition and an actual CompCert store. A write may change memory while adding zero bytes. A numeric projection through `HasCost` is optional. The `envelope` theorem transfers a `CostSpec` to a measured quantity when the author proves the measurement is bounded by the projection. The current pure constructors require a law that covers all pure histories. Resources whose bounds depend on the specific operator or target will need more specific derivation rules. The [observable-event example](../Examples/NativeResources.lean) exercises certification with an empty context, missing evidence and an extension defined entirely by the client. [The update example](../Examples/NativeUpdates.lean) checks that a proof for pure reads alone cannot discharge the same extension for assignment. It supplies the missing store proof and combines the bounds for a write followed by a read.

[The heap example](../Examples/NativeHeap.lean) exercises all three kinds of evidence in one context. The event limit has proofs for pure evaluation, stores and the [three transitions of a linked silent external call](../LeanC/Native/ExternalCall.lean). The caller proves the sequencing steps too. Its four statements run within 14 transitions. For `n` U16 elements, peak growth is bounded by `2n + 8` bytes including the allocation header. The generic sequential bound conservatively adds retained bytes. [`no_retained`](../LeanC/Native/HeapCalls.lean) tightens that bound to zero by proving that the only new block has lost every permission. The [closed program](../Examples/NativeHeapMain.lean) includes entry, input assignment and return in a bound of 21 transitions.

In the separate Clight transition bound, a computed heap pointer adds the maximum test count for each displacement along the path. Forming the pointer, reading through it or writing through it adds one final transition. A context extension for stores must cover [the tests and the final memory change](../LeanC/Native/StoreResources.lean) together. In [the computed example](../Examples/NativeOffset.lean) both paths make a decision, giving a bound of 23 transitions for the complete program. Memory and event limits are unchanged.

For a conditional expression, [`certifyBranchIn`](../LeanC/Native/CertifiedBranch.lean) accepts separate certificates for the arms. Each must relate its input size to the enclosing size when selected. The [execution rule](../LeanC/Native/BranchResources.lean) charges the integer guard's test bound plus one decision and the larger arm step bound. The decision is counted once. Peak and retained memory each take the maximum of their two arm bounds because the guard preserves memory. Each extension combines its guard bound with the result of its own branch rule on the arm bounds. Only the chosen arm needs its entry conditions. Its full memory and trace postcondition survives composition.

[`certifyEffectfulBranchIn`](../LeanC/Native/EffectfulBranch.lean) runs a certified guard once, then tests the result temporary. It charges the guard, three control transitions and the larger arm bound. The peak is the maximum of the guard peak and its retained bytes plus the larger arm peak. The final retained bound adds the guard retention and the larger arm retention. Each extra resource applies its sequencing rule to the actual guard and its branch rule to the arms. The selected arm must be ready after every possible guard reply.

[Volatile access](../LeanC/Native/VolatileResources.lean) costs one transition and zero new bytes. [The event evidence](../LeanC/Native/EventResources.lean) gives an extension the actual event, allowed payload, successor and proof of memory preservation. The [example context](../Examples/NativeVolatile.lean) supplies a law for one event. Lean rejects the read when only the zero-event law is available. The guard and selected result need at most two events, then the write needs one. The complete body therefore has bounds of eight transitions and three events. [Entry and return](../Examples/NativeVolatileMain.lean) raise the transition bound to twelve. The three global objects exist on entry.

[Short-circuit conjunction and disjunction](../LeanC/Native/ShortCircuit.lean) use the same conditional rule twice. Testing the left and normalizing a selected right result each use three control steps. Setting the final I32 zero or one costs one more. The uniform bound for this lowering is the two operand bounds plus seven. On a skipped path the second operand and its normalization are absent. The [volatile example](../Examples/NativeShortCircuit.lean) has a bound of nine steps and two events. For `-1 || data`, Lean proves the sharper count of five silent steps even if no global supplies `data`.

[Conditional allocation](../Examples/NativeAdmission.lean) uses the branch rule with a real external call on one path. The uniform upper bound includes the possible allocation. The rejection proof tightens it to zero newly accessible bytes on that path, and the nonpositive path needs no admission input. [Bounds by outcome](clight.md#conditional-allocation)

For a binary operation such as `f(x) + g(y)`, [`Executes.binary`](../LeanC/Native/OperandResources.lean) composes arbitrary certified operand computations in a specified left-to-right order. This Clight lowering uses two statement sequences and a final assignment. Its transition bound is the sum of the operand bounds plus five. The second operand starts in the actual state left by the first. The proof requires both values to be available when the operator runs. The dependent version, `Executes.binaryAfter`, allows the second postcondition to refer to the actual state after the first operand. [A certified widening sum](../LeanC/Native/WideSum.lean) uses this rule for signed I32 results, both converted to I64 before addition. [`certifyBinaryIn`](../LeanC/Native/CertifiedBinary.lean) uses the same sequencing rule for integer arithmetic, quotient and remainder, bitwise operators, shifts and comparisons. Operands can themselves contain typed calls. The validity proof applies after the conversions to every pair of results allowed by their ordered contracts.

[`Returns`](../LeanC/Native/CallResources.lean) requires the true callee cost, including any calls inside its body. The call rule adds one step for dispatch and one for resumption. `Returns.atSize` lets the caller use a different size measure by proving inequalities for steps, peak and retained bytes and transferring every context obligation over the same executions. Each extension uses its own sequencing law. A callee can have a nonconstant bound. The actual argument values must justify the use of the bound at the chosen size.

[The linked example](clight.md#calls-inside-expressions) derives the cost of a sum from two calls with volatile reads and writes. The proof for each body covers all input replies. Dispatch and resumption raise its bound from 12 to 14 steps. Two calls plus five steps for the sum give 33. The caller context derives a six-event bound. The specialized sum uses two nonvariadic, argument-free calls with fixed-width integer results.

[The source theorem](../Examples/SourceCall.lean) for `combine(sample(), sample())` derives 31 work units, two live parameter cells and six possible events. Each call to `sample` pays for the conditional, volatile assignment, return and dispatch. Its argument conversion costs another unit. The two arguments therefore cost 24. The checked body costs five, return one and outer dispatch one. [`usage_exact`](../LeanC/IntegerCall.lean) proves the exact charge of any such pure integer function, even when the input size varies. The context registers `EventLimit` through `ScopedDraft.limiting`. It uses addition for sequencing and maximum for alternatives. The six-event threshold concerns admission against the derived bound. A particular run can emit fewer events. The statement sequence of `sample` still has an explicit source contract.

For [successive table-writing arguments](../LeanC/StaticConstruction.lean#L470), let `k` be the arity, `wⱼ` the number of copies at argument position `j`, `E` the consumer expression’s work and `N` the table length. Each call and conversion costs `5wⱼ + 6`. The application costs `Σⱼ (5wⱼ + 6) + (E + 1) + 1`. The last two units pay for return and dispatch. For positive `k` the source memory charge is `max(N, k)`. With no arguments the application itself costs zero cells. [Admission](../LeanC/StaticConstruction.lean#L510) requires each installed producer to meet its own invocation limits even if unused. Only selected calls contribute to the sum, once per use. The arity, bodies, slot selection and table length are fixed in [the constant complexity proof](../LeanC/StaticConstruction.lean#L491).

Both examples use five units of consumer work and a three-cell table. Each extra unit in the last column counts one store, return or dispatch.

| Producers selected in order | Required work and cells | Additional limit |
|---|---|---|
| [Two copies twice](../Examples/SourceCall.lean#L379) | 39 and 3 | [10](../Examples/SourceCall.lean#L434) |
| [Two copies, then one](../Examples/SourceCall.lean#L517) | 34 and 3 | [9](../Examples/SourceCall.lean#L535) |

[The target proof](clight.md#arguments-that-change-the-next-input) counts Clight transitions and additional parameter bytes. Its three bytes are for the U8 and U16 parameters. The global table already exists.

[`certifyCallIn`](../LeanC/Native/TypedCall.lean) composes any finite list of certified scalar arguments, including nested calls. For each argument, `Arguments.steps_exact` includes its execution and two sequencing steps. `Arguments.storage_cons` carries its retained bytes into the next peak calculation. The context uses its own composition rules for the same steps. `Arguments.projections` describes only the source costs of the typed invocation. In [the parameter example](../Examples/NativeArguments.lean), binding the two converted results adds three live bytes. The expression has bounds of 36 steps, three peak bytes, zero retained bytes and six events. The final state preserves the caller’s old blocks. The event resource is selected by this context. Time and memory would still be required in an empty context.

[A scalar function](clight.md#scalar-returns-over-integer-parameters) demonstrates the difference between expression and activation costs. [`forReturn`](../LeanC/Func.lean#L145) checks both against the same requirement, without assuming that an arbitrary predicate is monotone. For a fixed scalar tree of work `w` with `k` integer parameters, the return costs `w + 1` and requires `k` live source cells. The enclosing call adds its argument computations, conversions and dispatch. The [example](../Examples/SourceScalar.lean#L161) has three different constant thresholds. All three have constant growth. Only the exact bounds can distinguish which fit a particular cap. [`constantReturn`](../LeanC/Func.lean#L172) proves once that adding a return and a fixed number of live parameters preserves the two standard `O(1)` bounds. [`body_fits_iff`](../Examples/SourceScalar.lean#L203) rules out any stored expression body for this example under a tighter work or memory cap.

[A checked integer body](../LeanC/IntegerCall.lean) provides the cost of its own call. For `items[reverse(x < 0 ? 0 : x)]`, the [source proof](../Examples/SourceCall.lean) counts six units for the guarded argument, one for conversion to U8, four for the I64 subtraction including its operands and casts, one for return and one for dispatch. The call costs 13 units. Reaching the array field costs four more and indexing costs one. The complete read therefore requires 18 units and one scratch cell. The [target proof](../Examples/NativeCallIndex.lean) bounds the same read by 11 transitions, one extra live byte and zero retained bytes. The cost of allocating the enclosing object belongs to its caller.

[A call in an array subscript](../Examples/NativeArrayAfter.lean) illustrates how costs follow the evaluation order. The conditional argument needs two transitions. Sequencing that argument, dispatching and resuming the call, and entering and returning from the callee add two transitions each. [The subscript rule](../LeanC/Native/EffectfulIndex.lean) adds two sequencing transitions and one final load and assignment. The resulting bound is 11. The caller's array already exists at entry. The callee adds four bytes at peak and releases them on return. The context independently requires zero events. In general, the read preserves the operand’s retained bound and uses the maximum of its peak and retained bounds.

[The generic sequence theorem](../LeanC/OperationSequence.lean) charges each assignment’s destination, value and store, then the expression and return. The fold accepts other `CResource` instances and separate store and return charges. The required time and reusable cells use that same fold. [The table interpretation](../LeanC/StaticConstruction.lean) proves the following for any fixed nonempty sequence of `k` copies within a writable table of `n` cells.

| Construction | LeanC work | LeanC peak cells | Clight transition bound | Additional live bytes |
|---|---:|---:|---:|---:|
| Body including return | `5k + 4` | `n` | `3k + 2` | 0 |
| Call including dispatch | `5k + 5` | `n` | `3k + 4` | 0 |
| Load indexed by the call | `5k + 7` | `n` | `3k + 7` | 0 |

The two indexed operands and store cost five source units. A signed return read costs four. The global already exists at Clight entry. [The Clight proof](../LeanC/Native/StaticConstruction.lean) uses one transition per store, two per internal sequence and four for function entry, sequencing and return. [The consumer](../LeanC/Native/CallIndex.lean) adds two transitions for the call and three for sequencing and loading. These charges measure different operations.

[`prepareConstant`](../LeanC/StaticConstruction.lean) discharges constant source work and storage for the fixed body and its use as a subscript. This says nothing about a family in which the number of writes grows with the input. `Copy.fits_iff` characterizes the precise numeric caps for the complete read. In the [two-write example](../Examples/SourceObjects.lean), 13 work units exclude the body and 16 exclude the read. The program’s three-cell table excludes a two-cell registry limit.

### From growth classes to Clight executions

[`Certified.lowering_complexity`](../LeanC/Native/CertifiedComplexity.lean) accepts the existing `CostSpec` proofs for the Clight transition and byte bounds derived by a certified constructor. It gives two multipliers that work for every admitted input, starting state and possible execution. The result, exact budgets, complete transition history and all context obligations remain available together. Actual retained storage also fits the peak class because the last state is recorded, or the expression took no steps and changed no memory.

The local definition of `BigO` compares against `max (g n) 1`. `BigO.uniform` includes all sizes below the asymptotic threshold by increasing the multiplier to cover the finite prefix. A zero-retention requirement still needs the concrete proof. No zero bound follows from this growth comparison.

A resource author can use `Rules.measure_bound` with a typed slot, a numeric projection, a growth function and a proof that the projection bounds a measurement on the execution. This works alongside other resources with no numeric projection. [The examples](../Examples/NativeGrowth.lean) give constant step, storage and event bounds for a nested calculation. A second proof gives constant Clight steps and a linear upper bound on additional live storage for the heap harness, with a concrete peak bound of `2n + 8` and zero retained bytes. Here `n` counts U16 elements. The result concerns a family of closed harnesses over positive signed 64-bit counts. It establishes upper bounds within the Clight model. It makes no lower-bound or hardware timing claim.

### Checking limits before export

[Coverage and delivery](../LeanC/Native/Coverage.lean) use the original input domain and entry predicate. The prepared scalar, pure control, local address and static literal families supply the nonempty domain and state witnesses automatically. For a computed read, `PreparedRead.implements` derives one global memory and one frame for all inputs. The origin, selected value, preserved input slots, empty trace and zero additional live bytes refer to the delivered code.

[Static object costs](../LeanC/StaticConstruction.lean) include the table length or UTF-8 extent in source cells. `cellEntry` and `byteEntry` reuse `LiteralPoolEntry` for different units. `poolBytes` equates the byte total to the sum of the Clight initializer sizes, counting each declaration once. The separate [frame theorem](../LeanC/Native/ObjectConstruction.lean) charges automatic scalar objects once on frame entry and proves no growth remains after release. These measures exclude any machine-specific alignment gaps between blocks.

[`Certified.withResource`](../LeanC/Native/CertifiedLimits.lean) can add a resource to an already certified expression. Its author proves a `HistoryLaw` using the actual Clight transitions, the existing postcondition and all bounds. Lean proves that the original statement, Clight step and byte bounds and previous context guarantees are preserved. This also works when there are no context resources yet.

A resource can optionally define a decidable comparison and prove `Law.Check.sound`. `Certified.fitsAt` combines these comparisons for steps, peak and retained bytes and **every** context slot at the specified size. A missing comparison prevents using this check. A resource without a comparison can still participate in certification. `fitsAt_sound` transfers a successful comparison to the actual execution. A failed comparison means the derived bounds did not fit. An individual execution may use less.

[`Certified.Delivered`](../LeanC/Native/CertifiedLimits.lean#L147) retains evidence of an inhabited input type, an initial state for each input and inclusion in the original entry predicate. The delivered proof also contains the original source admission, the source bounds, the exact statement and the execution theorem. [`delivery_iff`](../LeanC/Native/Coverage.lean#L97) characterizes delivery under the original limits by coverage. [`no_empty_delivery`](../LeanC/Native/Coverage.lean#L101) excludes an empty input type even for a caller choosing a different entry predicate and limits.

The source requirement has already been proved at construction. A caller can additionally compare the derived bounds at a given size with `fitsSourceAt`. All three delivery functions preserve the source proof for every admitted input and take the caller’s input and state domain. `Certified.deliver` keeps the derived bounds intact. `Certified.deliverBy` accepts a Lean proof that the full set of derived guarantees implies the requested ones on the same execution. Neither needs a decidable comparison. [An event restriction](../Examples/NativeAllowed.lean) adds a predicate identifying allowed volatile reads and writes to the existing count limit. Lean proves that the expression evaluates within both requirements and that the Clight statement is unchanged. The caller may permit any superset of the derived events. A policy forbidding the flag read with payload zero fails that inclusion proof.

`Certified.deliverWithin` uses the Boolean check to supply the implication required by `deliverBy`. For each input the caller must exhibit a state in that domain, prove that all such states satisfy the constructor’s precondition, and prove the check succeeds at that input’s size. The result pairs the exact Clight statement with the original correctness proof and the requested execution guarantees. This retains the specific constructor’s source relation and postcondition. It does not turn an arbitrary relation into a semantics for raw syntax.

In [the nested calculation](../Examples/NativeBinary.lean), one sample costs at most 14 steps, the second operand with its two calls costs 36, and the two sequences and operator assignment add five. The [acceptance theorem](../Examples/NativeLimits.lean) covers all proposed step, peak and event limits with a fixed requirement of zero retained bytes. The target check succeeds exactly for step limits of at least 55, peak limits of at least three bytes and event limits of at least nine. The [source construction](../Examples/SourceCall.lean#L322) already requires at least 45 units of work, two reusable cells and nine events. `BinaryAdmitted.inner` and `Admitted.sample` derive the nested invocation and sample obligations under the same work and memory limits. The event condition belongs to this example’s admission predicate. `EventLimit` in the target store records the computed estimates. A uniform source requirement for arbitrary extensions is still open. The delivery check retains the earlier proofs.

The raw syntax constructors accept callee cost functions without proof. All constructors of `Resource.Certified` now consume a LeanC resource proof for the exact expression or assignment. Older standalone lowering helpers can still return ASTs without that interface. Proving the callee contracts, transferring each resource's meaning to actual source executions and requiring the same interface at every public export remain open.

The boundary of the model matters. A single Clight transition can hide arithmetic, temporary storage and work inside an external call. A claim about cycles, physical memory, external work or another target requires an appropriate model and a proof relating it to the emitted artifact. Bounds on intermediate effects hidden inside a transition require additional observations. `Total` covers terminating expressions and requires progress at every unfinished state. Diverging or partial computations need their own specification.

## What can extend today

- A resource author supplies `CResource` composition, `HasCost.cost` extraction and `HasCost.supports` for the allowed axes. Both quantitative and qualitative value claims check the axis. The examples include time, peak memory, energy and exact counts. The author must prove the resource laws and show that the extracted function bounds executions. The store and the composition operations alone provide neither result. [Resource interface](../LeanC/Context.lean) · [Resource proofs](../Examples/Resources.lean)
- A new quantitative representative can live in its own module. `QuantLE` compares growth, `StrictQuantBelow` adds reverse non-inclusion, and the linear example proves its position relative to other representatives. The registry constructor `CComplexityGraph.insert` records a class type and its marker instance. It takes no edge proof. `can_insert_quant_memberships_to_list` checks membership of declared neighbours. The sound insertion predicates require the named endpoints and their representatives to occur in the declaration. They check every quantitative neighbour, including additional strict edges or equalities. The qualitative variant checks the ceiling for the selected axis. [Open extension](../LeanC/Complexity/Quant.lean) · [Worked linear class](../Examples/ComplexityLinear.lean)
- `ResourceAxis` and the base tag table are closed. New resources can project to existing numeric axes. A genuinely new axis, cost domain or machine model needs a broader interface. `QuantLE` equates degree-zero polynomial growth with constant growth. The closed tag order distinguishes those names. Publish quantitative claims using the growth relation. [Base tags and orders](../LeanC/Complexity/Lattice.lean)
- The local `BigO` uses `max (g n) 1`, so constants can satisfy its zero representative. `costInZero` recovers exact zero separately. `IsFiniteCost` holds for every total `Nat → Nat` function by choosing itself as witness. Proof of termination must quantify over executions. The current `UNDECIDABLE` tag imposes no condition. An undecidability theorem would rule out every decider for a specific problem in a defined model. A total cost can grow with input length even if each individual run finishes. Abstract steps also require a target-specific simulation before they yield a cycle bound. [Big-O definition](../LeanC/Complexity/BigO.lean) · [Value-level membership](../LeanC/Complexity/Bridge.lean)

This Lean example exercises the current interface with a new representative in a separate namespace. The theorem classifies the supplied formula. A paper about an algorithm must additionally derive that formula or an upper bound from its executions.

```lean
import LeanC.CostSpec

namespace PublicationExample
open LeanC

inductive NLogN where | label
def nLogN (n : Nat) := n * Nat.log2 (n + 1)
instance : HasQuantRep .time NLogN where rep := nLogN

example : costInClass (axis := .time) StepCost NLogN ⟨nLogN⟩ :=
  BigO.refl nLogN
end PublicationExample
```

## What the discipline requires

These are proposed extensions. Each row has a different mathematical object or quantifier. Standard examples and topic coverage follow Arora and Barak. [Computational Complexity, table of contents](https://assets.cambridge.org/97805214/24264/toc/9780521424264_toc.pdf)

| Kind of result | Missing representation or obligation | What an executable contribution could supply |
|---|---|---|
| Deterministic time/space, parameterized and amortized analysis | Encoded inputs, size measure (bits, words, graph size), machine/step and storage semantics, worst-case quantification over inputs of that size. Multiple parameters need a domain such as `(n,k)`. Amortized bounds quantify over operation sequences and potentials. | A concrete algorithm, correctness relation and derived bound. For retained heap, track both live bytes at exit and peak along the run. |
| Decision, search, counting and approximation | Languages, promise problems, witness relations, counts or approximation guarantees. Define class membership by existence of a machine meeting its correctness and resource obligations. For NP, quantify over witnesses of polynomial length and a polynomial-time verifier. | A decider, verifier, counting procedure or approximation algorithm according to what the paper constructs. An NP verifier alone takes a proposed witness. |
| Reductions, completeness, hierarchy and lower bounds | Encodings, resource-bounded reductions and preservation of yes/no answers or witnesses. A lower bound quantifies over **all** algorithms in the stated model. Unknown inclusions remain hypotheses or open questions. | A constructive reduction can produce a translator. A separation or lower-bound proof can be published as a theorem without a solver. |
| Randomized, average-case and interactive computation | Distributions or coin traces, adversary/prover strategies, error probabilities, quantifier order, expected versus worst-case costs, and amplification conditions. | An algorithm or protocol participant with an explicit randomness/environment contract and proofs of the promised probabilities. |
| Circuits, parallel, communication, oracle and streaming models | Circuit families with size, depth and uniformity conditions, messages/rounds, oracle costs, number of passes and restricted memory access. A finite advice string per size need not have an effective generator. | A uniform circuit generator, protocol or streaming implementation. Prove the costs of the chosen realization and name external oracles. |
| Quantum, algebraic and proof complexity | Model-specific states, gate sets and approximation/error, field or bit cost, or proof systems and proof length. A classical simulation has its own resource bound. | A circuit description/host controller, arithmetic algorithm or proof checker as applicable, with backend assumptions. |

**Proposed architecture.** Keep growth relations as a library. Above them define problems and encodings, models and execution/acceptance, resource measurements of runs, then class predicates and reductions. For example, `L ∈ P` needs a deterministic machine deciding membership of every encoded input and a polynomial step bound in its length. `P ⊆ NP` needs a theorem transforming the membership evidence for arbitrary `L`. Adding markers named `P` and `NP` supplies neither construction. For a time–space tradeoff, both bounds must quantify over the same machine and runs. Two independent existential membership proofs may use different algorithms. Keep model-specific semantics in separate Lean libraries. Connect executable witnesses to LeanC through a refinement theorem with explicit time/space overhead. This permits growth of the theory without requiring every theorem to target C.

## A paper that ships code

The [retired hosted experiment](scoped_allocation.md) counted instructions and peak payload in a local Lean interpreter. The Clight milestone uses CompCert transitions and memory permissions. Each published bound must identify its model and the execution to which it applies. [Clight cost model](clight.md) [Checked artifact and cost model](scoped_allocation.md)

The first [libc delivery target](roadmap.md#libc-as-the-first-library-target) is `memchr`. Convert the search argument to an unsigned byte. The internal statement specifies the smallest matching index or absence. The public result must point into the original object at that index or equal the null pointer on absence. Prove functional correctness, absence of invalid reads, at most `n` byte comparisons and constant auxiliary space in a named model. Bind `n` to the live buffer length and target integer representation. Show that the emitted C preserves the result and state which abstract costs survive translation. Empty input, first/last match and absence have observable outcomes. The mathematical theorem can quantify over all finite inputs. An implementation for a fixed ABI must state its representable lengths and available memory, or provide an encoding that lifts that limit. This example exercises scopes, array certificates, loops, result encoding and resources together.

| At publication | Evidence accompanying the paper |
|---|---|
| Formal statement | A versioned Lean theorem corresponding to each principal claim, with domain, encoding, model, resources, assumptions and dependencies. Conditional, existential and nonconstructive results keep those qualifications. |
| Executable witness | An explicit computable implementation with data and control flow in the supported subset. A proof in `Prop` may be erased. A classical existence proof by itself supplies no runnable witness. |
| Translation | The emitted artifact is built from that same witness. A checked refinement theorem relates source inputs, outputs, effects and failure modes to the generated CompCert Clight AST. Include a cost-transfer theorem for each advertised target bound. Distinguish source-to-C assurance from any downstream compiler guarantee. [CompCert semantic preservation](https://compcert.org/man/manual001.html) |
| Portable C delivery | Publish the exact `.c` files and any headers covered by the [Lean printer theorem](clight.md#output-after-clight). Give the input domain, calling and ownership interface, C dialect, target assumptions and trusted front-end components. Identify which guarantees hold across implementations and which are specific to a target. |
| Reproduction | Pin the sources, proof checker, printer, compiler flags, target ABI and runtime contracts. Provide a build entry point that regenerates the published files. Document how to reproduce tests and benchmarks, including conditions, limitations and artifact revision. |
| Theorem-only publication | Publish the checked theorem and definitions. Release any constructive reduction, generator or checker it contains as its own artifact. |

**Acceptance for the research roadmap.** First reproduce the byte-scan proof and generate its certified code from a clean checkout. Next encode a decision problem and verify a polynomial reduction between specified encodings. Then add a result requiring a new model, such as a randomized guarantee, and demonstrate the extra semantic and backend obligations. The prototype currently supplies only pieces of the first milestone.
