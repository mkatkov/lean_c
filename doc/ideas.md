# LeanC project intent

A LeanC construction should establish its specification as it is built. Ultimately an author should be able to publish an algorithm, its correctness and computational complexity proofs, and production code derived from that same construction. The current focus is **expressions**. These are design requirements. See the [verification inventory](expression_hardening.md) for implemented coverage.

## Construction comes before code generation

**Stage 1 is a LeanC construction.** The author specifies the computation, its input domain, its intended result and the resource requirements. LeanC computes the charges from the construction and proves that they satisfy the context. A resource author defines the model and composition rules once. An algorithm author should never have to recount the work of an expression or its callees. Nontrivial bounds can require mathematical lemmas. If the obligation cannot be proved, construction in that context fails and no code may be produced for it. Generating first and checking a budget later would violate this rule.

**Stage 2 is a reusable correctness theorem.** For every admitted LeanC construction and every input in its domain, the fixed lowering must produce Clight code implementing the specified computation. Prove each case once in the library. Instantiating the theorem must require no new proof about generated code from a client. Extending the language requires the new case and the corresponding resource rules. A new client's algorithm should be able to use the same theorem.

[Signed I32 construction](../LeanC/Construction.lean) and [its lowering theorem](../LeanC/Native/Construction.lean) illustrate the intended separation. A [source-only example](../Examples/SourceComplexity.lean) sets constant work and storage requirements, then lets the operand proofs determine `x + 1` over exactly the signed inputs where it fits. The same expression provably fails a one-unit work limit. [The target client](../Examples/NativeResources.lean) uses `increment.property.assign` with no new correctness proof. The library selects a fresh result slot. [The admission theorems](expression_hardening.md#status-of-the-eight-expression-milestones) establish when a signed I32 or mixed I32/U8 expression has a certificate. The same construction order covers [checked scalars and pure conditionals](../Examples/SourceScalar.lean). LeanC proves both constant bounds and defined results on all inputs. [The target client](../Examples/NativeScalar.lean) only needs `guardReady.assign` to obtain the certified statement. For [static objects](../Examples/SourceObjects.lean), LeanC also derives the storage requirement and checks each selected subscript. For [nested fields](../Examples/SourceFields.lean), LeanC derives the layout from the existing tagged structs, unions and bit-fields. The author supplies an initialized carrier and can use the computed result or prove it equals a specific formula. [Array members](../Examples/SourceArrayField.lean) require initialization on the selected path. For [computed heap pointers](../Examples/SourcePointers.lean), LeanC checks every displacement and the representability of all known live elements before lowering. The cost of an access assumes its input array already exists. [Allocation, resize and release](allocation_contract.md#resource-proofs-before-lowering) have separate source charges. A resize must include both objects while copying and account for the old object's release. A [store and reload](../Examples/SourceStore.lean) can each fit a work limit and exceed it together. Check the combined requirement on the source sequence before requesting either statement as part of that sequence. [Coverage](../LeanC/Native/Coverage.lean) requires the library to construct an initial state for every source input. Extending that interface to every expression family remains a goal. Existing low-level lowering helpers and the prototype C emitter have narrower contracts.

The verified artifact at this boundary is a Clight syntax tree. Assembly and portable C text are separate possible outputs. Each needs a preservation theorem from the verified tree before it can carry the same guarantee. [Output choices](clight.md#output-after-clight)

## Computational complexity belongs to LeanC

**Every certified expression must derive time and memory bounds in LeanC before lowering.** Its context can require additional resources. The same rule applies to literals, variables, operators, calls, and expressions that contain calls at any depth. Statements and functions inherit the obligations of their constituents. The client should be able to prove a complexity bound without generating code, importing Clight, or running a test.

1. Specify the input domain, the size measure `n`, and the units. The standard model charges constant work for a fixed-width arithmetic operation, conversion, index operation or memory access. Evaluating the operands is additional work. A size-dependent operation needs a bound as a function of its input.
2. Use [`CResource`](../LeanC/Context.lean) to define how each resource starts and combines through sequencing and alternative paths. Use `CContext` and `RStore` for the resources selected by the context. Time and memory remain mandatory even in an otherwise empty context. A new resource supplies the meaning of its costs, the charges for relevant operations and proofs that its composition rules are sound.
3. For numeric bounds, [`HasCost`](../LeanC/Context.lean) projects a resource to a function of size. [`CostSpec`](../LeanC/CostSpec.lean) connects the concrete bound to its [growth class](../LeanC/Complexity/Bridge.lean). Both must refer to the same computation and input domain. A proof of an upper bound does not imply a tight bound.
4. Prove that the actual CompCert Clight lowering implements that computation, including definedness, types, values, locations, memory effects and observable traces as applicable. A Clight transition can evaluate a whole arithmetic tree. Its count describes the lowering and cannot define LeanC work. A claim about a target-specific quantity needs a proof in the corresponding model. Precise hardware timing belongs in an additional `CResource` with a hardware model.

**Adding a resource.** The resource author supplies [local prices and composition proofs](complexity_extensibility.md#requesting-an-additional-source-bound). The algorithm author requests the cap with `ctx.limiting prices law limit`. Work, memory and all earlier requirements remain in force. The constructor derives the charges for the actual expression, including any writes and returns. A stored value in `RStore` alone does not specify a limit. A new requirement needs an explicit model. For an internal call, check the price against the executable body at that slot. [An underpriced body](../Examples/SourceCall.lean#L444) must fail even with a large outer budget.

### Example with a nested call

For `a + f(x)`, a source time bound under unit-cost dispatch and addition is

```text
T(a, n) + T(x, n) + T_f(size of x) + 1 + 1
```

Charge any conversions too. Use the callee's proved contract at the actual argument size, or prove that a bound in the caller's size covers it. If the operands and conversions take constant work and the callee takes linear work in `n`, the sum is in `O(n)`. Replacing the addition with an array subscript leaves the work of the call in the bound. A conditional charges its guard and the chosen arm. A uniform upper bound can use the more expensive arm.

[A machine-checked example](../Examples/SourceComplexity.lean) derives the bound for variable operands and a callee contract in the caller's size. [The generic resource theorem](../LeanC/ExprResource.lean) covers every expression tree. The example uses only LeanC imports and can be built with `lake build +Examples.SourceComplexity`.

[A function with two computed arguments](../Examples/SourceCall.lean) passes the results of two volatile computations to a checked integer sum. Its [client](../Examples/NativeArguments.lean) consumes the source proof for the full invocation, including an event bound. A six-event allowance alone would be insufficient if either standard bound failed.

[The integer call example](../Examples/SourceCall.lean) derives the callee contract directly from its checked body. The source theorem `fits_iff` proves that a budget of 17 work units or zero scratch cells rules out construction of the full array read. [The client](../Examples/NativeCallIndex.lean) receives the same Clight code when its context also requires silence.

A call may also change the state used by its consumer. Specify this dependency during source construction. In [the writable table example](program_as_proof_audit.md#which-table-does-the-subscript-read), the index comes from a cell that the call just wrote. Bounds must hold for that value. The implementation proof must carry precisely the resulting memory to the caller’s load. The same rule applies when an earlier argument changes a later argument’s input. [The ordered argument construction](program_as_proof_audit.md#does-each-argument-need-a-new-lowering-rule) indexes a checked consumer by the actual values obtained after each update and conversion. Two separately valid calls on the original memory would fail to justify this computation.

[A store and reload through a computed pointer](../Examples/SourceCallStore.lean) illustrates repeated use. When the address expression calls a function, evaluating the address again must charge the function again. A proof for the write alone cannot authorize the pair.

Memory has its own composition rule. Reusable temporary storage can take a maximum. When an earlier operand keeps storage live, include that storage while evaluating the next operand. Distinguish the peak from the amount still live at exit. A fixed-size access can reach a large allocation.

### What a constant-time requirement means

For a fixed expression built entirely from constant-cost operations, the number of operations is bounded independently of input size. LeanC should prove this automatically. The size of the expression itself can affect the constant. A loop-free function can call a function with a linear contract or make an external call with unknown cost. Neither is sufficient evidence for an `O(1)` time requirement. A loop with a fixed bound can still be constant time. Complexity and data-independent timing for security are different properties.

### When a branch can be undefined

Use the proof of the guard to determine the domain on which each operand needs a value. In [`n && (n / n)`](clight.md#what-a-guarded-expression-proves), the right operand receives a proof that `n ≠ 0`. Reversing the guard must change that obligation. An unreachable arm still needs well-typed syntax. Its empty input type cannot justify a standalone export. The whole expression needs a nonempty input type, its source resource proof and a defined result on every input. LeanC must establish those facts before lowering.

### Before changing a constructor

- Locate the existing declaration, expression, typeclass instances and resource rules. Reuse them and add missing evidence at the point that needs it.
- Check that the same LeanC expression has the same standard cost if its Clight lowering changes. Check nested calls, argument conversions, conditional paths and live storage. A missing callee contract must remain an explicit assumption or prevent a closed guarantee.
- Separate the LeanC complexity theorem from the proof about the delivered Clight code. Both must cover the same admitted inputs. State which quantities any additional target proof measures.
- If a change would alter these guarantees or the intent is ambiguous, explain the choice and ask the project owner before changing the design.

[Resource implementation and gaps](complexity_extensibility.md#resources-at-expression-construction) · [Wider computational complexity goals](complexity_extensibility.md#what-the-discipline-requires) · [Publication criteria](complexity_extensibility.md#a-paper-that-ships-code)

## Proofs

Represent C concepts with Lean types. Express restrictions through typeclass instances and proofs that refer to the actual operands and declarations. For example, selecting a field must establish that its declaration exists in the chosen aggregate and that its type matches the selection. A typeclass instance should carry enough evidence to justify the operation it enables.

## Program is a proof of specs

The intent is for construction in Lean to establish the stated guarantees. Each instance used for typing must carry or derive the semantic fact its users rely on. A certified program pairs executable data with a proof about that data. The emitter lowers the data to CompCert Clight. Target theorems refer to that AST and CompCert’s evaluation and memory rules under the stated assumptions. A C printer is an optional interface.

Today [`CFunc.Body`](../LeanC/Func.lean) retains a prepared expression indexed by its prototype’s parameter scope. The supported bodies are pure integer control, floating control and checked scalars. Each [body constructor](../LeanC/Func.lean#L129) requires `ctx.forReturn`. The original context must accept both the expression and the complete return. [One input-dependent example](../Examples/SourceScalar.lean#L203) proves that switching constructors cannot evade a work or storage cap. The function’s declared cost also counts one return and keeps one source cell per parameter live throughout evaluation. The caller counts dispatch and argument conversions. [The usage theorem](../LeanC/CallUsage.lean) tracks those charges on individual paths. A source cell is an abstract slot. Clight frame bytes are accounted for separately. A measurement or external assumption can support cost analysis. Neither can supply an executable definition.

For effects, [`SequentialProcess`](../LeanC/Processes.lean) indexes a sequence by the state transformation of its operations. The type of [`CReturn`](../LeanC/Stmt.lean) also records which value is read after that transformation. The [resource theorem](../LeanC/OperationSequence.lean) covers the entire sequence and return. An executable `CFunc.withSteps` requires a supported interpretation and its source admission proof. The first interpretation supports any nonempty sequence of copies within one writable integer table, then reads a cell as I32. One declaration fixes every index and every occurrence of the table. [The example](../Examples/SourceObjects.lean) uses the same body as a callee and as a program entry point.

[`ProgramMeetsSpec`](../LeanC/Program.lean) requires an executable definition for every registry position, checks the entry and call obligations, and enforces the program’s source requirements on the maxima of the declared function costs. [`body_lowering`](../LeanC/Native/StaticConstruction.lean) recovers the covered assignment for an expression body or a one-function Clight program for a returning sequence. A fully verified program also needs scope, layout, memory safety, functional correctness and emission theorems. The current milestone establishes these obligations first for expressions. The publication goal is to release an algorithm's checked mathematical construction and production implementation together. [Roadmap](roadmap.md) · [Publication plan](complexity_extensibility.md)

## Scopes and types

**The context is an ordered enumeration of typed entries. Only the printer chooses identifier spellings.** Reuse [`CVarRef Γ α`](../LeanC/Variables.lean) for both objects and functions. A reference carries its position and the proof `(CContext.bindings Γ)[toNat]? = some α`. Two references to the same slot have equal types. Adding resource requirements leaves those bindings unchanged.

For a call, `α` is the existing `CFunctionType params false result`. `exprCalls_declared` proves this lookup for every call collected anywhere inside any `CExpr`. The argument at position `i` must have the type selected by the parameter scope at `i`. The body or external contract supplies a signature and resource bounds. [`CFunc.invoke`](../LeanC/Func.lean) requires that signature to agree with the reference. [Program resolution](../LeanC/Program.lean) checks the signature and both costs at the same global slot. `ProgramCallsResolve.same_slot` proves that two call sites at the same position agree on all three, even in different bodies. The prototype registry uses a flat list of functions. A function referring to that list must preserve the relevant positions in its own scope. General linking across different scopes still needs a proved mapping.

A slot proves identity within its context. It does not establish the behavior of a function. A checked call also needs defined arguments, a justified body or an explicit external contract, and a proof that the Clight identifier resolves to the correct implementation. [Paired calls](../LeanC/IntegerPair.lean) to the same slot must agree on the body and contract.

Evaluate and charge [operators](../LeanC/Ops.lean) by their typed cases. Never classify an operation by parsing its printed token. A change to the [printer](../LeanC/Printer.lean) must leave declaration lookup, evaluation, resource proofs and Clight lowering unchanged. A verified text exporter will also have to prove that its spelling choices preserve binding and avoid capture.

Literal contents are program data. A string literal contributes its UTF-8 bytes and terminator to the initialized object. The older Rocq interchange codecs and experimental C99 parser also handle text at their respective boundaries. None of these strings identifies a LeanC binding.
