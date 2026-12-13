# lean_c

LeanC uses Lean 4 to construct typed programs. The verification target is **CompCert Clight**. The current milestone on `expressions` is to prove what the generated Clight expressions evaluate to under CompCert’s own rules. A publication artifact should eventually include the algorithm, its proofs and its implementation.

**[Project intent and constructor checklist](doc/ideas.md)** · Prove computational complexity in LeanC before lowering. Every certified expression must derive time and memory bounds through `CResource`, including the cost of calls nested inside operands. The context can require additional resources. Clight proofs establish what the generated code does. Precise timing requires a separate hardware model.

[Build the source construction](Examples/SourceComplexity.lean) before requesting code. For `x + 1`, Lean infers the expression from the variable, literal and addition proofs. `CExpr.constructI32` derives the resource proof under constant work and storage requirements. A one-unit work limit provably excludes this construction. A loop-free expression can still call a linear function. Lean proves that a nested call with that contract cannot produce a `Certified` value in the constant-time context. [One lowering theorem](LeanC/Native/Construction.lean) covers every expression with the signed-I32 source contract, including all matching inputs, and [the client](Examples/NativeResources.lean) invokes it without a per-expression Clight proof. [Scope and output formats](doc/clight.md#output-after-clight)

[Signed expression certification](LeanC/Native/Construction.lean) now has an exact admission theorem. A certificate exists precisely when the domain is inhabited, the source charges satisfy the context and the specified result holds on every input. For example, [the source proof](Examples/AllocationOperands.lean) rejects `n / n` over a domain containing zero and admits `n && (n / n)`. [The target proof](Examples/NativeControl.lean) covers the delivered statement.

[Executable functions](LeanC/Func.lean) can store a prepared expression or a returning sequence. For pure scalar and control bodies, [the library](LeanC/Native/Coverage.lean) supplies the existing covered assignment. [Closed registries](doc/clight.md#closed-expression-registries) link parameterless expression functions across modules and prove execution from startup to the selected signed-I32 result. For [ordered copies in a writable table](Examples/SourceObjects.lean), [the same body](Examples/NativeArrayAfter.lean) supplies a caller’s index and an entire one-function Clight program with an initialization-to-exit proof. The [audit](doc/program_as_proof_audit.md#which-table-does-the-subscript-read) explains how the state transformation determines the result. General linkage and correctness of the C printer remain open.

[Scalar functions](doc/clight.md#scalar-returns-over-integer-parameters) reuse the same expression compiler for parameter reads and caller temporaries. [A U64 input](Examples/SourceScalar.lean#L161) gives a binary64 result. Lean proves when the expression, function and call each fit the available work and memory, then [proves the caller receives the specified bits](Examples/NativeScalar.lean#L89).

[Checked scalar and conditional constructions](Examples/SourceScalar.lean) use the same order. For example, a binary32 guard selects a binary64 result and skips a potentially undefined division. LeanC proves definedness on all U64 inputs and derives constant work and storage bounds. [The target theorem](Examples/NativeScalar.lean) proves the exact result for every such input. [Eight expression milestones](doc/expression_hardening.md#status-of-the-eight-expression-milestones)

[Guarded expressions](doc/clight.md#what-a-guarded-expression-proves) use the value of the guard to determine which inputs require an operand proof. For `n && (n / n)` the quotient only receives nonzero inputs. Lean rejects [the same quotient under logical OR](Examples/SourceObjects.lean#L81) on the full U64 domain. [Delivery](LeanC/Native/CertifiedLimits.lean#L147) retains the original source proof and requires a nonempty input type.

Objects and functions share [typed context references](LeanC/Variables.lean). Every call retains its typed arguments. [Lean proves](LeanC/Func.lean) that each call found in an expression uses its declared slot and signature. The [printer](LeanC/Printer.lean) assigns textual identifiers and operator spellings.

**The primary target is x86-64 Linux Clight in CompCert4Lean.** Lean checks the original signed-I32 arithmetic expressions and the checked U8/I32 constructors against the exact Clight expressions returned by the compiler interface. For each defined input the target has the declared type and a unique value. This includes truncating division and remainder, byte promotion and narrowing modulo 256. The theorem applies to the AST under the pinned semantics. Compiling printed C or running a binary involves additional steps. [Native proofs](doc/clight.md#clight-in-the-lean-kernel)

**One [certificate](LeanC/Native/ScalarExpr.lean) serves general integers, floating literals, floating conversions and mixed scalar expressions.** A [source proof](LeanC/ScalarConstruction.lean) establishes the specified value across an inhabited input domain and the resource bounds in the chosen context. [Lean proves](LeanC/Native/Coverage.lean) exactly when such a term has a certified lowering. It constructs an initial environment for each input and identifies the expression in the delivered assignment.

`certifyInteger` uses this rule for every prepared `CheckedInteger` tree, including all 64 pairs of signed and unsigned 8-, 16-, 32- and 64-bit conversions. Lean proves the common type for mixed arithmetic and comparisons, the promoted result type for shifts, and the unique value for every admitted input. Character bytes use U8 in this interface.

[`certifyFloatLiteral`](LeanC/Native/ScalarExpr.lean) preserves every binary32 and binary64 bit pattern, including both zeros and all NaN payloads. The proof covers direct `CExpr.lit` uses of `floatBits`. [`FloatCode`](LeanC/Native/FloatUnary.lean) also certifies unary minus, logical negation, [same-format comparisons](LeanC/Native/FloatComparison.lean), [format casts and mixed comparisons](LeanC/Native/FloatFormat.lean) and [casts to integer](LeanC/Native/FloatToInteger.lean). `certifyFloat` uses the same rule for every prepared `CheckedFloat` term, including integer-to-floating casts with nearest-even rounding. [Arithmetic](LeanC/Native/FloatArithmetic.lean) covers addition, subtraction, multiplication and division at the common precision, including subnormal rounding and x86-64 NaN selection.

[`certifyScalarExpr`](LeanC/Native/ScalarExpr.lean) returns the actual Clight AST and a proof for every prepared x86-64 `CheckedScalarExpr`. The [domain theorem](LeanC/Native/ScalarDomain.lean) also covers failed casts inside nested expressions with defined leaves. The [mixed-precision example](Examples/NativeScalar.lean) proves that `((float)(n % 2) + 1.0) / 2.0f` yields exactly 0.5 for every even U64 input and 1.0 for every odd one. Its [LeanC construction](Examples/SourceScalar.lean) costs 11 units of work and zero scratch cells. A limit of 10 rules it out before lowering. See the [eight milestones](doc/expression_hardening.md#status-of-the-eight-expression-milestones) for remaining work.

[`Control.certify`](LeanC/Native/ControlConstruction.lean) covers integer conditionals, `&&` and `||` for signed and unsigned 8-, 16-, 32- and 64-bit operands. It requires a prepared source proof for every declared input under the chosen resource limits. The conditional applies C's usual arithmetic conversions to its arms. Logical results are signed I32. Lean proves the exact number of Clight transitions, the result temporary, unchanged memory and an empty trace. For example, `n && (n / n)` takes two transitions at zero and three otherwise. The proof never requires division by zero. [Guarded division](Examples/NativeControl.lean)

[`certifyLocalAddress`](LeanC/Native/LocalAddress.lean) returns the Clight lvalue and address for a declared scalar local. Lean proves the exact fresh block, byte extent, alignment and pointer, and proves that frame release revokes the permissions. [Addressable locals](doc/clight.md#addressable-locals)

[LeanC field construction](Examples/SourceFields.lean) computes the size, alignment, byte offset and bit position from existing declarations. It derives a nonvolatile read from the initial carrier and checks integer writes to packed fields. [Array members](Examples/SourceArrayField.lean) support fixed and conditional indices into partially initialized arrays. The [layout proof](LeanC/Native/FieldLayout.lean) and [coordinate proof](LeanC/Native/FieldCoordinates.lean) connect these calculations to x86-64 Clight.

[`certifyPath`](LeanC/Native/NestedFields.lean) checks local selections through the existing tagged structs, unions and bit-fields. Lean proves exactly when CompCert registers the declarations and which lvalue Clight selects given the root binding. [`PathCorrect.live`](LeanC/Native/FieldStorage.lean) proves alignment and containment of each field and its complete carrier under frame allocation. [`certifyFieldReadIn`](LeanC/Native/CertifiedField.lean) proves the value of initialized nonvolatile reads and supplies the same resource guarantees as the other certified constructors. [`certifyBitUpdateIn`](LeanC/Native/CertifiedUpdate.lean) assigns a checked integer to an initialized writable nonvolatile bit-field. It proves the stored result and preservation of disjoint slices in the same carrier.

[Local and static objects](Examples/SourceObjects.lean) also have independent source contracts. [Coverage](LeanC/Native/Coverage.lean) constructs a matching state for each input. [Literal pools](LeanC/Native/StaticPool.lean) derive global names, distinct blocks and initializer byte totals. [The guarded read](Examples/NativeIndex.lean) uses the same installed table on all U64 inputs.

[`certifyStaticIn` and `certifyStaticIndexIn`](LeanC/Native/CertifiedStatic.lean) cover UTF-8 strings and all eight fixed-width integer table types. Lean proves the global byte count, initialized contents, lifetime across local frames and the unique result of a fixed-index read. [Examples with a signed table and an embedded zero](Examples/NativeStatic.lean)

[`certifyComputedIndexIn`](LeanC/Native/CertifiedComputedIndex.lean) also accepts a runtime integer index with a proof of bounds for every admitted input. The index may include conditional and short-circuit evaluation. [The guarded table example](Examples/NativeIndex.lean) proves `table[n && (n / n)]` reads the first element at zero in two Clight transitions and the second otherwise in three.

[Scalar assignments](doc/clight.md#ordinary-scalar-stores-and-reloads) cover nonvolatile fields and computed heap pointers. A first write can initialize an unknown cell. LeanC checks the two operands, the write and the combined budget for a later read. The [source proof](Examples/SourceStore.lean) gives the exact work threshold for a nested byte assignment followed by a reload. The [Clight proof](Examples/NativeStore.lean) also covers an input-dependent binary32 store and reload.

[A checked integer call](doc/clight.md#calls-in-assignments-and-pointer-displacements) can supply the value to store or the final pointer displacement. For a U16 array of length `n`, the [source example](Examples/SourceCallStore.lean) moves from one past the end back to the first cell using a call that returns `-n`. A store and reload call the function twice. LeanC requires at least 27 work units and one scratch cell. The [Clight proof](Examples/NativeCallStore.lean) establishes the returned value for every admitted length. [A second example](Examples/SourceDoubleCall.lean) uses another call to compute the stored value. LeanC derives the combined requirement of 31 work units and one scratch cell. [The target proof](Examples/NativeDoubleCall.lean) shows the first call’s result survives the displacement calculation.

[Allocation, resize and release](doc/allocation_contract.md#resource-proofs-before-lowering) have source proofs of work and live storage for fixed scalar layouts. [The source example](Examples/SourceAllocation.lean) proves a constant memory requirement when all granted requests fit 32 cells. [The Clight statements](LeanC/Native/AllocationConstruction.lean) come with reusable correctness proofs for the prepared requests.

[`certifyHeapReadIn`](LeanC/Native/CertifiedPointer.lean) and [`certifyHeapStoreIn`](LeanC/Native/HeapAssignment.lean) cover initialized scalar reads and checked integer assignments through live pointer variables. The [heap example](Examples/NativeHeap.lean) allocates `n` unsigned 16-bit elements, stores the converted count, reads it back and frees the block. Lean proves at most 14 Clight transitions, at most `2n + 8` new live bytes, zero retained bytes and zero events. A [closed program for each positive signed 64-bit count](Examples/NativeHeapMain.lean) supplies the input as a literal and returns `n % 65536` within 21 transitions. [Scope and assumptions](doc/clight.md#dynamic-storage-and-pointer-access)

[Pointer construction](Examples/SourcePointers.lean) proves bounds for every intermediate offset, the selected element and constant work and temporary storage for each access. [The lowering](LeanC/Native/PointerConstruction.lean) constructs matching Clight states for all these inputs. A [conditional pointer](doc/clight.md#choosing-a-pointer-before-an-access) can select between two typed slots. [Direct and computed accesses](doc/program_as_proof_audit.md#do-direct-and-computed-pointers-duplicate-lowering) share one Clight emitter. The [second heap program](Examples/NativeOffset.lean) writes by stepping back from one past the array and reads by counting forward from its base. Lean proves the addresses agree, including for a single element. The two branch decisions raise the bound to 23 transitions with the same memory and event limits.

[`certifyBranchIn`](LeanC/Native/CertifiedBranch.lean) combines two certified integer results and their resource proofs. In [`flag ? *ptr : -1`](Examples/NativeBranch.lean), a zero flag requires no pointer evidence. The [allocation example](Examples/NativeAdmission.lean) uses the same branch rule for a conditional call to `malloc`. A nonpositive count skips the admission input. A refused request leaves memory and temporaries unchanged.

A [fixed Clight program](Examples/NativeVolatileMain.lean) reads a volatile flag, reads a second input only when the flag is nonzero, writes the low byte of the selected result and returns the signed result. [Lean proves both directions](Examples/NativeVolatileRuns.lean) between the input specification and observable outcomes. The program takes at most 12 Clight steps, makes zero additional bytes live and emits at most three events. [Short-circuit proofs](Examples/NativeShortCircuit.lean) also cover volatile operands of `&&` and `||`, including a skipped read whose global can be absent. [Volatile access rules and the 64-bit input condition](doc/clight.md#volatile-scalar-globals)

[Packed field assignments](Examples/SourcePackedCall.lean) can use the results of checked integer calls. Lean checks their combined charges before lowering and proves that [the second access](Examples/NativePackedCall.lean) uses the updated word, even through an overlapping union member. [Which files build the code?](doc/program_as_proof_audit.md#does-a-second-field-access-duplicate-lowering)

[Passing an updated value to a call](doc/clight.md#passing-an-updated-value-to-a-call) works for overlapping packed fields and computed heap addresses. The checked construction determines the argument from the actual store and derives the [combined resource bounds](doc/complexity_extensibility.md#charging-a-load-inside-a-call).

[A sum of two calls](Examples/NativeCall.lean) uses that input-dependent function as both operands. Lean verifies each linked call, both signed 64-bit conversions, the addition and the ordering of observable events. The expression takes at most 33 Clight transitions. Including entry and return, `main` takes at most 37. Both have zero additional live bytes and at most six events. [Call signatures and proof scope](doc/clight.md#calls-inside-expressions)

[Integer function construction](LeanC/IntegerCall.lean) derives the prototype and costs from a checked return expression over any finite list of fixed-width integer parameters. The [Clight library](LeanC/Native/IntegerCall.lean) builds the function and proves parameter binding, the returned value and frame release. The same proof now handles the identity, reversed index and promoted sum.

[A call with two computed arguments](Examples/NativeArguments.lean) passes those observations to `combine` as an unsigned byte and an unsigned 16-bit integer. [LeanC proves](Examples/SourceCall.lean) that this expression satisfies the requested limits exactly when they allow at least 31 work units, two source cells and six events. Each converted call costs 12 work units, the sum and return cost six, and dispatch costs one. Lean verifies the argument order, both conversions, both parameter loads, the sum and frame release. The call takes at most 36 Clight steps and the whole program at most 40. Both have a peak of three additional live bytes, zero retained bytes and at most six events.

[An array field in a nested struct and union](Examples/NativeArrayField.lean) reuses the existing declarations. For [a function call in the subscript](Examples/NativeArrayAfter.lean), Lean proves the returned element for every admitted input and every array content. The read takes at most 11 Clight steps, adds at most four live bytes for the parameter, retains none and emits no events. The caller’s 16-byte object already exists when the expression starts.

[A call that modifies its own table](doc/program_as_proof_audit.md#which-table-does-the-subscript-read) shows why evaluation order matters. Copying the first cell into the last changes `[2, 0, 1]` to `[2, 0, 2]`. Both the returned index and the caller’s load must use the updated memory. The [source constructor](Examples/SourceObjects.lean) rejects an out-of-bounds result or an insufficient budget before lowering.

[Calls in arguments](doc/program_as_proof_audit.md#does-each-argument-need-a-new-lowering-rule) may select the same or different typed functions that update one table. From `[2, 0, 1]`, [the two distinct functions](Examples/SourceCall.lean#L487) give a sum of 2 in one order and 0 in the other, at the same cost. [The source limits](Examples/SourceCall.lean#L507) for the first order are 34 work units and 3 cells. [The Clight proof](Examples/NativeArrayAfter.lean#L197) covers every valid three-cell input. [Why evaluation order matters for printing](doc/program_as_proof_audit.md#which-order-does-the-printer-preserve).

[An integer callee in a subscript](Examples/SourceCall.lean) now needs only a checked LeanC body and argument. LeanC derives its call costs and proves the complete read fits exactly those budgets allowing at least 18 work units and one scratch cell. [The Clight client](Examples/NativeCallIndex.lean) obtains the statement with its execution and coverage proofs, including the effect of the U8 parameter frame.

[Source contexts can require more resources](doc/complexity_extensibility.md#requesting-an-additional-source-bound). Lean proves that the two-sample addition needs at least 31 work units, 2 cells, 6 events and 3 dispatches under the selected models. [A five-event cap](Examples/NativeArguments.lean#L55) prevents construction of a certified statement for any target estimates.

**Every certified expression must carry time and memory bounds.** [`certifyScalarIn`, `certifyControlIn` and `certifyLocalAddressIn`](LeanC/Native/CertifiedExpression.lean) provide that interface for checked scalars, integer control and addresses of scalar locals. Their contexts can require additional resource proofs. [An example extension](Examples/NativeResources.lean) counts observable events. For every 16-bit carrier value, `Field.nested_read` proves a nested five-bit read returns the low five bits in one Clight transition with no new live bytes or events. [Writing and reading that same field](Examples/NativeUpdates.lean) takes at most four transitions including sequencing. The value comes from an independent U64 input. Calls with nonscalar arguments and enforcement across every export remain open. [Model and composition rules](doc/complexity_extensibility.md#resources-at-expression-construction)

[LeanC checks the budget before lowering](Examples/SourceCall.lean) for the unsigned expression that combines a third sample with the two-argument call. For addition, subtraction and multiplication, the limits must allow at least 45 work units, two reusable cells and nine events. [Every admitted budget gives the same Clight statement](Examples/NativeBinary.lean). Its execution takes at most 55 Clight steps and three additional bytes at peak, with zero retained bytes. [An optional comparison](Examples/NativeLimits.lean) checks further limits on this certificate. [What the limits measure](doc/complexity_extensibility.md#checking-limits-before-export)

[A context can also restrict which events may occur](Examples/NativeAllowed.lean). The same Clight expression retains its time, storage and event-count proofs. The additional predicate needs no numerical cost or Boolean comparison.

[Additional target bounds](Examples/NativeGrowth.lean) use the existing growth classes to describe Clight executions. The nested calculation has constant bounds on steps, additional live storage and events. For the allocation example, Lean proves a linear space upper bound in the element count and a constant Clight step bound. Both proofs retain the concrete limits for small inputs.

The repository pins Lean 4.37.0-rc2 and CompCert4Lean at `7bf26a4`. Build the native proofs and inspect their assumptions with

```bash
lake build +Examples.NativeAllowed +Examples.NativeResize +Examples.SourceComplexity +Examples.SourceScalar +Examples.SourceObjects +Examples.SourcePointers +Examples.SourceFields +Examples.SourceArrayField +Examples.SourceAllocation +Examples.SourceStore +Examples.NativeStore +Examples.SourceCall +Examples.NativeCallIndex +Examples.SourceCallStore +Examples.NativeCallStore
lake env lean Clight/CompCert4LeanProbe.lean
```

## Coverage being migrated from Rocq

The remaining AArch64 work uses separate Lean source and Rocq target proofs. Their common expression encoding leaves a mathematical correspondence obligation when combining them. The published allocation program has its own Rocq proof for its exact Clight AST. The [migration plan](doc/expression_hardening.md#retiring-the-rocq-build) tracks what must be preserved before deleting the `.v` files. [Proof boundary](doc/clight.md#how-the-two-kernels-interact)

In the legacy build, checked integer and floating expressions support nested casts in both directions. The proofs cover nearest-even rounding, truncation, the exact failure domain and narrowing, including conversion between the two floating formats. Floating negation, logical negation, all six comparisons, addition, subtraction, multiplication and division are certified on arbitrary checked operands. [Floating literals and casts](doc/clight.md#floating-point-literals) · [Unary operators](doc/clight.md#floating-unary-operators) · [Comparisons](doc/clight.md#floating-comparisons) · [Arithmetic](doc/clight.md#floating-addition-subtraction-and-multiplication) · [Division](doc/clight.md#floating-division)

A checked local address identifies the fresh block allocated by Clight and the extent released at scope exit. For structs and unions with ordinary scalar members, Lean field selection checks the declared member and Rocq certifies the resulting Clight declaration, qualified type, offset and live storage range. [Local addresses](doc/clight.md#addressable-locals) · [Member projections](doc/clight.md#struct-and-union-member-locations)

The Rocq allocation constructor returns a CompCert Clight program paired with a proof of its behavior for every admissible input. The example reads a count, handles a denied request, and on success writes and reads `n % 127` in a freshly allocated block before freeing it. [Clight program and contract](doc/clight.md)

```bash
lake build Examples.ClightAllocation
sh Clight/check.sh
```

To export the checked module, run `lake -q exe emitClightAllocation`.

The previous hosted C99 experiment has Lean proofs about a local interpreter. Its instruction counts and allocator replies belong to that model. [C99 experiment](doc/scoped_allocation.md)

## Project guide

The [program-as-proof audit](doc/program_as_proof_audit.md) covers every repository file. It traces an expression from construction to delivery, [compares overlapping lowerings](doc/program_as_proof_audit.md#which-files-duplicate-lowering) and includes Lean counterexamples showing where the current guarantees fall short.

- [Roadmap and acceptance criteria](doc/roadmap.md) covers all nine stages, their dependencies and the current milestone.
- [Expression constructor inventory](doc/expression_hardening.md) lists what a client can construct today and the hardening cases for each public path.
- [Allocation contract](doc/allocation_contract.md) explains how to allocate from computed expressions, handle failure and carry live blocks between states.
- [Complexity and publication plan](doc/complexity_extensibility.md) evaluates the existing cost library and the extensions required for results across computational complexity.
- [Module guide](doc/modules.md) maps these responsibilities to the source. [Design notes](doc/ideas.md) record the original motivations.

## Testing and examples

Build the default target and run all six suites from the repository root.

```bash
lake build
./.lake/build/bin/test
```

The runner stops at the first failure. The tests under `Tests/` also serve as usage examples. `TestEmit` invokes a system C compiler and runs the generated arithmetic demo. A second C99 harness checks observable arithmetic, cast and table-index results. [Runner](test.lean) · [C smoke test](Tests/TestEmit.lean)

To add a suite, define `test : IO UInt32` in its namespace in `Tests/MyExample.lean`, import the module in `test.lean`, and add `MyExample.test` to the list passed to `runAll`. Return zero for success.
