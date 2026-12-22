# Is a LeanC program a proof of its specification?

[Removal record](removal_review.md) · [Architecture audit](#architecture-audit-of-all-lean-modules) · [Why 162 native modules?](#why-are-there-162-files-in-leancnative) · [Start with types](#from-types-to-expressions) · [Reduction and printer review](#reduction-from-leanc-to-clight) · [Program proof through printing](#carrying-the-program-proof-to-c) · [Search the Lean declarations](lean_review.html) · [All 317 files](#file-inventory) · [Jump to a file group](#jump-to-a-file-group) · [Lowering comparisons](#which-files-duplicate-lowering) · [Nested writes](#can-one-writer-call-have-two-lowerings) · [Review order](#review-order) · [Lean counterexamples](#reproducing-the-counterexamples)

**Only some constructions establish the intended specification.** A raw `CExpr Γ α` can represent `1 / 0`. Lean [rejects it as a stored body](../Examples/AllocationOperands.lean#L240) even though its resource bounds hold. It [accepts and implements](../Examples/NativeControl.lean#L121) `0 && (1 / 0)` because the division is unreachable. The distinction is in the evidence the constructor requires.

**Yes, some files duplicate lowering.** The [historical comparison](#where-do-two-files-independently-choose-clight-syntax) records eight areas where the retired Rocq code and Lean independently chose Clight syntax. Within Lean, [a machine-checked example](#can-one-writer-call-have-two-lowerings) has one typed source call, two accepted constructions and two different caller statements. They link the same writer. One passes the locals directly. The other saves the arguments first. A [call-free conditional](#does-a-branch-copy-the-calls-that-follow-it) can also take different routes.

**How to tell what repeats.** Follow the function that chooses the Clight nodes. For example, [the source writer rule](../LeanC/CallStore.lean#L1087) specifies which memory the next operand sees. [The emitter](../LeanC/Native/HeapCallStore.lean#L1517) builds the statement. [The execution proof](../LeanC/Native/HeapCallStore.lean#L1771) establishes that the statement implements the rule. All three recurse through the operands. Only the emitter chooses instructions. A second lowering exists when another path makes that choice independently, as [the direct caller](../LeanC/Native/HeapCallStore.lean#L645) does for argument storage.

| Finding | Evidence | Consequence for review |
|---|---|---|
| Historical translations | [Eight comparisons](#where-do-two-files-independently-choose-clight-syntax) distinguish the retired implementations from the current Lean builders. | Preserve the [unmatched claims](rocq_lessons.md) as explicit gaps. |
| Shared integer operators | [Two traversals](#does-arithmetic-over-calls-need-another-integer-compiler) use one set of builders. | Keep the call traversal's statement order and fresh temporary for each use. A repeated call still executes every time. |
| C output | The [retired printer](removal_review.md) could discard an entry result or lose [argument order](#which-order-does-the-printer-preserve). | A future printer must preserve the delivered Clight program through recovery from the emitted bytes. |
| Duplicate native return removed | The [registry and scalar function compiler](#does-linking-the-registry-compile-the-expressions-again) used different return sequences for the same parameterless scalar. Lean now proves that the two functions are equal. | Keep the shared implementation and equality theorem. The control and scalar leaf comparisons now agree for all fixed-width integer and floating results. |
| Shared native lowering | [Registered calls](#does-calling-a-registered-function-add-another-lowering), [packed stores](#does-a-second-field-access-duplicate-lowering), [heap access](#do-direct-and-computed-pointers-duplicate-lowering) and [widening addition](#how-does-the-widening-sum-reuse-the-binary-rule) each reuse an existing builder. | Look for repeated linkage and memory proofs before merging files. Preserve each consumer’s preconditions. |
| Different mathematical obligations | [Source costs](#do-the-resource-traversals-duplicate-lowering) and [target execution](#does-linking-the-registry-compile-the-expressions-again) answer different questions. | Require the source bound before producing code. Prove once that the exact code implements each admitted construction. |

**The highest-priority issue is what the public type promises.** [Five files](#review-order) expose a gap between a representable term and the evidence required for the intended guarantee. [Fifteen specialized files](#what-the-call-specializations-actually-repeat) deserve comparison with shared rules. These counts classify the review work. A file can supply a necessary proof while depending on a weaker interface elsewhere. The [inventory](#file-inventory) gives the reason for each classification.

The inventory covers the working tree after the [retirement of the output prototypes and unused modules](removal_review.md). It excludes Git internals, ignored build products and dependency checkouts. The first audit at `1f7d36f` found two overlapping native integer compilers. They were consolidated in `6237c5f`. The signed I32 and mixed I32/U8 admission rules were strengthened in `b1c2c95`. The general integer and floating-point entry points share the prepared scalar certificate as of `cbcce19`.

## Architecture audit of all Lean modules

**[Removal and migration record](removal_review.md)** · [Filter the 292 modules by layer and recommendation](lean_review.html) · [Role and purpose of each file](#file-inventory)

The [agreed architecture](ideas.md#construction-comes-before-code-generation) requires the source proof, the Clight implementation and the emitted bytes to refer to the same program. The source and target dependencies are separated. **Verified delivery currently ends at Clight.** The generic statement certificate permits a weaker source relation than certified output needs. The [checked example below](#when-coverage-does-not-identify-the-source) isolates that issue.

### Module coverage

| Responsibility | Files | Finding |
|---|---:|---|
| LeanC source, semantics, costs and support | 77 | No dependency on CompCert4Lean. This includes the 16 files named `LeanC/Clight.lean` or under `LeanC/Clight/`. Every one supplies declarations referenced from the target library. |
| Clight library and supporting proofs | 161 | All reach CompCert4Lean. Only [Arithmetic](../LeanC/Native/Arithmetic.lean), [Steps](../LeanC/Native/Steps.lean) and [HeapMemory](../LeanC/Native/HeapMemory.lean) import the port directly. |
| Source examples | 15 | The twelve `Source*` clients plus [AllocationOperands](../Examples/AllocationOperands.lean), [ComplexityLinear](../Examples/ComplexityLinear.lean) and [Resources](../Examples/Resources.lean) are independent of CompCert4Lean. |
| Clight examples | 31 | All reach the port. A client that constructs statements directly, such as [NativeHeapMain](../Examples/NativeHeapMain.lean), provides a target example. Its success alone supplies no general reduction from a source construction. |
| Test suites and runner | 7 | [TestProgram](../Tests/TestProgram.lean) checks source admission during elaboration. The [runner](../test.lean) also runs five suites. All seven files are independent of CompCert4Lean. |
| [Assumption probe](../Clight/CompCert4LeanProbe.lean) | 1 | Inspects declarations and tests equalities between routes. |

**Method.** The updated inventory follows 711 distinct local import edges across 292 Lean files. Selected references in the index come from the original scan of compiled declaration types and bodies, updated for the changed tests. An import alone does not establish use. A reference can occur in a proof or a type, and the scan can miss commands such as `example` and `#print axioms`. The manual checks below focus on the public proof boundaries. External clients, dependencies and ignored build products are outside the inventory.

### Why are there 162 files in LeanC/Native?

**The directory contains the Clight implementation and most of its correctness proofs.** Of 238 library files, 162 are under `LeanC/Native/`. The [umbrella module](../LeanC/Native.lean) imports all 162 directly or transitively. Of those, 160 depend on CompCert4Lean. [FieldPath](../LeanC/Native/FieldPath.lean) and [CompositeOrder](../LeanC/Native/CompositeOrder.lean) supply source layout evidence. The umbrella itself accounts for the 161st Clight module in the table above.

For example, [source admission](../LeanC/Construction.lean#L55) fixes the signed expression, its value on each input and its resource requirements. [Native construction](../LeanC/Native/Construction.lean#L22) lowers it once, constructs matching input states and proves the assignment produces that value while preserving memory. [Program delivery](../LeanC/Native/StaticConstruction.lean#L2272) additionally needs installation, entry selection and execution from startup. These proofs end at CompCert’s Clight semantics. They do not produce assembly or C text.

| Work in the directory | Files | Why the proof is separate |
|---|---:|---|
| [Integers and scalars](#integer-and-scalar-lowering), [floating point](#floating-point-lowering) | 16 + 18 | Show that machine operations implement the source values, conversions, rounding and exceptional cases. |
| [Frames and layout](#frames-and-aggregate-layout), [field memory](#field-memory-and-packed-updates), [arrays and static data](#member-arrays-and-static-data) | 18 + 19 + 16 | A field offset alone gives no permission to read. A packed write must also preserve neighboring bits. This group includes registry installation and delivery. |
| [Heap access](#heap-correspondence-access-and-assignment), [allocation and resize](#allocation-and-resize-implementation) | 14 + 13 | Track live generations, aliases, failure, copying and release in the actual memory. |
| [Execution and delivery](#clight-execution-and-delivery), [control and operands](#control-operands-and-effects), [volatile accesses](#volatile-accesses) | 15 + 12 + 6 | Relate initial states, selected branches, saved results, observable events and target resource bounds. |
| [Calls](#calls-and-their-specialized-uses) | 15 | Bind arguments, resolve definitions, execute the body and carry results and memory back to the caller. |

**Where consolidation could help.** The [index](lean_review.html) records 1,278 theorem declarations in this directory. Only two files have 50 lines or fewer, counting comments and blank lines. The two largest, [StaticConstruction](../LeanC/Native/StaticConstruction.lean) and [HeapCallStore](../LeanC/Native/HeapCallStore.lean), together span 4,387 lines. File size gives little guidance on which rules repeat.

Nine native files and six source files are [specializations to review](#what-the-call-specializations-actually-repeat). The source files establish admission. The target paths share [one call instruction builder](../LeanC/Native/ExternalCall.lean#L62). The [two schedules for one writer](#can-one-writer-call-have-two-lowerings) occur inside a single file. Merging files would leave those decisions intact.

**Test for consolidation.** Can the next operand use the state established by the preceding one while retaining its saved values and the original resource proof? [Arguments.execute](../LeanC/Native/Arguments.lean#L179) already covers the target sequence. The missing general step is deriving the next operand’s precondition from the source effects, including aliasing and callee identity. Test a proposed rule with a [selector overwritten by the next argument](clight.md#nested-writes-in-both-arguments). Recomputing the pointer would write to the wrong cell. Keep the specialized proofs until a shared rule covers their admitted inputs and observations.

### Which proof can the printer use?

1. **Preserve source admission.** [`DefinedI32`](../LeanC/Construction.lean#L55) binds evaluation and resources to the expression. [`i32_certifiable_iff`](../LeanC/Native/Construction.lean#L72) characterizes when that expression can be certified. Raw syntax, a signature instance or a budget alone leaves the value unproved. [`Certified.denied`](../LeanC/Native/Coverage.lean#L30) still rules out certification in a context rejecting the expression.
2. **Fix the implementation relation.** A statement can have valid execution and coverage evidence while its source relation says too little. For stored bodies [`CFunc.Body.Implements`](../LeanC/Native/Coverage.lean#L363) fixes the family and its delivery. For calls, [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) takes a target function and return contract from its caller. [`CFunc.Accounted`](../LeanC/Func.lean#L866) checks prices. Require the actual body link or the declared external contract. For a sequence, preserve the [join on the actual intermediate state](../LeanC/Native/OperationSequence.lean#L35).
3. **Deliver a program.** [`ProgramMeetsSpec`](../LeanC/Program.lean#L272) checks source definitions, linkage and costs. Its [body theorem](../LeanC/Native/StaticConstruction.lean#L1760) classifies implementations per definition. Start printer verification from an entry-specific program delivery. The following five library functions explicitly return a Clight program paired with a proof. Their additional premises define different supported families.

| Delivery | What identifies the program and entry |
|---|---|
| [`ProgramMeetsSpec.deliverSteps`](../LeanC/Native/StaticConstruction.lean#L489) | One returning sequence and the matching static pool cell. The proof identifies slot zero and the program costs. |
| [`ClosedExpressions.deliver`](../LeanC/Native/StaticConstruction.lean#L2272) | Closed expression bodies and empty pools. The selected signed entry, every installed definition, startup and execution concern one linked image. |
| [`PreparedCall.Entry.deliver`](../LeanC/Native/StaticConstruction.lean#L2474) | The extended registry, resolved callee and entry executing the prepared call. |
| [`ScalarRegistry.deliver`](../LeanC/Native/StaticConstruction.lean#L2525) | The exact stored return chain, signed result and source main lookup. |
| [`ScalarRegistry.deliverInteger`](../LeanC/Native/StaticConstruction.lean#L2559) | A prepared computed signed entry. [`integerDelivery_iff`](../LeanC/Native/StaticConstruction.lean#L2576) characterizes the source conditions for unique delivery when extending the registry. |

**Experimental printing.** [The C file test](../Tests/TestPrinterBytes.lean) recovers 3 from the delivered demo and excludes the retired wrapper's result of 0 at every transition cap. The [recovered program](clight.md#first-printer-input) needs four transitions against the original promise of two. Full [preservation](#carrying-the-program-proof-to-c) remains open.

### When coverage does not identify the source

This isolated Lean check uses an actual signed result of 256 and the existing rejected source expression `1 / 0`. The [generic certificate](../LeanC/Native/CertifiedExpression.lean#L34) accepts a caller-chosen `correct` predicate. Choosing `True` admits the resource proof of the division with the unchanged code and execution proof for the addition. [`Covered`](../LeanC/Native/Coverage.lean#L73) still supplies realizable input states, and [`Delivered`](../LeanC/Native/CertifiedLimits.lean#L147) retains the chosen predicate.

```lean
import Examples.NativeAllocation
open LeanC LeanC.Native LeanC.Native.Resource Examples.BodyAdmission
namespace OriginAudit

def good := Examples.BytePromotion.promoted.property.assign (fun _ => 0) .nil

def relabel {e : CExpr DraftCtx CInt32Type} {origin size pre post}
    (c : Certified (Input := Unit) emptyDraft .nil e origin size pre post) :
    Certified emptyDraft .nil bad (fun _ _ => True) size pre post :=
  ⟨sourceResources, c.code, c.bounds, trivial, c.execute⟩

theorem stillCovered : (relabel good).Covered := by
  have h := Examples.BytePromotion.promoted.property.covered (fun _ => 0) .nil
  exact ⟨h.domain, h.initialized⟩

theorem mismatch :
    (¬ Nonempty (CFunc.Body.{0} [] bad)) ∧ stillCovered.deliver.val = good.code :=
  ⟨bad_rejected, rfl⟩

#print axioms mismatch
end OriginAudit
```

The theorem checks with `propext`, `Classical.choice` and `Quot.sound`. It proves no evaluation of division by zero. The execution proof still concerns the addition and the source resource obligation still holds. The missing premise is the connection between those facts. **Keep the generic composition machinery internal to a family whose source relation and observations are fixed.** The example does not establish that any of the five program deliveries above accepts this substitution.

## From types to expressions

[1. Types and storage](#1-types-and-storage) · [2. Literals](#2-literals) · [3. Expressions](#3-expressions) · [Small checks](#small-checks-on-the-raw-interface) · [Reduction and printing](#reduction-from-leanc-to-clight)

This follows the [roadmap](roadmap.md#1-types) through the full local import closure of [Expr.lean](../LeanC/Expr.lean). The numbers identify the ten modules in dependency order. Follow the last column into the later evidence required for a certified use. The [declaration index](lean_review.html) gives the individual signatures, including private helpers, instances and examples. Select **01–10 · Types through expressions** to follow this order. The [checked addition](#a-checked-byte-addition) shows the distinction between a raw signature and a proved result.

**First missing premise.** Membership in `IsCType` alone cannot establish that a type is representable in a particular position. A single function type can be a pointer target yet unsuitable as a function result. Preserve the existing type indices. For each certified use require evidence of eligibility there, the representation on the chosen target and the relation between source and Clight values or locations. The integer and bit-field witnesses below show how much can already be recovered. This review leaves open whether to strengthen the raw classes or keep a separate certified restriction on their use.

### 1. Types and storage

**01 · [TypeClasses](../LeanC/TypeClasses.lean)**

| Construction | What it establishes | Where the distinction matters |
|---|---|---|
| [`CIntSize`, `CIntType.mk`](../LeanC/TypeClasses.lean#L15) | Four widths and a Boolean sign index identify eight types. `mk` contains no numeric payload. | A literal needs a separate range proof. A register needs a representation and readback law. |
| [`IsCType`](../LeanC/TypeClasses.lean#L25) | `isCType : Prop` lets the instance choose a proposition. A present `integer` witness proves equality to the indexed integer type after lifting. It may be absent. | [`declaredKinds`](../LeanC/IntegerCall.lean#L93) fails on a missing witness. [`declared_parameters` and `parameters_injective`](../LeanC/IntegerCall.lean#L100) recover and distinguish supported signatures. |
| [`IsPointedCType`, `IsCFuncReturnType`](../LeanC/TypeClasses.lean#L37) | Every `IsCType` becomes pointable. Every pointable type becomes returnable. | The second implication admits function and array returns. Check result eligibility separately when forming a certified prototype. |
| [`IsIntegerType`, `CTypeSize`, `IsStructType`, `CResourceType`](../LeanC/TypeClasses.lean#L48) | Integer, member and resource markers control instance selection. `size_of` computes a natural number. Every `IsCType` has a member instance. | These fields alone give no integer range, storage alignment, valid member layout or resource composition law. |

**02 · [Scopes](../LeanC/Scopes.lean)**

[`CMemberWitnesses`](../LeanC/Scopes.lean#L30) folds an ordered type list to a tuple of class witnesses. [`CVarScope.nil` and `.cons`](../LeanC/Scopes.lean#L34) store exactly this tuple for `IsCType`. `inductionOnMembers` recovers each witness for recursive proofs. [`witnessAt`](../LeanC/Scopes.lean#L53) recovers the instance at the actual finite position. This is why `CExpr.invoke` can type even an unused argument. A declaration list by itself supplies neither a run-time binding nor initialized storage.

**03 · [Types](../LeanC/Types.lean)**

| Construction | Source guarantee | Use in the reduction |
|---|---|---|
| [`CProgramContext`, integer sizes and aliases](../LeanC/Types.lean#L46) | The context marker supplies no ABI. Integer sizes are 1, 2, 4 and 8 bytes. [The eight aliases](../LeanC/Types.lean#L127) use the same signed or unsigned `CIntType` instances with `integer := some …`. | [`intType`, `intValue`, `observe_int`](../LeanC/Native/IntegerValues.lean#L14) relate kinds to Clight types, words and recovered values under `InRange`. [`scalar_layout`](../LeanC/Native/FrameLayout.lean#L16) supplies size and alignment for supported scalars. |
| [`CFloatSize`, `BinaryFloatFormat.size` and `.width`](../LeanC/Types.lean#L56), [`CFloatType`](../LeanC/Types.lean#L138) | The draft includes F16. The binary format selects only F32 or F64 and fixes the bit count. | [`ScalarDecl.Input`](../LeanC/Clight/ScalarExpr.lean#L26) retains the bits. [`observe_float`](../LeanC/Native/FloatLiteral.lean#L31) relates them to Clight. F16 has no case here. |
| [Const, volatile and restrict wrappers](../LeanC/Types.lean#L79) | Each accepts an object type and produces another. The [qualified void rule](../Tests/TestLibcTypes.lean) also permits a pointer to const void without granting object evidence to its target. | Check qualifier legality and write permission. [Volatile scalar operations](../LeanC/Native/CertifiedVolatile.lean) additionally require the global and the event contract. |
| [`CVoidType`, `CCharType`, `CTypedef`](../LeanC/Types.lean#L98) | Void receives a pointer-target instance. Character size is one. The typedef wrapper records an underlying type. | [`IntegerDecl.character`](../LeanC/Clight/Integer.lean#L19) selects `CCharType Unit` and U8 representation. A generic character parameter or typedef wrapper supplies no such mapping by itself. |
| [`CPointerType.mk`](../LeanC/Types.lean#L146) | Requires pointability, including void and function targets. | A pointer type supplies no address, generation or access rights. See [pointer formation and reading](../LeanC/Native/PointerConstruction.lean#L128). |
| [`CBitfieldCarrier`, `widthOK`, `CBitfield.mk`, `resultType`](../LeanC/Types.lean#L152) | Equality identifies a plain or volatile integer carrier. Width must fit 8, 16 or 32 bits. Zero requires padding. Narrow unsigned reads use signed results. Parent or carrier volatility propagates in `resultType`. | The named projection requires non-padding membership. Check the [actual byte and bit coordinates](../LeanC/Native/FieldCoordinates.lean#L141) and preserve neighboring bits during [updates](../LeanC/Native/FieldUpdate.lean). |
| [`CStructType.nil`, `.cons`, `.inductionOnMembers`, `.named`](../LeanC/Types.lean#L187) | A constructed declaration stores member witnesses. Naming retains them and changes the tag index. The generic `IsCType` instance requires no declaration value. | A type index alone can mention a void member. Require the [actual encoding and selection](../LeanC/Clight/CompositeDeclarations.lean#L323) and [registered layout agreement](../LeanC/Native/FieldLayout.lean#L204). |
| [`CUnionType.mk`, `.ofFields`, `.named`](../LeanC/Types.lean#L215) | A union accepts an ordinary scope or a struct-style member declaration permitting bit-fields. Naming preserves the alternative used. | Shared storage requires the [overlap relation](../LeanC/Native/PackedReload.lean#L355) when switching views after a write. |
| [`CFunctionType.mk`](../LeanC/Types.lean#L231) | The prototype fixes the argument scope, variadic flag and result index. A function can be referenced through its pointability instance. | `invoke` fixes the flag to false. The [callee proof](../LeanC/Native/CallResources.lean#L42) must concern the implementation at the selected slot and the actual converted arguments. |

**04 · [Allocation](../LeanC/Allocation.lean)** enters via Arrays. This independent model is useful for dereference and indexing. Importing it attaches no heap witness to a raw expression.

| Construction and theorem | What a later access may rely on |
|---|---|
| [`CObjectLayout`, `CAllocationTarget`, `CAllocationRequest`, `CPreparedAllocation.bytes`](../LeanC/Allocation.lean#L11) | Layout checks positive size and alignment and an aligned stride. Preparation ties layout to the requested element, requires a positive signed count and bounds the product. The target chooses which layouts exist. |
| [`CHeap.empty`, `CDynamicMemoryBlock`, `free`, `reserve`](../LeanC/Allocation.lean#L39) | A handle proves lookup in one heap. `free_dead` removes its generation, `free_other` retains others, `id_lt_next` separates live IDs from the fresh frontier. Only a prepared request can reserve a generation. |
| [`fresh`, `resize`, `base`, `CAllocatorReply`, `CHeap.allocate`](../LeanC/Allocation.lean#L93) | Negative, empty, unsupported, oversized and declined requests retain the heap. Allocation reserves a new generation and successful resize retires the old one. The allocator reply remains an input. |
| [`block?` and result theorems](../LeanC/Allocation.lean#L139) | `unchanged_of_no_block`, `fresh_generation`, `resize_retires_old` and `preserves_other` distinguish the outcomes. `granted` and `exists_of_grant` relate success to the checked request and reply. `lookup_after` gives the full successful map. [Heap correspondence](../LeanC/Native/HeapRelation.lean) and [copied contents](../LeanC/Native/ResizeContents.lean) need additional evidence. |
| [`boundedIndex?`, `boundedIndex?_some`, `boundedIndex?_domain`, `atIndex?`, `element_range`](../LeanC/Allocation.lean#L221) | The signed index must satisfy both bounds. The returned finite index determines an aligned byte range. The accessed element still needs initialization or write access. |
| [`CEvaluatedAllocation.allocate`](../LeanC/Allocation.lean#L254) | Uses the request and heap left by evaluation. The supplied evaluation relation must be justified for the actual expression. |

The [unsigned range regression](../Tests/TestLiteralsExpr.lean#L37) derives `0 ≤ f x ∧ f x < 4294967296` from [evaluation of the actual U32 term](../LeanC/Clight/Integer.lean#L198). The [retired marker](removal_review.md) had no numerical argument.

**05 · [Arrays](../LeanC/Arrays.lean)**

* [`CIndex`, `CConstIndex` and `CFixedIndex`](../LeanC/Arrays.lean#L16) carry the index value. [`CNatIndex`](../LeanC/Expr.lean#L34) gives a Type 0 version. The actual constant expression subscript uses `Fin n`.
* [`CArray`](../LeanC/Arrays.lean#L21) declares allocation and bounds predicates. The raw pointer instance makes all three false. A [`CGlobalStaticMemoryBlock`](../LeanC/Arrays.lean#L56) records element and length, sets its static allocation flag and checks the numeric inequality. Both static array descriptors require `IsCType` for the element, excluding void, qualified void and functions under the standard instances. The length can still be zero. [Static storage](../LeanC/Native/StaticCertificate.lean#L24) requires a supported initializer. A member array depends on its enclosing object.
* [`CArrayType.global_static`](../LeanC/Arrays.lean#L67) uses a type-level count. Its coercion returns `CPointerType.mk` and retains no position or liveness evidence. Neither `CExpr.index` nor `indexAt` consumes this alternate representation. Check actual clients before consolidating it.

### 2. Literals

**06 · [Literals](../LeanC/Literals.lean)** gives each [`CLiteral`](../LeanC/Literals.lean#L36) an equality with the declared type. [`litFitsType`](../LeanC/Literals.lean#L61) adds its checks when `CExpr.lit` is built.

| Form | Source evidence | What must survive lowering and printing |
|---|---|---|
| `intLit` | `intMinMax` and `intFits` check both endpoints. [`integer_literal_range`](../LeanC/Clight/Integer.lean#L39) relates this Boolean to `InRange`. | [`integerLiteral_exact`](../LeanC/Native/Integer.lean#L14) gives the machine value. Recovering the mathematical integer requires the range. Preserve the type of narrow constants and signed minima. |
| `charLit` | A `UInt8` fixes a byte in `CCharType Unit`. | [`ofByte`](../LeanC/Clight/Integer.lean#L267) uses the unsigned byte interpretation. A quote, backslash or newline needs special handling. |
| `floatLit` | Stores a Lean `Float` and a size. The check always succeeds, even for F16. | There is no general rounding or text recovery result for this path. |
| `floatBits` | The format fixes the width of the bit vector. | [`float_constant_exact` and `float_literal_coverage`](../LeanC/Native/FloatLiteral.lean#L36) cover both formats. Preserve signed zero and the specified NaN observation. |
| `strLit` | [`stringExtent`, `stringBytes`, `stringBytes_length`](../LeanC/Literals.lean#L23) include embedded UTF-8 bytes and the extra zero. | Prove the same initializer and extent, including when a byte inside the string is already zero. |
| `tableLit` | `Vector Int n` fixes length. The check additionally excludes zero and applies `intFits` to every element. | [`storage_correct` and `literal_correct`](../LeanC/Native/StaticCertificate.lean#L37) connect checked tables and strings to the exact declaration, alignment and initialized memory under installation. |

The [literal costs](../LeanC/CostSpec.lean#L243) use source units. A table’s element count alone cannot establish the byte size of the Clight global. The printer must also preserve storage duration and identity when a reference is used twice.

### 3. Expressions

**07 · [Ops](../LeanC/Ops.lean)** supplies the operations used by both resource pricing and expression typing.

| Construction | Effect on later expressions |
|---|---|
| [Unary tags, operation and group instances](../LeanC/Ops.lean#L20) | `CNegOp`, `CNotOp` and `CBnotOp` select negation, logical negation and complement through `IsCUnOp.operation`. [`UnOpSig`](../LeanC/Ops.lean#L57) promotes small integers for negation and complement. Floating negation preserves its format. Logical negation produces I32. |
| [Binary tags, operation and group instances](../LeanC/Ops.lean#L73) | `IsCBinOp.operation` classifies add, subtract, multiply, divide, remainder, six comparisons, bitwise and/or/xor, two shifts and two short-circuit operators. The [signature instances](../LeanC/Ops.lean#L153) give promoted integer arithmetic, bitwise and shift results. Comparisons and logical operations return I32. The short-circuit cases need control flow. |
| [`PromotedInteger`](../LeanC/Ops.lean#L49) | I8/U8/I16/U16 go to signed I32. Wider kinds retain their sign. [`promoted_type` and `common_self_type`](../LeanC/Clight/Integer.lean#L29) relate this to the source model. [`promotion_type` and `common_type`](../LeanC/Native/IntegerValues.lean#L31) connect those rules to Clight. |
| [`ValidCast`](../LeanC/Ops.lean#L176) | `integer`, `charToInt`, `floatFormat`, `floatToInteger`, `integerToFloat` and `charToFloat` fix endpoint types. `promoteU8`, `narrowU8`, the three signed widenings, `toUnsigned32` and `toFloat32` describe specific pairs. Apply [`int_cast`](../LeanC/Native/IntegerValues.lean#L178) or [scalar definedness](../LeanC/Native/ScalarDomain.lean#L115) to the actual input. `readInteger`, `readChar` and `readFloat` remove volatile qualification and require a separate proof of the read and event. |

**08 · [Context](../LeanC/Context.lean)** ties the same declaration positions to the source prices.

1. [`CResource` and `HasCost`](../LeanC/Context.lean#L20) supply composition and projection. `StepCost` adds sequential work and charges one decision plus the larger branch. `CellCost` takes the maximum for reusable cells. `SourceRequirement` can constrain both. Storage live across an operation needs an explicit lifetime charge.
2. [`ResMem.head/tail`, `RStore.nil/cons`, `get`](../LeanC/Context.lean#L79) select a typed value by position. `CContext` supplies bindings and resource operations. [`draft_get_set_same`, `draft_get_set_other`, `draft_set_exists`](../LeanC/Context.lean#L227) establish retrieval of the new entry and retention of an old one, even for repeated types.
3. [`LiteralPoolEntry`, `CallSite`, `SourceCharges`](../LeanC/Context.lean#L122) carry storage data, call identity within a scope, declared costs and operation prices. `SourceLaw` proves coverage through sequencing, skipping and either selected branch. `SourceCosts` allows the computation to be priced under each requested model.
4. [`ScopedDraft`](../LeanC/Context.lean#L182) fixes the bindings. `scope`, `empty`, `DraftCtx`, `emptyDraft` and `extendWithLit` expose or initialize the context and pool. `requiring` conjoins standard limits. `limiting` conjoins additional limits and checks internal call pricing when `Accounted` is required. Storing an estimate alone imposes no cap.

**09 · [Variables](../LeanC/Variables.lean)** uses `CVarRef.declared` to prove lookup at `toNat`. `no_empty` rules out a reference in the empty draft. `same_slot_type` gives type equality in the same scope. `weaken` shifts an old reference when a binding is prepended. The same slot number in a different registry needs a proved mapping. Neither initialization nor callee behavior follows from lookup.

**10 · [Expr](../LeanC/Expr.lean)** combines those premises. [`CFieldTypes`](../LeanC/Expr.lean#L41) reads a struct or union member list. `HasStructField` proves the lookup. `CFieldResult.ordinary` retains the type and `.bitfield` computes the named field’s read type. [The two `.field` helpers and `CExpr.bitfield`](../LeanC/Expr.lean#L107) install these witnesses. For an extension, relate the supplied lookup to the actual target declaration.

| Source construction | Evidence at construction | Rule or missing premise for Clight |
|---|---|---|
| [`lit`](../LeanC/Expr.lean#L66) | Typed literal and successful fit check. | Use the six [literal cases](#2-literals). |
| [`var`](../LeanC/Expr.lean#L67) | Exact typed reference. | [`IntegerMatches`](../LeanC/Native/Integer.lean#L11) covers initialized temporaries. Addressable objects require a live load. |
| [`unop`](../LeanC/Expr.lean#L68) | Unary signature and operand. | [Integer evaluation](../LeanC/Native/Integer.lean#L32) needs a defined operand and operation. Signed minimum negation tests this premise. |
| [`binop`](../LeanC/Expr.lean#L70) | Two operands at one input type and a signature. [`add_preserves_type`](../LeanC/Expr.lean#L130) assumes a same-result signature. | [`BinaryInteger.correct`](../LeanC/Native/BinaryInteger.lean#L28) takes ranges and `Apply`. [Ordered operands](../LeanC/Native/CertifiedBinary.lean#L89) must preserve saved values. [Logical operations](../LeanC/Native/ShortCircuit.lean) can skip the second. |
| [`shift`](../LeanC/Expr.lean#L72) | Independent integer count type and promoted left result. | Check count and signed operation domain against the promoted width. [Shift rules](../LeanC/Native/IntegerShift.lean) |
| [`cast`](../LeanC/Expr.lean#L75) | A permitted pair of types. | Prove conversion on all reached inputs and preserve the chosen result observation. [Scalar rules](../LeanC/Native/ScalarExpr.lean#L192) |
| [`ptrAdd`](../LeanC/Expr.lean#L77) | Pointer element type and integer displacement. | Check every intermediate position relative to the live object. [Formation](../LeanC/Native/PointerConstruction.lean#L154) can reach one past. |
| [`deref`](../LeanC/Expr.lean#L82) | Pointee determines result type. | [Reading](../LeanC/Native/PointerConstruction.lean#L138) needs an interior, accessible and initialized element in the current generation. |
| [`addr`](../LeanC/Expr.lean#L86) | Declared object and pointer-type equality. | [Local address](../LeanC/Native/LocalAddress.lean) needs a real allocated place. |
| [`index`](../LeanC/Expr.lean#L88) | Static block and `Fin n`. | [`index_correct`](../LeanC/Native/StaticCertificate.lean#L79) also needs the installed object and contents. |
| [`indexAt`](../LeanC/Expr.lean#L90) | Integer expression for the index. | [Computed indexing](../LeanC/Native/CertifiedComputedIndex.lean#L59) needs bounds for each result. [Effectful indexing](../LeanC/Native/EffectfulIndex.lean#L74) loads in the resulting memory. |
| [`field`](../LeanC/Expr.lean#L93) | Member ordinal, declaration and read type. | [Path](../LeanC/Native/NestedFields.lean) and [read](../LeanC/Native/FieldConstruction.lean#L107) require registration, coordinates, lifetime and initialized carrier. |
| [`tern`](../LeanC/Expr.lean#L96) | Integer test and common result type. | [Control](../LeanC/Native/ControlConstruction.lean#L37) selects one arm. [Effectful guards](../LeanC/Native/EffectfulBranch.lean) must establish its entry condition in the state they leave. |
| [`invoke`](../LeanC/Expr.lean#L98) | Typed nonvariadic reference, arguments indexed by the prototype and declared costs. | [Ordered conversion](../LeanC/Native/Arguments.lean#L82), actual definition, price coverage and behavior at those values are separate obligations. See [the call review](#reduction-from-leanc-to-clight). |

**When a call is an operand.** [`CFunc.invoke`](../LeanC/Func.lean#L1054) takes the signature and declared costs from the function. [`invoke_bounds`](../LeanC/Func.lean#L1062) bounds the sum of argument work, body work and dispatch and bounds each scratch requirement. [`exprCalls_declared`](../LeanC/Func.lean#L41) recovers declared references even in nested arguments. These facts justify using the callee’s contract while computing the enclosing bound. They leave a distinct obligation to establish that the linked body actually implements that contract at the argument size used.

### A checked byte addition

For U8 operands 255 and 1, [`CheckedScalar.add`](../LeanC/Clight/Scalar.lean#L170) uses [`ScalarEval.byteAdd`](../LeanC/Clight/Scalar.lean#L53). The result is signed I32 and the mathematical sum is 256. The operation uses implicit promotion. Inserting explicit casts in the source would change the expression and its cost.

[`CExpr.resource`](../LeanC/ExprResource.lean#L44) charges both operand trees and the addition. [`standard`](../LeanC/ExprResource.lean#L109) relates the projections to the existing costs. [`usage_fits`](../LeanC/ExprUsage.lean#L119) bounds paths, and [`ResourceProof.ofAdmission`](../LeanC/ExprUsage.lean#L210) requires the context’s acceptance. The literals cost zero in the [standard model](../LeanC/CostSpec.lean#L207). One work unit and zero scratch cells suffice. Requiring zero work rules out admission for this same expression.

[`certifyScalar`](../LeanC/Native/Certificate.lean#L88) takes both proofs and uses [`lower_correct`](../LeanC/Native/Scalar.lean#L170) for the tree produced by the source rule. [`lower`](../LeanC/Native/Scalar.lean#L64) embeds it into the shared integer compiler. A printer must retain that promoted result through the return.

**Clight theorem and program constraint.** [`clight_results`](../Examples/NativeAllocation.lean#L73) proves the two Clight types and [`Exact`](../LeanC/Native/Scalar.lean#L90) evaluations in every global environment, local environment, temporary environment and memory. The sum evaluates exactly to the representation of 256, and its explicit byte cast evaluates exactly to the representation of 0. [`lossless_narrow_iff`](../LeanC/Native/Coverage.lean#L513) characterizes existence of a `ScalarCorrect` certificate for **the original value** after narrowing any checked signed scalar. It requires an inhabited input domain, context admission for the cast expression, and `0 ≤ result i ≤ 255` for every input. [`no_lossless_cast`](../Examples/NativeAllocation.lean#L83) rules out that certificate for this example in every context. The sum itself fits I32 for all byte pairs. A program can retain the sum in I32, require the bound if a byte must preserve it, or specify a modulo result. No extra bound on the sum is needed for a modulo specification.

The following check also constructs an alternative raw addition by installing a local signature with a U8 result. **No lookup, tree or value can give that term an unsigned-byte `ScalarEval` derivation.** By [`scalar_certifiable_iff`](../LeanC/Native/Coverage.lean#L155), the small scalar interface therefore cannot certify it over any inhabited domain. This identifies the exact point where the stronger contract rejects the example.

```lean
import LeanC.Clight.Scalar
import LeanC.Construction
open LeanC LeanC.Clight

def sumBytes : CheckedScalar DraftCtx (fun (_ : Unit) _ => none) .signedInt (fun _ => 256) :=
  (CheckedScalar.byteLit 255).add (CheckedScalar.byteLit 1)

example : ScalarEval (fun _ => none) .signedInt sumBytes.expr sumBytes.tree 256 :=
  sumBytes.evaluates ()

def capped (limit : Nat) := emptyDraft.requiring
  (fun work cells => ∀ n, work.val n ≤ limit ∧ cells.val n ≤ 0)

example : CExpr.ResourceProof (capped 1) sumBytes.expr := by
  exact sourceResources

example : ¬ CExpr.ResourceProof (capped 0) sumBytes.expr := by
  intro h
  have bad : 1 ≤ 0 := (h.accepted.2 0).1
  contradiction

def rawSum : CExpr DraftCtx CUInt8Type :=
  letI : BinOpSig CAddOp CUInt8Type CUInt8Type := {}
  CExpr.binop CAddOp.add (.lit (.intLit .I8 false 255 rfl) rfl) (.lit (.intLit .I8 false 1 rfl) rfl)

example (lookup : Nat → Option Int) (t : Model.Tree) (z : Int) :
    ¬ ScalarEval lookup .unsignedByte rawSum t z := by
  intro h
  cases h
```

### Small checks on the raw interface

These examples elaborated in isolation with Lean 4.37.0-rc2 after compiling the ten source modules above. They probe the public syntax. They do not construct a Clight certificate. The last examples show that type formation permits an empty array but the table literal check rejects zero length.

```lean
import LeanC.Expr
open LeanC
example : CTypeQualificationRestrict CInt32Type := .mk
example : CGlobalStaticMemoryBlock CVoidType 1 := .mk
abbrev Fn := CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false CInt32Type
example : CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false Fn := .mk
example : CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false (CGlobalStaticMemoryBlock CUInt8Type 3) := .mk
example : IsCType (CStructType [CVoidType]) := inferInstance
example : CExpr DraftCtx (CFloatType .F16) := .lit (.floatLit .F16 1.0 rfl) rfl
example : CExpr DraftCtx CInt32Type :=
  .binop CDivOp.div (.lit (.intLit .I32 true 1 rfl) rfl) (.lit (.intLit .I32 true 0 rfl) rfl)
example : CExpr DraftCtx CInt32Type :=
  .shift CShlOp.shl (.lit (.intLit .I32 true 1 rfl) rfl)
    (.lit (α := CInt32Type) (.intLit .I32 true 32 rfl) rfl)
example : (CBitfieldCarrier.widthOK (inferInstance : CBitfieldCarrier CUInt8Type) 9 false) = false := by decide
example : litFitsType (α := CUInt8Type) (.intLit .I8 false 256 rfl) = false := by decide
example : IsCType Nat := ⟨False,none⟩
example : CGlobalStaticMemoryBlock CUInt8Type 0 := .mk
example : litFitsType (α := CGlobalStaticMemoryBlock CUInt8Type 0)
    (.tableLit .I8 false 0 #v[] rfl) = false := by decide
```

## Reduction from LeanC to Clight

**Current verdict.** The signed I32 path demonstrates the intended separation. The general execution rules are useful but leave some premises to their callers. A common reduction for every admitted construction and a C printer that preserves it remain open. More proofs for particular pairs of operands would leave both questions unanswered.

The [declaration review](lean_review.html) gives each Lean file’s role, the individual statements and constructions, and links to their source. Open the HTML locally. The file assessments and the findings below are judgments about the design. The index groups declarations by their source files and the roles in the inventory.

**Verification scope.** The [declaration index](lean_review.html) for [Lean 4.37.0-rc2](../lean-toolchain) lists 7,049 declaration commands in 292 Lean files, including 3,126 theorems. The index also records 461 explicit inductive constructors and two macros. Structure fields and constructors appear with their structures. The counts exclude generated declarations. The type-to-expression walkthrough covers 418 entries across ten files. The [isolated checks](#small-checks-on-the-raw-interface) and [byte addition](#a-checked-byte-addition) were elaborated against their source dependencies. The index is a declaration inventory. The detailed manual review starts at types and follows their dependencies through expressions. Later files have role assessments and selected proof reviews.

### What should compose

For each source constructor, assume its operand implementations meet their own contracts. Show that LeanC’s premises suffice to build the exact Clight fragment and prove its behavior for **all** matching states. A complete construction also needs at least one matching initial state for each admitted input. For a branch, require the operand contract only on inputs reaching it. For sequencing, relate the first result state to the next input and retain any values still needed. An implementation may admit fewer outcomes than the source permits unless the specification promises realization of every outcome.

| Question | Existing Lean evidence | Review |
|---|---|---|
| Who determines the answer and price? | [`DefinedI32`](../LeanC/Construction.lean#L55) fixes the result on the original term and consumes [`ResourceProof`](../LeanC/ExprUsage.lean#L201). [`i32_certifiable_iff`](../LeanC/Native/Construction.lean#L72) characterizes admission. [`implements`](../LeanC/Native/Construction.lean#L39) and [`covered`](../LeanC/Native/Coverage.lean#L133) connect inputs to execution. | Reuse this pattern. Equivalence of admission conditions is stronger than a sufficient construction rule and different from equivalence of two languages. |
| Can a generic certificate stand for source correctness? | [`Certified`](../LeanC/Native/CertifiedExpression.lean#L34) takes `correct`, `pre` and `post` as parameters. [`Covered`](../LeanC/Native/Coverage.lean#L73) establishes realizability. [`Delivered`](../LeanC/Native/CertifiedLimits.lean#L147) retains the chosen predicates. | **No.** Consider two expressions of the same type under one context. Keep the first certificate’s code, bounds, entry, postcondition and execution proof. Supply the second expression’s resource proof and choose `correct := fun _ _ => True`. The record fields permit this substitution, and coverage is unchanged. The [checked substitution](#when-coverage-does-not-identify-the-source) exhibits this using the rejected division. A fixed origin and observation tied to the second expression would block it. |
| What do calls need beyond ordered execution? | [`Arguments.Ready`](../LeanC/Native/Arguments.lean#L73) requires each tail to preserve the previous slot. [`certifyBinaryIn`](../LeanC/Native/CertifiedBinary.lean#L89) assumes joint definedness. [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) accepts a source function `f`, target `fd` and proof of `Returns` for a supplied postcondition. | [`Accounted`](../LeanC/Func.lean#L866) checks prices. The type and slot constraints alone do not identify `fd` as the implementation of `f`. Derive the link and callee postcondition from the source definition or an explicit external contract. [Registered calls](../LeanC/Native/StaticConstruction.lean#L1997) show how to use exact lookup. |
| Does a second operation require a new compiler? | [`Certified.sequence`](../LeanC/Native/OperationSequence.lean#L35) already combines joint admission, coverage and a proof that the first postcondition establishes the second entry. The [packed example](../LeanC/Native/PackedCall.lean#L797) supplies this proof via [`CarrierAfter.afterCall`](../LeanC/Native/PackedReload.lean#L399). | Keep the memory lemma. It supplies information about overlapping bytes and frame release. Generalize how the source effects supply the join and freshness proofs. The sequence returns a statement with a conjunction of facts. Iterating it as another `Certified` operand requires a bridge. |
| Does different syntax disprove reduction? | [`overlap`](../Examples/NativeCallStore.lean#L398) gives different statements for the same typed local call and linked writer. | This refutes uniqueness across those encodings. It establishes no behavioral disagreement. A fixed exporter may choose a justified schedule. A claim that schedules are interchangeable needs a common observation relation and the relevant bounds for each. |
| What can the printer consume? | [`ProgramMeetsSpec`](../LeanC/Program.lean#L272) checks the source registry. [`body_lowering`](../LeanC/Native/StaticConstruction.lean#L1760) gives a disjunction per definition. [`ClosedExpressions.deliver`](../LeanC/Native/StaticConstruction.lean#L2272) provides a program with initialization and execution. | Start with the last kind of result. The [two entries](../Examples/NativeControl.lean#L166) return 0 and 37. The [required round trip](clight.md#output-after-clight) must preserve both choices. |

### How thin is the lowering boundary?

**The distinction that matters is what a new client has to prove.** A proof about CompCert steps belongs in the backend. If changing an operand while preserving its published contract forces the caller to prove another fact about a temporary, continuation or instruction schedule, a reusable implementation rule is missing.

- **Source composition.** [Run composition](../LeanC/Contract/Join.lean) and [sequencing](../LeanC/Contract/Sequence.lean) use the existing judgments and resource rules. Separating [integer guards](../LeanC/Contract/Composition.lean) removed ten transitive local Clight imports from sequencing. [The regression](../Tests/TestSourceBoundary.lean) rejects even local Clight and Native modules here.
- **Source families.** [The integration test](../Tests/TestUnifiedContract.lean) loads the contract and program libraries without CompCert4Lean or the printer. It still uses local models. For example, [`CFunc.Body.scalar`](../LeanC/Func.lean#L197) fixes `.x86_64`. [`FieldLayout`](../LeanC/FieldLayout.lean) reaches [`Native.FieldPath`](../LeanC/Native/FieldPath.lean) and [`Native.CompositeOrder`](../LeanC/Native/CompositeOrder.lean), which describe members. Import separation alone cannot prove target independence.
- **Execution.** [`Arguments.executeObserved`](../LeanC/Native/Arguments.lean) keeps a history predicate on the run that produces each converted value. The two prior execution interfaces project from it. The [nested trial](../Tests/TestNestedWriteSegments.lean) still supplies a joint proof of the result and writes. Derive that evidence once from the producer implementation before expanding the family of callers.

**Does sharing a library scale?** [The checked experiment](../Tests/TestLibraryReuse.lean) imports a signed return and adds one module per caller using `ScalarRegistry.appendComputed`. Each caller calls the previous entry twice. With ten wrappers there are eleven definitions, twenty call sites and 6,140 units of entry work. The general theorem counts definitions and explicit calls at every depth. It gives no bound on proof size, memory used by Lean or elaboration time. [`CExpr.invoke`](../LeanC/Expr.lean#L101) stores a reference, arguments and declared bounds. [`ComputesScalar.stored`](../LeanC/Func.lean#L516) also retains the callee's construction evidence, and `charges` and `Accounted` recurse through it. How often these proofs and cost functions are unfolded is a separate scaling question.

**Which evidence does a library client need?** The [shifted-slot test](../Tests/TestLibraryReuse.lean) proves that prepending modules preserves a table writer's published contract at the new position. It also rejects the old position, even with matching type and cost. For this writer, `imported_read` accepts only the publication proof as evidence. It recovers the exact definition internally and applies the already proved caller rule to obtain a source read, its result and the bounds of 17 work units and three cells. The same theorem applies to either accepted implementation. A general linker must resolve internal references and static data, preserve the complete contract and establish the combined program requirements.

### Cost of checking a library client

Run `python3 scripts/benchmark_library_reuse.py 1 2 3 4 5` to reproduce the [experiment](../scripts/benchmark_library_reuse.py). Each caller uses its predecessor twice. The [fixture](../Tests/TestLibraryScaling.lean) proves the work recurrence and the reusable cell bound. The table records raw `IO.getNumHeartbeats` differences in one run on Lean 4.37.0-rc2, with asynchronous elaboration off.

| Wrappers | Construct all definitions and prove bounds | Import the concrete registry and cost proofs | Apply the general existence theorem |
|---:|---:|---:|---:|
| 1 | 4,204,530 | 30,248 | 8,769 |
| 2 | 12,486,623 | 42,094 | 8,765 |
| 3 | 26,009,200 | 52,240 | 8,765 |
| 4 | 46,252,910 | 64,285 | 8,765 |
| 5 | 74,709,318 | 78,280 | 8,771 |

The three tasks differ. Construction checks each new definition and the final summary. The second client references the already checked, concrete registry and its cost proof. The last client proves existence without selecting an implementation. At depth five the checks took about 4.44 s, 9.8 ms and 1.7 ms respectively. The marker-only control took 652 raw heartbeats. Each fresh process measures elaboration and checking between markers. Import time, dependency builds and serialization are excluded. These samples establish no asymptotic bound on proof checking.

The optional negative control `python3 scripts/benchmark_library_reuse.py --reduce 5` asks Lean to normalize the entire final cost. It reached the default 200,000-heartbeat limit in definitional equality. Lean reports this limit in scaled units. Composing previously proved cost equations succeeded at the same depth with the same limit.

### Checking typed imports

Run `python3 scripts/benchmark_library_reuse.py --imports 2 10 100 1000`. Each fresh Lean process imports the [checked providers](../Tests/TestImportProviders.lean) and marks their bodies, individual registries and provider selection locally irreducible. It applies [`installChain`](../Tests/TestMultiImport.lean) to alternating keys. The theorem requires a checked extended registry, the converted result 1 for input 257, the complete list of call positions and the numeric bounds on work and reusable cells.

| Calls | Source work bound | Raw heartbeats with `List.ofFn` | Raw heartbeats with a literal list |
|---:|---:|---:|---:|
| 2 | 11 | 315,877 | 297,422 |
| 10 | 43 | 316,593 | 312,037 |
| 100 | 403 | 316,619 | 385,794 |
| 1,000 | 4,003 | 316,639 | 1,225,065 |

The compact client proves length with `List.length_ofFn`. The explicit client writes every key and checks length by kernel reduction. At 1,000 calls the checks took 31.3 ms and 58.7 ms respectively in this run on Lean 4.37.0-rc2 with asynchronous elaboration off. The marker control used 656 raw heartbeats. The samples measure elaboration and checking of an existential source theorem. They exclude imports, serialization, construction of a concrete expression tree, lowering and execution. They give no asymptotic guarantee.

### Building and lowering a library client

The [executable experiment](../scripts/benchmark_imports.lean) builds a [client](../Tests/TestImportBuilder.lean) using alternating direct and extra-cast byte identities. The [Clight proof](../Tests/TestImportMaterialization.lean) applies to that same client. Run the following commands to take three samples per depth after warmup.

```sh
lake build +Tests.TestImportMaterialization
lake env lean --run scripts/benchmark_imports.lean 0 1 2 \
  2 10 50 100 200 400 800 1000 2 10 50 100 200 400 800 1000 2 10 50 100 200 400 800 1000
```

Medians from the Lean 4.37.0-rc2 interpreter, in milliseconds, are shown below. The script reports nanoseconds. Building constructs the checked source entry with proofs erased at runtime. Inspection evaluates its result and derived charges and reads the source call slots. Lowering computes the whole Clight program through `deliverInteger`. These times exclude proof elaboration, imports and execution of the resulting program.

| Calls | Source work | Build | Inspect source | Lower before | Lower now |
|---:|---:|---:|---:|---:|---:|
| 10 | 38 | 0.049 | 0.055 | 0.163 | 0.086 |
| 100 | 353 | 0.332 | 0.468 | 12.133 | 0.812 |
| 200 | 703 | 0.656 | 1.018 | 58.101 | 1.961 |
| 400 | 1,403 | 1.282 | 2.445 | 322.956 | 4.704 |
| 800 | 2,803 | 2.561 | 5.766 | 2,198.268 | 14.428 |
| 1,000 | 3,503 | 3.452 | 8.732 | 4,213.343 | 21.159 |

The baseline used the same benchmark and interpreter with the earlier emitter. Every row has three definitions, two providers and the entry. The benchmark locates main by identifier, checks the inside-out order of calls and counts one temporary per call. The bound of one reusable source cell measures a different quantity. The source work of 3,503 for 1,000 calls lies below the common cap of 4,003.

**Sharing temporary layouts.** The old emitter requested each argument's layout separately for its width and the result position, plus a layout for the whole function. The [new fold](../LeanC/Native/StaticConstruction.lean#L752) returns the declarations and the statement builder together. [`shareArgs_eq`](../LeanC/Native/StaticConstruction.lean#L744) justifies evaluating the argument function once per index into an array shared by the consumer. Returning a lookup function alone allowed the interpreter to rebuild the array on each access. Passing the consumer into the helper keeps allocation outside the lookups.

In separate diagnostic builds, a trace in the old `slots` call case counted 100, 10,000, 40,000 and 1,000,000 visits at depths 10, 100, 200 and 1,000. The new trace at argument array construction counted 10, 100, 200 and 1,000 respectively. Each node in this chain has one argument. Timings exclude tracing. Concatenating and measuring temporary lists still costs work. The samples establish no general asymptotic time or memory bound.

**Exact code equality.** Run `python3 scripts/check_layout_migration.py` after the build with Git revision `af7df5c` available. The [check](../scripts/check_layout_migration.py) imports the previous equations into a temporary copy of the module. Lean proves by induction that both projections agree with the old layout and statement builder at every start and continuation. It then proves equality of the entire linked Clight program for every checked scalar registry. [Permanent regression tests](../Tests/TestLayoutPreservation.lean) characterize preservation at each position and inspect actual temporary assignments and call order across multiple arguments and branches.

### Nested and wide call layouts

The [wide fixture](../Tests/TestLayoutScaling.lean) supplies `n` direct calls as arguments to a registered function returning seven. The source proof derives `3n + 3` work units and `n` cells. The [nested fixture](../Tests/TestImportBuilder.lean) has the same number of call occurrences, `n + 1`, using unary identities. The shapes have different signatures and charges. [The benchmark](../scripts/benchmark_layout.lean) checks the expected call targets and temporary counts on both actual Clight functions.

```sh
lake build +Tests.TestImportMaterialization +Tests.TestLayoutScaling
lake env lean --run scripts/benchmark_layout.lean 0 10 100 200 400 800 1000 \
  100 200 400 800 1000 100 200 400 800 1000 100 200 400 800 1000 100 200 400 800 1000
```

Medians of five samples in the Lean 4.37.0-rc2 interpreter follow warmup at 0 and 10. Layout requests `tree.slots.length` and constructs the emitter closure. Function generation independently requests `Prepared.fn`, including its own layout. Both exclude source construction, proof checking and registry delivery. The allocation columns are differences from `IO.getNumHeartbeats`, a count of small allocations on this thread. They do not measure peak residency or bytes.

| Calls | Shape | Layout ms | Layout allocations | Function ms | Function allocations |
|---:|---|---:|---:|---:|---:|
| 101 | Nested | 0.274 | 10,711 | 0.741 | 13,304 |
| 101 | Wide | 0.069 | 803 | 1.937 | 3,272 |
| 401 | Nested | 2.385 | 162,811 | 4.854 | 175,364 |
| 401 | Wide | 0.320 | 3,203 | 30.253 | 15,332 |
| 1,001 | Nested | 11.916 | 1,007,011 | 20.479 | 1,042,034 |
| 1,001 | Wide | 1.123 | 8,003 | 207.054 | 42,002 |

For nested applications the lengths on the left of `frames ++ [.temp r]` sum to `n(n+1)/2`. For the wide call that sum is `n`. The wide case spends most of its time after layout. [`consumeMany`](../LeanC/Native/StaticConstruction.lean#L720) shifts both indexed functions for each successive argument. The next experiment should isolate index forwarding before attributing elapsed time to it. These measurements give no general complexity bound.

### Carrying the program proof to C

**Use the same admitted program throughout.** Fix the author's input domain, required observations and resource requirements before constructing the source. A proof for a computed result function still needs to imply the author's specification for every admitted input. For example, if the result must be the mathematical sum of two bytes, a U8 result needs a range proof or a stronger input restriction supplied by the specification. Silently reducing the input domain, or changing the required sum to a residue, changes that specification.

1. **Source.** Construct each operand with its meaning, effects and costs, including calls. Discharge the context requirements on the complete computation. Keep the input domain and result indexed by this construction. [`ProgramMeetsSpec`](../LeanC/Program.lean#L272) alone supplies no target execution. For the existing closed expression family use [`ClosedExpressions`](../LeanC/Program.lean#L1037) with its selected entry body.
2. **Clight.** Prove each constructor's reduction once, from its own source premises and the operand reductions. Use the state after one operand as the next input. Account for temporaries, aliasing, calls and traces. For closed expressions [`deliver`](../LeanC/Native/StaticConstruction.lean#L2272) already returns a dependent pair. Its [`Implements`](../LeanC/Native/StaticConstruction.lean#L2252) proof fixes the linked code, installed bodies, entry and execution from every initial state. [`returns_iff`](../LeanC/Native/StaticConstruction.lean#L2303) identifies the complete set of terminating trace and result pairs. That last fact alone would omit the progress and resource evidence. The volatile allocation example needs [stronger trace obligations](rocq_lessons.md#the-combined-claim-to-recover-in-lean).
3. **C output.** Print the program projection once. For a fixed C front end and configuration, require full consumption of the emitted bytes. If recovery is exact, the same proof establishes the recovered program's contract. The following Lean check isolates the composition step. It assumes round-trip success on the delivered tree. Neither a printer nor a C front end is implemented by the example.

```lean
import LeanC.Native.StaticConstruction
open LeanC CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

example {p : CProgram.{u}} {e : CExpr DraftCtx CInt32Type} {b : CFunc.Body.{u} [] e}
    (h : p.ClosedExpressions b)
    (printC : program → Option ByteArray) (readC : ByteArray → Option program)
    (roundTrip : (printC h.deliver.val).bind readC = some h.deliver.val) :
    ∃ bytes q, printC h.deliver.val = some bytes ∧ readC bytes = some q ∧ h.Implements q := by
  cases emitted : printC h.deliver.val with
  | none => simp [emitted] at roundTrip
  | some bytes =>
    exact ⟨bytes, h.deliver.val, rfl, by simpa [emitted] using roundTrip, h.deliver.property⟩
```

**What would settle the printer question.** Define the printable family independently of the result of running the printer. Prove the round-trip premise above uniformly on that family, including success. An independent checker can reject a particular output if the recovered tree differs. Such a checker still needs a sound connection to the chosen C front end and a separate coverage theorem. A private decoder that merely retrieves an embedded tree could accept `return 0` for the entry promising 37.

If the front end changes local names or introduces temporaries, [`Implements.exactCode`](../LeanC/Native/StaticConstruction.lean#L2254) may be false of the new tree. Keep that fact on the delivered tree. Prove a relation from the recovered tree to it that transports the source-indexed contract, including initialized states, linked functions, every allowed observation and any promised termination and resource bounds. Preserve existence in addition to restricting possible executions. For a promised exact set of results prove both inclusions. Until such a relation is proved, reject changed trees on an exact-recovery route. See the [printer acceptance criteria](clight.md#output-after-clight).

## What the type must establish

A proposition in Lean is a type. A program can serve as a proof when **constructing it requires evidence for the specification chosen by the author**. A declaration such as `sound : Prop` lets an instance choose a proposition, even `False`. A field such as `declared : lookup i = some α` requires a proof of a specific claim about this slot. Similarly, an expression returning a signed integer says little about which integer it returns, or whether it returns one at all.

The [project intent](ideas.md) separates two obligations through Clight and adds a [third for printed C](clight.md#output-after-clight). These are criteria for evaluating the files. They leave open how the public types and instances should be arranged.

1. **Source construction.** Fix the context, input assumptions, required behavior and resource limits. Combine evidence from the operands. On every admitted input, evaluation must be defined and produce the specified value or location, allowed effects and resulting memory. LeanC derives time, memory and the required extensions under their declared models. Missing evidence prevents construction with those requirements. An author may have to prove a mathematical fact such as a range bound or a recurrence.
2. **Lowering.** For every such construction, the library supplies the exact Clight code and a reusable proof. Each input must have a matching target state. From every permitted matching state, the implementation must make the promised progress and meet the specified type, value, memory and trace conditions. A client should supply no proof about individual Clight instructions. External contracts and target assumptions must be stated. The first target is CompCert4Lean’s x86-64 Clight semantics. C text and machine code require further preservation results.

A separate theorem is useful when it proves one library rule for **all** operands, or when an author derives an additional consequence of an already established contract. The warning sign is a client rebuilding the evaluation of a completed tree to obtain its **first** behavior guarantee. Whether a file uses `def`, `theorem`, a class or a dependent record does not settle this question. Look at which premises a constructor actually requires and which results a caller can extract.

### Does lowering introduce another way to name a declaration?

**Within a source context, the slot and its type determine the reference.** A function uses the same [`CVarRef`](../LeanC/Variables.lean#L8) as an object. [`same_slot_type`](../LeanC/Variables.lean#L17) proves uniqueness of the type. [`exprCalls_declared`](../LeanC/Func.lean#L41) retains the declaration proof through nested calls. [`ProgramCallsResolve.same_slot`](../LeanC/Program.lean#L402) additionally requires signatures and charges to agree for calls at the same registry slot. Neither fact establishes what the callee returns.

[The lowerer](../LeanC/Native/IntegerCall.lean#L500) assigns a Clight identifier. [`MapsSlot`](../LeanC/Native/TypedCall.lean#L20) proves which source slot it denotes. [`Resolves`](../LeanC/Native/ExternalCall.lean#L66) checks visibility, the global definition and its signature. The behavior proof must then apply to that definition. This distinction matters when two different slots have the same function type. General linking between scopes remains open.

Three uses of strings deserve separate treatment.

| Use | Example | Effect on proofs |
|---|---|---|
| Spelling identifiers | [Future printer](clight.md#output-after-clight) | Choose spellings for the delivered symbols and prove that recovery preserves every binding. |
| Program data | [`stringExtent`](../LeanC/Literals.lean#L23) | UTF-8 bytes and the terminator affect storage and loads. Removing this data would change the program. |
| Legacy serialization | [`word_correct`](../LeanC/Clight/Integer.lean#L256), [`Describes`](../LeanC/Clight/FieldReads.lean#L132) | These encode or decode terms and requests for the retired companion proof path. They add another representation. The direct integer compiler takes the typed tree. A successful decoding theorem alone cannot connect proofs in two kernels. |

## Follow one expression

| Question | Evidence in this repository | What follows |
|---|---|---|
| Is the variable declared? | [`CVarRef.declared`](../LeanC/Variables.lean#L10) fixes the slot and [`HasStructField.declared`](../LeanC/Expr.lean#L50) does the analogous job for fields. | An inhabitant requires the lookup equality. Reading a value still needs initialization. |
| Can the proof determine the expression? | [`increment`](../Examples/SourceComplexity.lean#L165) asks for an expression satisfying `DefinedI32 context bindings output`. The variable, literal and addition proof constructors determine the expression itself. | Yes. Lean infers the same tree for every input. The author supplies the range fact for the sum. The example uses a dependent pair locally. Raw `CExpr` is still available. |
| Do we already compose value proofs? | [`CheckedInteger.ring`](../LeanC/Clight/Integer.lean#L305) and [`division`](../LeanC/Clight/Integer.lean#L336) use the operand evaluations and operation-specific safety conditions. | Yes, in this family. The resource obligation for the actual context is still handled separately. |
| Does a tighter budget matter? | [`ResourceProof`](../LeanC/ExprUsage.lean#L201) refers to the actual [`ScopedDraft`](../LeanC/Context.lean#L182) value. [`increment_rejected`](../Examples/SourceComplexity.lean#L173) proves this same expression cannot meet a one-unit work limit. | The expression meets constant time and memory bounds. Reading the variable and adding cost two units. A bare `CExpr (ScopedDraft slots) α` cannot distinguish budgets on the same slots. |
| Can a signed certificate exist for an undefined expression? | [`i32_certifiable_iff`](../LeanC/Native/Construction.lean#L72) proves that some `I32Correct` code exists exactly when the input domain is inhabited, the context admits the charges and every input has the requested source value. | No. [`certifyI32`](../LeanC/Native/Certificate.lean#L60) now consumes [`DefinedI32`](../LeanC/Construction.lean#L55). [`unguarded_no_code`](../Examples/NativeControl.lean#L22) excludes `n / n` on a domain containing zero. [`guardedDelivery`](../Examples/NativeControl.lean#L17) implements `n && (n / n)` on the same domain. |
| Can a vacuous input domain hide a bad byte calculation? | [`scalar_certifiable_iff`](../LeanC/Native/Coverage.lean#L155) requires an inhabited domain, accepted charges and one tree satisfying the source judgment for every input. [`ScalarCorrect.implements`](../LeanC/Native/Construction.lean#L94) gives a finite matching environment for each input. | No. [`ScalarCorrect.covered`](../LeanC/Native/Coverage.lean#L190) delivers the statement under the context’s target laws. [`byte_delivered`](../Examples/NativeAllocation.lean#L55) identifies the delivered byte assignment. |
| Do the general integer and floating paths enforce the same obligation? | [`scalar_expr_coverage`](../LeanC/Native/Coverage.lean#L201) ties an inhabited domain, context acceptance and a single source term computing the required function to the exact delivered assignment. [`mixed_cost`](../Examples/SourceScalar.lean#L133) proves 11 units of work and zero scratch cells. | Yes for the [prepared certificate](../LeanC/Native/ScalarExpr.lean#L198). [`mixed_rejected`](../Examples/SourceScalar.lean#L137) excludes a cap of 10. [`mixed_delivered`](../Examples/NativeScalar.lean#L54) identifies the expression in the delivered statement under the constant bounds. |
| Must a client prove generated instructions correct? | [`DefinedI32.implements`](../LeanC/Native/Construction.lean#L39) proves the family rule. [`Examples.PackedCall.delivered`](../Examples/NativePackedCall.lean#L19) obtains a statement with evidence before the later `run` corollary. | These routes demonstrate proof reuse. [The two-argument client](../Examples/NativeArguments.lean#L92) obtains the integer return proof from the source construction. It still supplies the enclosing links and proves what the volatile inputs mean. |
| Can cost evidence alone authorize a function? | [`mkFuncWithBody`](../LeanC/Func.lean#L1026) takes a [`CFunc.Body`](../LeanC/Func.lean#L187) indexed by the exact expression in the prototype's parameter scope. [`ProgramMeetsSpec`](../LeanC/Program.lean#L272) requires every slot to be executable. | No. [`measureFunc`](../LeanC/Func.lean#L1033) still permits cost analysis. [`measured_no_program`](../LeanC/Program.lean#L374) rules out a program certificate for any registry containing that entry. |
| What does the program proof buy? | [`ProgramMeetsSpec.body_lowering`](../LeanC/Native/StaticConstruction.lean#L1760) recovers a covered expression assignment, a one-function Clight image for an admitted sequence or the return proof for a caller using its exact callee. | [The registry client](../Examples/NativeArrayAfter.lean#L124) obtains the implemented program without proving any instruction. [Closed expression registries](#does-linking-the-registry-compile-the-expressions-again) also have a startup-to-exit proof. General linkage and printing remain open. |

## Which files duplicate lowering?

**There are independent output paths and shared subexpressions.** For each suspected duplicate, check whether it emits syntax, proves a property of existing syntax or supplies a source premise. The last two activities can require substantial proofs without adding another compiler.

- **Builders and proofs** · [Who constructs each node](#who-constructs-each-node) · [Repeated traversals](#why-do-so-many-definitions-match-on-the-same-constructors) · [Independent implementations](#where-do-two-files-independently-choose-clight-syntax)
- **Calls and returns** · [Parameter frames](#does-the-registry-need-another-parameter-compiler) · [Mixed parameter types](#do-mixed-parameters-duplicate-the-integer-lowering) · [Argument sequencing](#are-the-two-argument-traversals-duplicate-lowering) · [Floating results](#do-stored-floating-results-require-another-float-compiler) · [Calls in branches](#does-a-branch-copy-the-calls-that-follow-it) · [Calls in arithmetic](#does-arithmetic-over-calls-need-another-integer-compiler)
- **Pointer writers** · [Pointer call and consumer](#does-the-consumer-recompile-the-writer) · [Computed addresses](#does-each-pointer-branch-contain-a-copy-of-the-call) · [Successive writes](#do-two-writes-need-two-lowerers) · [Nested writes](#can-one-writer-call-have-two-lowerings) · [Packed writer](#does-a-packed-writer-duplicate-field-lowering)

| Path | Where syntax is produced | What remains to review |
|---|---|---|
| Registered and standalone scalar function | [One function](#does-the-registry-need-another-parameter-compiler) for every finite integer parameter list. | Equality includes the return and complete parameter frame. [Control leaf comparisons](#does-linking-the-registry-compile-the-expressions-again) cover the empty frame. |
| Integer and mixed parameter functions | [Shared scalar compiler and frame](#do-mixed-parameters-duplicate-the-integer-lowering) | [Registered calls](clight.md#registered-calls-with-mixed-scalar-arguments) derive the converted inputs and use the standalone proof. Calls with visible writes require stronger preservation premises. |
| Pure I32/U8 and general integer trees | One integer compiler | Two judgments justify how it reads inputs. |
| [Integer returns with and without calls](#does-arithmetic-over-calls-need-another-integer-compiler) | Both traversals use the same cast, unary and binary nodes. | Lean proves that the entire function agrees on the straight-line, call-free fragment. The direct call also agrees with the existing caller. |
| [Pure and stored integer decisions](#does-a-branch-copy-the-calls-that-follow-it) | Shared builders choose the test and short-circuit arms. | The pure traversal passes its consumer into each arm. The stored traversal saves a result and continues once. |
| Zero arguments and general typed calls | One call compiler for the prepared argument interface | The adapter proves that the empty list satisfies the general interface. |
| [Stored and prepared arguments](#are-the-two-argument-traversals-duplicate-lowering) | Same `Scall` builder, two sequencing rules | The stored caller can leave a pure value in an expression. The prepared argument interface reads a designated temporary for each operand. |
| [Pointer argument and caller reload](#does-a-pointer-argument-need-another-call-compiler) | One call builder and shared frame rules. The fixed assignment and return [also serve the packed writer](#does-a-packed-writer-duplicate-field-lowering). [The enclosing call](#does-the-consumer-recompile-the-writer) reuses the scalar compiler. [Two writes](#do-two-writes-need-two-lowerers) use the same call builder twice. | Connect the writing body to the stored registry and a program entry. |
| [Local and nested writer calls](#can-one-writer-call-have-two-lowerings) | A shared writer definition and call builder, with two choices of caller statement for the same local operands. | Choose a single schedule for this overlap before exposing both through a common export. Preserve the order of effects and the stated target bounds. |
| Calls in a subscript or assignment | One ordered list of operands supplies the sequencing. | Each consumer must justify the load, store or arithmetic operation that follows. |
| [Stored floating results](#do-stored-floating-results-require-another-float-compiler) | [Pure expressions](../LeanC/Native/ScalarExpr.lean#L74) and [stored calls](../LeanC/Native/StaticConstruction.lean#L768) share the casts, both negations and [strict floating operations](../LeanC/Native/ScalarExpr.lean#L22). | The stored traversal must also preserve returned values in temporaries across later calls. |
| Incremental floating builders and the recursive compiler | They share the operator nodes and the corresponding value proofs. | An existing operand can have different code from one compiled out of a scalar tree. |
| Signed I32 operands widened to I64 before addition | The [adapter](#how-does-the-widening-sum-reuse-the-binary-rule) reuses the general binary statement and execution theorem. | Its caller expects a result relation on the original signed operands. |
| [Arguments supplied by calls](#does-each-argument-need-a-new-lowering-rule) | Repeated and distinct callees use the same argument list and scalar call compiler. | Each use must read the state left by the preceding call. A declaration must resolve to the same implementation at every use. |
| [Source costs and path bounds](#do-the-resource-traversals-duplicate-lowering) | Neither produces Clight syntax. | There are two ways of calculating standard bounds. Lean proves they agree. |
| [A field reached through a pointer](#does-a-packed-writer-duplicate-field-lowering) | Local and dereferenced roots share the member traversal. The second view of the field exists only in a proof. | Compare the two writer interfaces for repeated signature and resource calculations. Retain the old carrier as a packed-store precondition. |
| [Two accesses to a packed word](#does-a-second-field-access-duplicate-lowering) | One builder fixes the assignment target for inline expressions and results in temporaries. | Check that the second operation uses the first store’s bytes and that both operations fit together. |
| [Direct and computed heap access](#do-direct-and-computed-pointers-duplicate-lowering) | The pure paths share an emitter for variables, additions and conditionals. The [nested writer](#can-one-writer-call-have-two-lowerings) also sequences pointer additions. | The direct contracts package the block mapping and initialization premises differently. |
| Historical Rocq and current Lean | The two implementations selected syntax independently for overlapping fragments. | No theorem equated their source languages or outputs. |
| Clight and printed C | The retired printer traversed the term again. | No proof yet transfers the Clight guarantee to the text. |

The same-format comparison and the exact float-to-integer cast reuse the general builders. The 15 files marked **Case** include six source specializations and nine target specializations. Most of their repetition concerns how a call composes with its consumer.

**What changed in the floating-point paths.** [Negation, logical negation and casts](../LeanC/Native/FloatUnary.lean#L181) and [comparison](../LeanC/Native/FloatComparison.lean#L95) each have one node builder used by the incremental and recursive routes. [`ScalarRunIn`](../LeanC/Native/FloatUnary.lean#L168) states the value law for every state satisfying the operand assumptions. For example, [`FloatCode.neg`](../LeanC/Native/FloatUnary.lean#L210) and the [induction on scalar evaluation](../LeanC/Native/ScalarExpr.lean#L129) both invoke [`ScalarRunIn.neg`](../LeanC/Native/FloatUnary.lean#L185). Earlier versions constructed the same node and proved this step twice. Sharing the rule leaves incremental users free to supply previously certified operands.

For the increment, [the assignment client](../Examples/NativeResources.lean#L68) passes [the source proof](../Examples/SourceComplexity.lean#L165) to [`DefinedI32.assign`](../LeanC/Native/Construction.lean#L53). This reuses [the control leaf](../LeanC/ControlConstruction.lean#L90) with the original source and resource proofs. [`assign_exact`](../LeanC/Native/Construction.lean#L56) proves that the statement puts the same expression returned by [`certifyI32`](../LeanC/Native/Certificate.lean#L60) in the first temporary beyond the scope. [`I32Correct.same_code`](../LeanC/Native/Construction.lean#L86) shows that changing the input domain or budget cannot change the code for the same expression when both constructions succeed.

[`lower`](../LeanC/Native/Scalar.lean#L64) uses [`Tree.toInteger`](../LeanC/Clight/IntegerModel.lean#L370) to translate between two internal tree types. [`lowerIntegerWith`](../LeanC/Native/Scalar.lean#L34) constructs the integer Clight operations. The general [`certifyInteger`](../LeanC/Native/ScalarExpr.lean#L207) uses that same last step.

Two evaluation proofs remain. [`lower_correct`](../LeanC/Native/Scalar.lean#L170) starts from evaluation of a small tree with a slot-to-integer lookup. [`integer_exact_with`](../LeanC/Native/Integer.lean#L32) starts from a typed `IntegerTerm` derivation with a kind and value at each initialized slot. It also allows frame slots. Sharing the compiler does not establish equivalence of those premises.

Lowering means constructing the actual Clight expression or statement. Compare the source term, its contract and the delivered AST separately. Equal ASTs say nothing by themselves about the cost of constructing two different source computations. The following seventeen scalar and call comparisons are checked by `lake env lean Clight/CompCert4LeanProbe.lean`. They introduce no production entry point.

| Comparison | What Lean proves | Consequence |
|---|---|---|
| [Signed I32 against general integers](../Clight/CompCert4LeanProbe.lean#L1340) | For every `DefinedI32` expression, a `CheckedInteger` exists at signed 32 bits with the same original `CExpr`, input family, result function and resource obligation in the same context. Its Clight expression is equal to the one delivered by the I32 path. | The general integer representation covers this family. This inclusion is one-way. The proof uses the underlying integer constructors so it can preserve the exact tree. |
| [Small scalar against general integer code](../Clight/CompCert4LeanProbe.lean#L1359) | For every I32/U8 tree the embedding [preserves the result kind](../LeanC/Clight/IntegerModel.lean#L388). The two interfaces return identical Clight syntax by definition. | The embedding keeps explicit casts and leaves implicit promotions implicit. No new source expression or cost is computed during lowering. |
| [Byte addition](../Clight/CompCert4LeanProbe.lean#L1418) | Adding the U8 literals 1 and 2 with [CheckedScalar.add](../LeanC/Clight/Scalar.lean#L170) and [CheckedInteger.ring](../LeanC/Clight/Integer.lean#L305) yields different Clight syntax. LeanC charges one work unit versus three at every input size. | The first relies on promotion in addition. The second inserts two explicit casts. Substituting the latter can break a fixed budget even though both have constant growth. This explains why the preceding two results are insufficient for a blanket replacement. |
| [Floating operations](../Clight/CompCert4LeanProbe.lean#L1441) | On operands from `FloatCode.ofScalar`, the incremental negation, logical negation, format cast and mixed comparison builders agree exactly with [lowerScalarExpr](../LeanC/Native/ScalarExpr.lean#L85). | The [unary](../LeanC/Native/FloatUnary.lean#L210) and [format](../LeanC/Native/FloatFormat.lean#L181) builders now share the recursive compiler’s nodes and proofs. They can also consume a separately certified operand. The compiler already delegates literals and integer leaves of the floating fragment to [`lowerFloat`](../LeanC/Native/FloatFromInteger.lean#L88). The proof covers the specified common inputs. |
| [Integer conversions](../Clight/CompCert4LeanProbe.lean#L1457) | For every checked integer, casting to any fixed integer type or floating format before or after embedding into the scalar language produces the same `CExpr`. Preparation succeeds in exactly the same contexts. The incremental and structural paths emit identical casts. | The specialized and scalar terms have different internal forms. On this intersection the same source expression determines both the charge and the result type. This is stronger than the byte addition comparison. |
| [Floating to integer](../Clight/CompCert4LeanProbe.lean#L1478) | When the truncated value fits the destination, the exact and ordinary casts have the same term, result, admissible contexts and Clight code. [A counterexample](../Clight/CompCert4LeanProbe.lean#L1509) proves binary32 300.75 converts to U8 44, yet 300 cannot fit U8. | Keep both source contracts. [`FloatCode.toIntegerExact`](../LeanC/Native/FloatToInteger.lean#L197) now derives the weaker premise from the stronger one and reuses [`FloatCode.toInteger`](../LeanC/Native/FloatToInteger.lean#L189). The proof preserves the promised integer and eliminates a second cast implementation. |
| [Same floating format](../Clight/CompCert4LeanProbe.lean#L1499) | The same-format cast and comparison agree with the general builders on arbitrary certified operands, including their proof records. | [`FloatCode.castSame`](../LeanC/Native/FloatFormat.lean#L197) and [`FloatCode.compare`](../LeanC/Native/FloatFormat.lean#L201) are specializations. Both operands still undergo the explicit casts that the source charges. |
| [Mixed floating operands](../Clight/CompCert4LeanProbe.lean#L3051) | For any two stored operands, work adds three units to their sum, peak cells take the maximum and preparation checks both callees’ prices and the combined resource proof. Linkage includes both operands. The Clight code preserves dispatch order and temporary layout. | Both casts and the operation cost work in LeanC. They add no Clight transitions of their own when used as subexpressions. Count the source operations independently of the transitions. |
| [One checked floating operation or two separate operands](../Clight/CompCert4LeanProbe.lean#L3086) | Both forms admit exactly the same contexts and emit the same complete function for every pair of precisions and every supported arithmetic operation or comparison. | The grouping of evidence introduces no extra cast or return. |
| [Integer to float in a stored expression](../Clight/CompCert4LeanProbe.lean#L3105) | Both ways to place the conversion have the same admission and function for every checked integer declaration and either precision. | This also covers a character byte. |
| [Original integer leaf](../Clight/CompCert4LeanProbe.lean#L3117) | For every checked fixed-width integer leaf the original integer return theorem still applies. | The `pure` abbreviation supplies the scalar evidence. |
| [Widening sum](../Clight/CompCert4LeanProbe.lean#L1708) | For arbitrary certified I32 operands the adapter uses the general code and bounds. Lean checks the original two casts, explicit sequence of operand statements, final assignment, binary cost formula and extra resource context by definition. | The [adapter proof](#how-does-the-widening-sum-reuse-the-binary-rule) establishes the entry and result conditions separately. The explicit AST in this comparison is a specification of the output. No production function calls the probe. |
| [One integer parameter](../Clight/CompCert4LeanProbe.lean#L3175) | Returning the sole parameter via integer lookup or the mixed interface gives the same prototype, expression, admission and complete Clight function at every fixed-width integer kind. | This checks the overlap for a single read. The [frame theorem](#do-mixed-parameters-duplicate-the-integer-lowering) covers arbitrary lists. |
| [Floating identity](../Clight/CompCert4LeanProbe.lean#L3190) | At either precision the actual parameter and returned value agree bit for bit for every pattern. The call is silent and preserves old blocks. | This includes signed zeros, subnormals and NaN payloads. It concerns an unchanged return. Arithmetic has its own result laws. |
| [Slot read and input preservation](../Clight/CompCert4LeanProbe.lean#L3289) | At any valid position of any scalar prototype, the Clight variable uses that position and type. The [input representation](../Clight/CompCert4LeanProbe.lean#L3276) survives rebinding at that type. | No renaming table or separate numbering for floats is needed. |
| [Ordered mixed calls](../Clight/CompCert4LeanProbe.lean#L3298) | The actual entry contains the calls from the argument computations in order, followed by one dispatch to the resolved position. | This counts syntactic sites. The execution theorem selects the actual path through guards. |
| [Zero arguments](../Clight/CompCert4LeanProbe.lean#L1374) | For every fixed-width integer result, the empty argument list gives the same source term, context, bounds, [call statement](../LeanC/Native/ExternalCall.lean#L62), entry condition and result relation, including trace, destination and final memory. | [CertifiedCall](../LeanC/Native/CertifiedCall.lean#L47) now invokes [TypedCall](../LeanC/Native/TypedCall.lean#L97) with the empty list, including the same linked callee. It reuses the statement, bounds and execution theorem. The general body proof quantifies over lists satisfying its precondition. A nullary callee only needs to handle the empty list. |

### Who constructs each node?

A practical way to read the inventory is to start at the delivered code. Find the definition that chooses the target constructor, its type, operands and order. A theorem can mention the same constructor many times when it describes evaluation or rules out an invalid state. Count those as proof obligations. Compare two builders by fixing the same source, environment and destination, then checking equality of their outputs. Check the domains and postconditions separately before removing a proof.

| Operation | Where Clight syntax is chosen | What looked like duplication | Verdict and evidence |
|---|---|---|---|
| A direct call | [`callCode`](../LeanC/Native/ExternalCall.lean#L62) builds `Scall` with its typed global reference. | [Typed calls](../LeanC/Native/TypedCall.lean#L97) arrange arguments. [Stored callers](../LeanC/Native/StaticConstruction.lean#L585) select a global slot and result temporary. [Heap calls](../LeanC/Native/HeapCalls.lean#L37) supply allocator signatures. | Shared instruction. [`returning_eq`](../LeanC/Native/StaticConstruction.lean#L2419) compares the stored call with the statement delivered to a standalone client. |
| A nested field | [`fieldCode`](../LeanC/Native/FieldLocation.lean#L96) chooses the member identifier and qualified result type. | [`lowerPath`](../LeanC/Native/NestedFields.lean#L23) used to spell out `Efield` again while walking the parent declarations. | Removed the repeated node. [`field_step`](../Clight/CompCert4LeanProbe.lean#L2597) proves the old syntax for every selection. The traversal still has to establish that the field belongs to the actual parent. |
| An array member | [`addCode`](../LeanC/Native/PointerOffset.lean#L25) converts the index to U64 and forms the address. [`loadCode`](../LeanC/Native/PointerOffset.lean#L77) forms the dereference. | [`indexedField`](../LeanC/Native/ArrayElement.lean#L47) used the shared addition and wrote out `Ederef` again. | Removed the repeated dereference. [`indexed_field`](../Clight/CompCert4LeanProbe.lean#L2600) proves both equalities. The member proof still needs array decay and the offset within the enclosing aggregate. |
| A static literal subscript | [`address`](../LeanC/Native/StaticIndex.lean#L31) and [`indexed`](../LeanC/Native/StaticIndex.lean#L34) select the global literal, index and element type. | This also uses addition and dereference. The index is used as supplied. The member builder inserts a cast. | Similar instructions with different operands. Sharing this path would require accounting for the cast and proving the input and result types agree. |
| A registry | [`ScalarRegistry.definitions`](../LeanC/Native/StaticConstruction.lean#L1805) maps each source slot to one function. | Closed registries and one-caller entries previously assembled programs separately. | One builder now supplies both. [`append_eq`](../LeanC/Native/StaticConstruction.lean#L2108) proves that adding a caller leaves the entire previous list unchanged and appends exactly its own definition. |

For a small reproducible check, run `rg -n '\bScall\b|\bcallCode\b' LeanC`. Two matches mention `Scall` directly. [`callCode`](../LeanC/Native/ExternalCall.lean#L62) constructs it. [`directCalls`](../LeanC/Native/TypedCall.lean#L143) pattern matches on it to prove preservation of call sites. This search locates candidates. The equalities above provide the mathematical evidence. It does not establish that all translations in the repository are unique.

**What this says about repeated work.** The [registry builder](../LeanC/Native/StaticConstruction.lean#L1805) traverses all slots when producing a new image. Equality under extension is a statement about the resulting syntax. There is no caching or incremental compilation guarantee. A repeated *use* of a slot must still execute the call and pay its cost every time.

### Where do two files independently choose Clight syntax?

This historical comparison uses revision `99d3c82` for the deleted files. Retrieve a definition with `git show 99d3c82:Clight/I32Lowering.v`, substituting the file in the table. These comparisons describe overlapping cases, with potentially different accepted domains.

| Operation | Rocq implementation | Native Lean implementation | What the difference means |
|---|---|---|---|
| Small I32 and U8 tree | `lowerScalar` in `I32Lowering.v:11` and `lower` in `I32Lowering.v:26` | [`lower`](../LeanC/Native/Scalar.lean#L64) via [`toInteger`](../LeanC/Clight/IntegerModel.lean#L370) | The small Rocq compiler selects each node itself. Its signed wrapper promotes a byte root. The Lean embedding preserves the root kind. An equivalence claim would have to specify the requested result type. |
| Fixed-width integer operations | `lowerInteger` in `IntegerConversions.v:18` | [`lowerIntegerWith`](../LeanC/Native/Scalar.lean#L34) | Both choose operators, promotions and result types. The Lean compiler takes a slot mapping for parameters or temporaries. |
| Floating constants and casts from integers | `lowerFloat` in `FloatExpr.v:7` | [`lowerFloatWith`](../LeanC/Native/FloatFromInteger.lean#L78) | Each implementation reuses its own integer compiler. Operand translation and the rounding theorem are separate responsibilities. |
| Mixed scalar operations | `lowerScalar` in `ScalarExpr.v:8` | [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64) | Both select leaf compilers, casts and arithmetic. The recursive Lean function takes a term indexed by its scalar declaration. |
| Local place and address | `addressPlace` in `ObjectExpr.v:74` and `lowerAddress` in `ObjectExpr.v:126` | [`localPlace`](../LeanC/Native/ScalarExpr.lean#L58) and [`addressOf`](../LeanC/Native/LocalAddress.lean#L19) | Check the slot, object type and address. The frame allocation and release proofs have additional obligations. |
| Aggregate member declarations | `nativeMember` in `CompositeDeclarations.v:10` | [`lowerMember`](../LeanC/Native/CompositeMembers.lean#L37) | The Rocq function can fail on an invalid bit-field. The Lean input already contains the validity proof. Both construct a Clight member. |
| Member selection | `fieldCode` in `CompositeFields.v:46` | [`lowerPath`](../LeanC/Native/NestedFields.lean#L23) | Both emit `Efield`. The Lean traversal follows the original typed expression and uses the parent declaration at each step. |
| Static indexing | `indexAddress` in `StaticLiterals.v:257` and `indexRead` in `StaticLiterals.v:258` | [`address`](../LeanC/Native/StaticIndex.lean#L31) and [`indexed`](../LeanC/Native/StaticIndex.lean#L34) | Both build pointer addition and dereference. Establishing that the addressed element is live and initialized still needs a memory proof. |

**After retirement.** The [proof review](rocq_lessons.md) records all 35 removed units. The combination of volatile allocation inputs, exact paths, memory lifetime and prefix guarantees still requires a Lean proof.

### One certificate for the general scalar family

[`certifyInteger`](../LeanC/Native/ScalarExpr.lean#L207), [`certifyFloat`](../LeanC/Native/ScalarExpr.lean#L212) and [`certifyFloatLiteral`](../LeanC/Native/ScalarExpr.lean#L217) are Lean abbreviations. They embed the existing checked term into [`certifyScalarExpr`](../LeanC/Native/ScalarExpr.lean#L198). Each requires the [same source evidence](../LeanC/ScalarConstruction.lean#L220). The term specifies one result per input. Preparation establishes the domain and resource requirements for this context. None of the three abbreviations traverses the tree or emits a separate instruction.

Inside a larger operation, [`integer_lowering`](../LeanC/Native/Integer.lean#L93) and [`scalar_expr_lowering`](../LeanC/Native/ScalarExpr.lean#L192) prove facts about the operands. For example, [a pointer store](../LeanC/Native/PointerConstruction.lean) has to cover the entire write including the address and right operand. A separate standalone value certificate could only justify the value. [`CheckedInteger.inScope`](../LeanC/ScalarConstruction.lean#L201) also replaces three local copies of the restriction to declared inputs in allocation, pointer stores and field updates.

**Where the guarantee stops.** The lower-level functions that return syntax remain callable, as do the incremental floating builders. A proof about all matching states can be vacuous when none exists. The prepared route constructs a matching state for each input and the [delivery theorem](../LeanC/Native/Coverage.lean#L201) retains that coverage. This result covers the default empty list of explicit scalar parameters. [Mixed parameters](#do-mixed-parameters-duplicate-the-integer-lowering) get their matching states from the frame proof. It supplies the expression part of the stored-body guarantee below.

### Does a guarded division need another evaluation proof?

The [signed example](../Examples/AllocationOperands.lean#L68) narrows the existing input to the nonzero case, constructs its checked quotient and passes both proofs to [`land`](../LeanC/ControlConstruction.lean#L206). The proof determines the original expression. The algorithm author can then prove that the computed function is zero at zero and one elsewhere. The library supplies the evaluation of the composite expression and derives the resource obligations of the [stored body](../Examples/AllocationOperands.lean#L113).

| Question | Evidence | What it rules out |
|---|---|---|
| Is this another compiler? | [`Computes`](../LeanC/ControlConstruction.lean#L112) abbreviates the existing evaluation judgment. [`control`](../LeanC/ControlConstruction.lean#L119) projects the same indexed witness. | No second source tree or Clight emitter is introduced. |
| Can a cost proof select the cheaper arm? | [`EvalIn.unique`](../LeanC/Control.lean#L304) fixes the value and test count for a given control term and environment. [`EvalIn.choice`](../LeanC/ControlUsage.lean#L154) reduces the resource choice to that arm. | A [signed nonzero input](../Examples/AllocationOperands.lean#L88) costs five units. Only zero costs two. |
| Can logical OR use the same guard premise as logical AND? | [`wrong_guard_denied`](../Examples/SourceObjects.lean#L81) excludes every result function for that construction on the full U64 domain. | Zero would select the undefined division. |
| Does an empty branch justify standalone delivery? | [`dead_denied`](../Examples/SourceObjects.lean#L53) and [`no_dead_export`](../Examples/NativeControl.lean#L97) exclude source preparation and delivery respectively. [`skipped_exact`](../Examples/NativeControl.lean#L103) proves the enclosing expression returns one. | Restricting an otherwise valid certificate to no inputs cannot produce a delivery. |

The [integer](../LeanC/Native/Coverage.lean#L276) and [floating](../LeanC/Native/Coverage.lean#L320) coverage theorems quantify over the original expression. Each requires one control witness for the whole domain. They prove the type and value of the selected Clight expression, exact silent execution and coverage under every supported target resource context. [The full statement and limits](clight.md#what-a-guarded-expression-proves) distinguish this result from a theorem about every raw expression. In particular, the generic delivery record retains the chosen origin and postcondition. It cannot strengthen a weak specification selected by a client.

### Does storing a body compile it again?

**No.** [`CFunc.Body`](../LeanC/Func.lean#L187) stores the existing integer control, floating control or scalar construction. It has no recursive expression constructors. [`CFunc.Body.deliver`](../LeanC/Native/Coverage.lean#L379) selects that construction’s existing delivery theorem. Lean checks these three equalities by definition.

| Stored term | Same Clight code | What remains to prove elsewhere |
|---|---|---|
| [Integer guard](../Examples/NativeControl.lean#L19) | Storing `n && (n / n)` preserves the direct assignment for every input. | [Execution](../Examples/NativeControl.lean#L36) uses the matching input temporary and counts the selected tests. |
| [Mixed scalar](../Examples/NativeScalar.lean#L54) | The assignment uses the expression returned by `certifyScalarExpr` at the first fresh temporary. | The input relation fixes the initial bits. |
| [Floating guard](../Examples/NativeScalar.lean#L58) | The assignment equals the original floating branch code. | Its value theorem still depends on the floating observation model. |

**What does storage add?** Each [body constructor](../LeanC/Func.lean#L187) requires preparation under `ctx.forReturn`. [`CFunc.Body.admitted`](../LeanC/Func.lean#L253) recovers an inhabited domain, the expression proof and acceptance of the entire return in the original `ctx`. [`CFunc.ExpressionLowering`](../LeanC/Native/Coverage.lean#L491) retains that evidence. Its Clight result for this general case is an assignment. The [parameter frame theorem](#what-changed-for-parameter-frames) additionally implements a callable function for the supported signatures.

[The mixed expression](../Examples/SourceScalar.lean#L169) fits 11 work units and no scratch cells. [`body_fits_iff`](../Examples/SourceScalar.lean#L203) quantifies over every way of storing that expression in the specified context. A stored body exists exactly when the limits allow at least 12 work units and one live parameter cell. Choosing a different body constructor cannot avoid the return charge. Dropping the context equality from this statement would allow a proof under different limits.

[The source judgment](../LeanC/Func.lean#L263) recovers the original evaluation rules independently of the promised answer. [`activation`](../LeanC/CallUsage.lean#L65) derives the unique result, the exact path charge, the cost of return and the parameter cells. [`Implements.behavior`](../LeanC/Native/Coverage.lean#L456) extracts these facts and the execution contract from the delivered assignment for every input. It constructs a matching initial environment and covers all matching environments. The [client](../Examples/NativeControl.lean#L48) obtains the result with no proof about individual Clight instructions.

### Does linking the registry compile the expressions again?

**A duplicate return sequence was present in `582b15e`.** For a parameterless `CFunc.Body.scalar`, [IntegerCall](../LeanC/Native/IntegerCall.lean#L304) returned the expression directly. The registry instead emitted an assignment, then returned the temporary. Both used the same arithmetic compiler. Counting definitions called `lower` missed this difference. For the literal 37 the two functions had the same result and source costs, with two and five Clight transitions respectively.

**The registry now sends the selected expression directly to return.** [`consume`](../LeanC/Native/Coverage.lean#L390) passes the consumer to the existing integer or floating control compiler, or applies it immediately to the scalar expression. [`Evaluates.selected`](../LeanC/Native/Coverage.lean#L413) proves that each source evaluation reaches this consumer with a well-typed expression of the specified value. Only the tests on that path precede the consumer. The [guarded example](../Examples/NativeControl.lean#L144) uses the same tree with an assignment for standalone delivery and a direct return for the function. There is no intermediate result temporary in the callee.

**What makes two functions equal?** [`closedScalar`](../LeanC/Native/StaticConstruction.lean#L547) compares the entire function against [`deliverScalar`](../LeanC/Native/IntegerCall.lean#L304) over an empty parameter list. One compiler typically uses temporaries and the other uses frame variables. [`scalar_slots_congr`](../LeanC/Native/ScalarExpr.lean#L267) proves that only positions with typed references can affect the output. [No such reference exists](../LeanC/Variables.lean#L12) in an empty scope. The two conventions therefore yield the same code even inside conversions and mixed expressions.

| Overlap | Machine-checked comparison | Scope |
|---|---|---|
| [Floating scalar and control leaf](../Clight/CompCert4LeanProbe.lean#L2303) | Same source context, result, statement for any consumer and entire Clight function. | In `ec9ecc4` the same comparison distinguished two and five steps. Both routes now take two. |
| [Integer scalar and control leaf](../Clight/CompCert4LeanProbe.lean#L2320) | Same four equalities for every fixed-width integer result, including a result computed from a float. | The result type determines the return conversion. |
| [Fixed-width integer and scalar embedding](../Clight/CompCert4LeanProbe.lean#L2335) | Same statement for any consumer and same complete function. | Includes both signed and unsigned widths. |
| [Signed I32 and general integer](../Clight/CompCert4LeanProbe.lean#L2347) | Every admitted signed body has a checked integer witness of the same expression with the same complete function. | The proof uses the earlier embedding. It makes no uniqueness claim about arbitrary constructions. |

The equality claims compare the specified embeddings. They leave open whether unrelated witnesses for a given raw expression always have equal code. [Explicit and implicit promotions](../Clight/CompCert4LeanProbe.lean#L1418) already illustrate why equal observed answers alone cannot justify substitution.

| Question | Construction | Guarantee |
|---|---|---|
| Which computation did the author specify? | [`CFunc.Body.decl_type`](../LeanC/Func.lean#L233) and [`value`](../LeanC/Func.lean#L238) recover the scalar declaration and result from each prepared body. | [`ClosedExpressions`](../LeanC/Program.lean#L1037) requires the actual entry body at the program’s slot. |
| What prevents a missing implementation? | [`ClosedExpression.facts`](../LeanC/Func.lean#L995) proves executability and excludes calls in the empty scope. The constructor checks every position, empty pools and the program's resource requirement. | Lean rejects [the wrong entry with the same signature](../Examples/AllocationOperands.lean#L309) and [a cap below the registry maximum](../Examples/AllocationOperands.lean#L315). |
| Where is the expression lowered? | [`deliver_exact`](../LeanC/Native/Coverage.lean#L399) equates the stored assignment to the delivered statement for every size map and supported resource extension. The standalone statement and linked function choose different consumers of the same expression. | [`execution`](../LeanC/Native/Coverage.lean#L441) proves all three body forms produce their specified result. |
| What does linking prove? | [`closedReturns`](../LeanC/Native/StaticConstruction.lean#L565) proves the return of the specified value in every body case. [`resolves`](../LeanC/Native/StaticConstruction.lean#L2134) proves the installed definition at every slot with the same global lookup lemma as table calls. | [`returns_iff`](../LeanC/Native/StaticConstruction.lean#L2303) proves the exact observable behavior of the selected entry. |

In [the example](../Examples/NativeControl.lean#L136) the same definitions produce two programs. Changing the starting slot changes the return from 0 to 37. A wrapper returning 0 would lose the second result. The [full contract](clight.md#closed-expression-registries) covers parameterless functions with empty pools. Inter-function calls require a separate connection between caller arguments, callee inputs and the state at dispatch.

### Does the registry need another parameter compiler?

**No.** [`scalar_eq`](../LeanC/Native/StaticConstruction.lean#L1787) proves that the function stored at a typed slot is the same complete Clight function supplied by the general scalar compiler. The proof covers any finite list of fixed-width integer parameters and all supported scalar results. [The general equality](../LeanC/Native/StaticConstruction.lean#L1867) covers both bindings, including mixed scalar prototypes.

What was missing was an executable way to recover the parameter types. [`CVarScope`](../LeanC/Scopes.lean#L34) retains an `IsCType` instance at each position. A marker such as `isCType : Prop` does not compute a width or sign. Inferring a signature by scanning the expression would lose unused parameters. In [the example](../Examples/SourceCall.lean#L794) both the sum and the first projection accept U8 and U16. Only one of them reads the U16.

| Source or target | Evidence | Consequence |
|---|---|---|
| Existing type instance | [`IsCType.integer`](../LeanC/TypeClasses.lean#L31) retains the size and sign with a proof equating the lifted types. [The integer instance](../LeanC/Types.lean#L117) uses reflexivity. | The existing `CIntSize` and `CIntType` declarations moved to the class module so this field can refer to them. Other instances default to no representation. |
| Prototype | [`declared_parameters`](../LeanC/IntegerCall.lean#L100) recovers the original list. [`parameters_injective`](../LeanC/IntegerCall.lean#L111) proves uniqueness from equal scopes and matching witnesses. | The compiler neither asks for new type names nor drops a formal. |
| Stored computation | [`ParameterBody`](../LeanC/Program.lean#L432) identifies a stored `withBody` with the definition built from the parameter values, checked expression and activation proof. | A classification instance by itself cannot admit a function. [The same signature](../Examples/SourceCall.lean#L824) cannot authorize substitution at a different slot. |
| Linked image | [`stored_eq`](../LeanC/Native/IntegerCall.lean#L351) connects the stored compiler to the existing return. [`appendScalar_eq`](../LeanC/Native/StaticConstruction.lean#L2077) preserves the old bodies and entry. | The library [supplies the resolution and matching initial states](../LeanC/Native/StaticConstruction.lean#L1918) for a call with one computed integer argument. [Adding a limit leaves the statement unchanged](../Examples/NativeScalar.lean#L150). |

In [the four-function registry](clight.md#registering-scalar-functions-with-parameters), the original entry still returns 37. A [separate stored entry](clight.md#computed-arguments-in-stored-entries) executes calls from startup. The [source constructor](../LeanC/Func.lean#L527) ties every converted argument to the corresponding position in the registered input. [`delivered_frame`](../LeanC/Native/IntegerCall.lean#L321) exposes the resulting memory of the existing compiler. The [execution proof](../LeanC/Native/StaticConstruction.lean#L1447) uses that memory for later operands. It does not generate a second function body.

### Are the two argument traversals duplicate lowering?

**They overlap in sequencing. They make different promises about where values live.** Both traverse operands in order and preserve earlier results. Both use [`callCode`](../LeanC/Native/ExternalCall.lean#L62) for the `Scall` node, through the [typed call rule](../LeanC/Native/TypedCall.lean#L115) or [stored call builder](../LeanC/Native/StaticConstruction.lean#L581). The surrounding statements can differ even when the source values agree.

| File | What it constructs | What its proof requires |
|---|---|---|
| [Arguments.lean](../LeanC/Native/Arguments.lean#L42) | `wrap` sequences a statement per prepared argument. `registers` reads the designated temporary for every argument. | The prepared arguments give code, registers and preconditions. The next computation must be ready after every possible preceding outcome. The [table example](#does-each-argument-need-a-new-lowering-rule) uses the changed memory. |
| [StaticConstruction.lean](../LeanC/Native/StaticConstruction.lean#L720) | `consumeMany` threads the result expressions and the next free temporary through the existing consumer. A literal needs no statement or temporary. [`invokeThen`](../LeanC/Native/StaticConstruction.lean#L588) emits the enclosing call once. | [`evalMany`](../LeanC/Native/StaticConstruction.lean#L1277) proves the actual Clight list evaluates to the registered bindings after the last operand runs. It relies on preservation of earlier temporaries and the old memory blocks for these scalar computations. |

[The source adapter](../LeanC/Func.lean#L462) only reindexes operands by the existing parameter scope. [Lean proves](../LeanC/Func.lean#L474) that observing the list through this adapter gives the same ordered list for any traversal. [`Actual`](../LeanC/Program.lean#L631) pairs an in-range value family with its original expression and derivation. [`ScalarActual`](../LeanC/Program.lean#L643) packages a result and derivation for any scalar position. These source definitions construct no target syntax.

**Review decision.** Keep the shared scalar function compiler. Treat the two argument traversals as a possible consolidation, with no general equality theorem between them. Replacing the second with the first would introduce register assignments for pure arguments. Moving a read past a write can change its value. A common rule would have to prove which results may safely stay as expressions and when to save a value. [The new entry](clight.md#computed-arguments-in-stored-entries) exercises both argument positions, including a call whose result is ignored by the callee.

### Do stored floating results require another float compiler?

**The new code reuses the scalar rules.** [`ComputesScalar`](../LeanC/Func.lean#L500) generalizes the original integer evidence. [`ComputesInt`](../LeanC/Func.lean#L601) is an abbreviation for its fixed-width integer case. [`withComputed`](../LeanC/Func.lean#L760) stores one prepared derivation for any supported scalar result. The declaration fixes the result type. For a conversion, [the source constructor](../LeanC/Func.lean#L542) needs a defined result for every selected input. [Infinity](../Examples/SourceCall.lean#L1106) shows why the destination type alone is insufficient.

[The stored consumer](../LeanC/Native/StaticConstruction.lean#L768) uses the same integer cast, [float cast and unary nodes](../LeanC/Native/FloatUnary.lean#L181) as [the pure compiler](../LeanC/Native/ScalarExpr.lean#L64). [The new proof](../LeanC/Native/StaticConstruction.lean#L1238) explains why a scalar returned into a temporary still satisfies the existing `ScalarRunIn` premise after later calls. [Evaluation](../LeanC/Native/StaticConstruction.lean#L1492) then applies the original [conversion](../LeanC/Native/FloatToInteger.lean#L174) and [format](../LeanC/Native/FloatFormat.lean#L171) theorems. This covers storage and sequencing without repeating the IEEE arithmetic proofs.

Follow one conversion in the [example](../Examples/SourceCall.lean#L1049). The source combines the checked call, negation and narrowing to compute a value. [Preparation](../LeanC/Func.lean#L729) requires an inhabited domain, the resource bound for the activation and coverage of nested calls. The [registry](../LeanC/Program.lean#L1005) also checks the actual definitions at those slots and the combined program budget. Only the [target traversal](../LeanC/Native/StaticConstruction.lean#L771) asks [`floatCastCode`](../LeanC/Native/FloatUnary.lean#L183) to construct the cast here. [The evaluation proof](../LeanC/Native/StaticConstruction.lean#L1502) refers to that same node. The [example theorem](../Examples/NativeScalar.lean#L283) observes its result bits. Neither proof installs a second cast in the program.

**Where do the two operands meet?** [`BinaryFloat`](../LeanC/Clight/ScalarExpr.lean#L335) selects an existing scalar operation and fixes its result type. [`agrees`](../LeanC/Clight/ScalarExpr.lean#L363) proves the original source expression and result on pure operands. [`lower_binary_float`](../LeanC/Native/ScalarExpr.lean#L79) identifies the emitted node for any slot mapping. The [operation proof](../LeanC/Native/ScalarExpr.lean#L32) accepts any two operands proved in the same state. It covers both the pure recursion and a pair of returned values.

The [stored traversal](../LeanC/Native/StaticConstruction.lean#L729) sequences the left and right operands before applying that builder. Its [shared proof](../LeanC/Native/StaticConstruction.lean#L1419) handles strict integer operations as well. [Keeping earlier results](../LeanC/Native/StaticConstruction.lean#L1405) lets the operation read both values in the final temporary environment. The [example](../Examples/NativeScalar.lean#L339) checks four direct calls for two occurrences of the same quotient. Those four calls implement four source uses.

[One delivery theorem](../LeanC/Native/StaticConstruction.lean#L2596) now supplies the last step in six examples. Once a prepared body can extend the registry, the conditions for that preparation characterize unique delivery. The [floating client](../Examples/NativeScalar.lean#L314) supplies its source admission equivalence and the registry extension. No new Clight proof is required to produce the program.

### Can the same scalar be lowered two ways?

**The author can group the evidence two ways.** For example, a floating comparison can be one checked scalar expression, or it can combine two separately checked operands inside a stored computation. Compare what each file does with that choice.

| File | What the construction or proof determines | Does it choose Clight syntax? |
|---|---|---|
| [Func](../LeanC/Func.lean#L503) | A scalar leaf retains the original term, declaration and result function. Its bindings permit no unproved data reads. [Preparation](../LeanC/Func.lean#L741) has exactly the scalar expression’s obligations in the zero-parameter activation context. | No |
| [CallUsage](../LeanC/CallUsage.lean#L317) and [Program](../LeanC/Program.lean#L525) | The selected path uses the term’s existing charges. The registry supplies the price of each actual callee. | No |
| [StaticConstruction](../LeanC/Native/StaticConstruction.lean#L755) and [ScalarExpr](../LeanC/Native/ScalarExpr.lean#L64) | The stored consumer passes the whole leaf to `lowerScalarExpr`. For separately supplied operands it sequences their evaluation, then uses the shared operator builder. | Yes, one traversal per chosen construction |
| [CompCert4LeanProbe](../Clight/CompCert4LeanProbe.lean#L3086) | For arbitrary checked floating operands and for integer-to-float casts, the admission propositions are equivalent and the returned functions are equal. | It compares the existing definitions. It supplies no production path. |

[The library equality](../LeanC/Native/StaticConstruction.lean#L1635) relates the complete returned function to the certified scalar expression for **every** such leaf. The [mixed example](clight.md#direct-scalar-operands-in-stored-expressions) goes further by using a floating comparison as an operand of integer addition. That case tests the boundary of the pure grammars.

### Does calling a registered function add another lowering?

**The call uses [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) with the empty argument list.** The additional proofs connect the caller's demands to an existing implementation. They require no client theorem about the generated instructions.

| Obligation | Where it is discharged | Why it matters |
|---|---|---|
| Identity | [`binding`](../LeanC/Program.lean#L1092) and [`invocation`](../LeanC/Program.lean#L1097) get the existing typed reference from [`callResolves.ref`](../LeanC/Program.lean#L53) and use `CFunc.invoke`. | Slots 0 and 2 both return signed I32. [Substitution fails](../Examples/AllocationOperands.lean#L342) even with unlimited work. |
| Source resources | [`prepareCall`](../LeanC/Program.lean#L1111) needs the exact lookup, caller admission and callee price proof. [`usage`](../LeanC/Program.lean#L1139) adds one return and one dispatch to each body path. | A program cap of three permits the registry. [Calling slot 0 requires four](../Examples/AllocationOperands.lean#L336) even though [the selected path costs three](../Examples/AllocationOperands.lean#L357). The extra [return and dispatch count](../Examples/SourceCall.lean#L617) also has to fit. |
| Clight implementation | [`assign`](../LeanC/Native/StaticConstruction.lean#L2342) supplies the installed function and its return proof to the typed call compiler. [`covered`](../LeanC/Native/StaticConstruction.lean#L2376) constructs matching states. | [`execution`](../LeanC/Native/StaticConstruction.lean#L2392) proves the result in the registry image with unchanged memory, an empty trace, the exact temporary update and target bounds. [`same_code`](../LeanC/Native/StaticConstruction.lean#L2383) proves that changing the admitted caller limits leaves the statement unchanged. |

The [two integer calls](../Examples/NativeControl.lean#L192) return 0 and 37 in the same image. The [floating call](../Examples/NativeControl.lean#L209) preserves the registered observation. The standalone invocation and [a stored caller](clight.md#a-stored-caller-as-the-program-entry) now share the exact call statement.

**Why add a case to `CFunc`?** The scope of a `withBody` expression consists of its parameter declarations. A parameterless function needs a separate source of typed references to call functions. [`withCall`](../LeanC/Func.lean#L757) takes a checked body and its existing `CVarRef` in the global scope. The return proof uses [`forActivation`](../LeanC/Func.lean#L138) with zero parameters. There is no new naming scheme, function list or call syntax.

| Question | Checked evidence | Consequence |
|---|---|---|
| Can the registry silently change the result? | Replacing 37 with 42 [passes ordinary signature and cost resolution](../Examples/AllocationOperands.lean#L427). | [`linkedIn`](../LeanC/Program.lean#L248) requires the same definition. [The program proof fails](../Examples/AllocationOperands.lean#L434). |
| Does the caller count the return? | [`stored_cost`](../LeanC/Program.lean#L1193) adds the callee return, dispatch and caller return to the callee expression. [`stored_price`](../LeanC/Program.lean#L1200) proves that the price follows the selection under a new model. | [Entry admission](../LeanC/Program.lean#L1248) also checks the program maxima. |
| Is there a second compiler for this call? | [`returning_eq`](../LeanC/Native/StaticConstruction.lean#L2419) identifies the function body as the original delivered call followed by a return of its temporary. | [`same_code`](../LeanC/Native/StaticConstruction.lean#L2479) covers the entire program under a change of admitted caller limits. |
| Who proves the enlarged image correct? | [The library](../LeanC/Native/StaticConstruction.lean#L2457) proves execution from every startup state. | [The two clients](../Examples/NativeControl.lean#L225) obtain the exact trace and exit from the delivery proof. |

### Does each caller compile its callee again?

Consider [the five-function registry](../Examples/AllocationOperands.lean#L442). Its entry at slot 4 calls slot 3, which calls slot 0. Slots 1 and 2 remain installed. [The client](../Examples/NativeControl.lean#L262) obtains the program with `fiveReady.deliver outer`.

1. [`CFunc.Body.Chain`](../LeanC/Func.lean#L364) records a derivation from the original checked body. At each step a typed reference selects its predecessor. The time, memory and additional prices are indices determined by the constructors. A missing resource proof prevents forming that step. [`append`](../LeanC/Program.lean#L972) requires the selected slot to hold that exact definition and the enlarged program to satisfy the original limit.
2. [`fn`](../LeanC/Native/StaticConstruction.lean#L660) chooses the body for one position. At slot 4 the complete body is [one call to slot 3 followed by a return](../Examples/NativeControl.lean#L270). It contains no copy of the call to slot 0 or its conditional. The two source steps do incur two dispatch charges.
3. [`links`](../LeanC/Native/StaticConstruction.lean#L1842) and [`run`](../LeanC/Native/StaticConstruction.lean#L677) follow the derivation recursively. This is where the proof visits the earlier functions. The [general execution theorem](../LeanC/Native/StaticConstruction.lean#L2220) supplies the result, termination, trace and memory claims for the linked program. [The client theorem](../Examples/NativeControl.lean#L264) instantiates it for exit value zero.

The direct proof covers finite chains of parameterless returns ending in a pure scalar body. [Exact source and target bounds](clight.md#finite-chains-of-direct-returns)

### Does arithmetic over calls need another integer compiler?

**The arithmetic nodes are shared.** [`lowerIntegerWith`](../LeanC/Native/Scalar.lean#L34) traverses pure integer trees. [`layout`](../LeanC/Native/StaticConstruction.lean#L752) sequences calls and delegates scalar leaves to [the scalar compiler](../LeanC/Native/ScalarExpr.lean#L64), which passes integer trees to that compiler. Both use [`intCastCode`](../LeanC/Native/Scalar.lean#L24), [`intUnaryCode`](../LeanC/Native/Scalar.lean#L27) and [`BinaryInteger.node`](../LeanC/Native/BinaryInteger.lean#L25). The cast definition moved from the floating module so both paths can use it. The pure traversal derives operand promotions from the tree. The call traversal has those premises in its source derivation.

**The sequencing has a separate purpose.** A Clight expression cannot contain `Scall`. Each call needs a statement, followed by a read of its result. In [the example](clight.md#stored-integer-operations-over-registered-calls), the reference to slot 2 occurs twice. Both calls must execute and count toward the source budget.

| Question | What the implementation uses | What Lean checks |
|---|---|---|
| Why another source constructor? | [`CExpr.ComputesScalar`](../LeanC/Func.lean#L500) indexes the evidence by the original `CExpr`, result kind, value and context. [`withComputed`](../LeanC/Func.lean#L760) stores that derivation and its admission. | `withBody` uses parameter bindings. `withCall` forwards a single return. The new case can use different slots in a tree. Each occurrence must resolve to its original definition. [Substitution fails](../Examples/AllocationOperands.lean#L538) even if the replacement has the same type and price. |
| Are there two accounting rules? | The [body price](../LeanC/Func.lean#L655) can be computed under a fresh model. The [context](../LeanC/ExprResource.lean#L213) charges the actual expression. | [`charges_eq`](../LeanC/Program.lean#L525) proves agreement for every resource model when the expression is linked and the registry supplies the callee prices. [Selected work](../LeanC/CallUsage.lean#L450) is bounded by the declared activation. Neither calculation uses Clight. |
| Where is the syntax chosen? | [`layout`](../LeanC/Native/StaticConstruction.lean#L752) reuses `lowerScalarExpr` for checked leaves and [the direct caller’s sequencing rule](../LeanC/Native/StaticConstruction.lean#L588) for calls. [`BinaryInteger.node`](../LeanC/Native/BinaryInteger.lean#L25) is shared with [binary assignment](../LeanC/Native/CertifiedBinary.lean#L36) and [two integer calls](../LeanC/Native/IntegerPair.lean#L249). | [`direct`](../LeanC/Native/StaticConstruction.lean#L1074) proves the complete function is identical on the single-call overlap. [The recursive proof](../LeanC/Native/StaticConstruction.lean#L1447) establishes that later calls preserve earlier operands. The comparison below covers straight-line arithmetic without calls. |
| Can a client skip the resource proof? | The recursive operand compiler is private. The public [`Prepared.fn`](../LeanC/Native/StaticConstruction.lean#L897) requires source admission. [`deliverInteger`](../LeanC/Native/StaticConstruction.lean#L2559) also needs the program and its selected entry. | [The exact threshold](../Examples/AllocationOperands.lean#L498) rules out the construction at 17 units even though the selected path fits. [An additional limit](../Examples/NativeControl.lean#L296) leaves the entire linked program unchanged when admitted. |

**What agrees without calls or decisions?** [`Prepared.inlineReturn`](../LeanC/Native/StaticConstruction.lean#L1605) proves that every admitted stored computation with an empty call list and zero decisions returns a single Clight expression of the declared type. It has no temporaries. For every input, environment, continuation and starting memory it produces the specified observation in at most two silent transitions, leaving memory unchanged throughout. The proof uses the existing execution theorem and [an induction on the actual consumer](../LeanC/Native/StaticConstruction.lean#L1576).

**Why keep an integer-specific theorem?** [`Prepared.noCalls`](../LeanC/Native/StaticConstruction.lean#L1729) additionally recovers a `CheckedInteger` with the original source expression, kind and result. Its ordinary integer return equals the whole function. The [grammar condition](../LeanC/Native/StaticConstruction.lean#L1643) limits this stronger conclusion to integer trees. It plays no role in admission or generation. A comparison of floating literals produces an I32 without any calls. [Adding that I32 to another integer](../Examples/SourceCall.lean#L1210) falls outside both `IntegerTerm` and the current pure scalar grammar, which embeds integer trees as leaves. [Lean checks](../Examples/NativeScalar.lean#L375) that this example has an empty call list and fails the integer grammar test. It still has the general execution guarantee.

**Did consolidation change the generated code?** [`integer_nodes`](../Clight/CompCert4LeanProbe.lean#L2749) checks the previous equations for every `IntTree`, arbitrary children and any mapping of input slots. The comparison specifies one level of syntax and uses the production compiler on the children. The equations are definitionally equal. The separate `Prepared.noCalls` and `direct` theorems compare complete functions. The execution proof is still needed for trees with multiple calls.

**Does a call to another computed return copy its instructions?** [The example](clight.md#calling-a-stored-integer-computation) gives the caller two temporaries and the callee three. [`computedLinks`](../LeanC/Native/StaticConstruction.lean#L1997) follows the earlier definitions. [`invokeThen`](../LeanC/Native/StaticConstruction.lean#L588) emits a call and passes one temporary to its consumer. The execution proof recurses in a fresh callee frame. The [caller’s budget](complexity_extensibility.md#nested-computed-returns) pays every use even when both references resolve to one definition.

**Where is the proof required?** [`computedAdmission`](../LeanC/Program.lean#L1005) states the source conditions for appending a computed scalar body to a checked registry. [`integerDelivery_iff`](../LeanC/Native/StaticConstruction.lean#L2576) uses precisely those conditions for a unique image when the entry is signed I32. Both require that the caller’s scope fits within the previous registry. The proof covers finite nesting of parameterless computations and [ordered scalar arguments](clight.md#registered-calls-with-mixed-scalar-arguments) to a scalar helper, including [floating results](clight.md#floating-results-in-stored-computations). Cyclic calls and caller-visible writes in this family remain open.

### Does a branch copy the calls that follow it?

**For the stored integer family Lean proves that it does not.** For example, consider `(test() ? a() : b()) + c()`. An emitter that placed the rest of the addition inside each branch could emit two copies of `c()` and still run only one. An execution proof alone would miss that duplication.

| File | What it does for this expression | What to check |
|---|---|---|
| [Func](../LeanC/Func.lean#L583) | The guard determines the input subtypes of the arms. The operands determine the typed expression and its result. | Only inputs reaching an arm require the corresponding arithmetic proof. A standalone body requires an inhabited domain. |
| [Program](../LeanC/Program.lean#L93) and [CallUsage](../LeanC/CallUsage.lean#L317) | Resolve all referenced slots. Derive work and scratch space before producing instructions. | Link both arms. Charge only the executed arm on a selected path. Check the [uniform limits](complexity_extensibility.md#calls-inside-guarded-operands) for admission. |
| [Control](../LeanC/Native/Control.lean#L23) | Supplies the shared conditional, Boolean normalization and placement of the right operand for logical AND and OR. | Its [pure traversal](../LeanC/Native/Control.lean#L38) can pass the final assignment into each arm. |
| [Native/StaticConstruction](../LeanC/Native/StaticConstruction.lean#L715) | Each arm stores its result in the same fresh temporary. A single statement sequence continues with `c()`. | The [execution proof](../LeanC/Native/StaticConstruction.lean#L1370) preserves earlier operands. The [syntax theorem](../LeanC/Native/StaticConstruction.lean#L1022) separately preserves every call occurrence. |

[`Prepared.call_sites`](../LeanC/Native/StaticConstruction.lean#L1022) compares two lists for **every** prepared derivation. [`directCalls`](../LeanC/Native/TypedCall.lean#L143) reads the generated Clight body, visiting both arms. [`dispatches`](../LeanC/Native/StaticConstruction.lean#L912) lists the identifiers in the order required by the source derivation, placing a nested argument before its parent. Neither traversal builds any Clight nodes.

[The inventory theorem](../LeanC/Native/StaticConstruction.lean#L1067) proves this list is a permutation of the original [`exprCalls`](../LeanC/Func.lean#L20) identifiers. That traversal lists a parent before its arguments. With no calls inside arguments the two lists agree exactly. With nested arguments, [the source example](../Examples/SourceCall.lean#L932) lists slots `[1, 2, 1, 0, 1]` while [the generated program](../Examples/NativeScalar.lean#L199) contains `[1, 0, 1, 2, 1]`. Both have three calls to slot 1. This establishes multiplicity in the code. The selected branch determines how often those sites execute.

In [the checked example](../Examples/NativeControl.lean#L349), the source and target both list slots `[0, 2, 0, 2, 2, 4, 2]` after translating identifiers. The guard skips a quotient and the conditional skips slot 4. Four calls execute in this frame. Only one call follows the join. [Execution and scope](clight.md#calls-in-guards-and-branches)

**Remaining overlap.** A pure conditional can fit both traversals. They share the test and short-circuit builders. Their continuations differ. The stored compiler reserves a temporary for the decision even when there are no calls. There is no general equality of the two function bodies on this overlap. The [straight-line equality](../LeanC/Native/StaticConstruction.lean#L1729) requires zero decisions.

### Why do so many definitions match on the same constructors?

Take the [integer-to-float conversion](../LeanC/Func.lean#L547). Adding this case touches four library files. Only [one line in the stored consumer](../LeanC/Native/StaticConstruction.lean#L771) chooses the cast node, using the same builder as a conversion between floating formats. The other matches still impose a maintenance cost.

| Traversal of the stored computation | What it produces | What the conversion changes |
|---|---|---|
| [`charges`](../LeanC/Func.lean#L655), [`Accounted`](../LeanC/Func.lean#L712) and [`pathCost`](../LeanC/CallUsage.lean#L317) | Source charges, proof obligations for callees and the selected input’s usage | Price the cast once in the resource model. Add one standard work unit. Retain the operand’s call obligations. |
| [`Linked`](../LeanC/Program.lean#L93) | A proposition about actual definitions at typed slots | The operand still has to link to the same functions. |
| [`slots`](../LeanC/Native/StaticConstruction.lean#L817) and [`decisions`](../LeanC/Native/StaticConstruction.lean#L699) | Temporary declarations from the same fold as the emitter, plus a separate decision count | Neither changes. [`slots_length`](../LeanC/Native/StaticConstruction.lean#L834) relates the two to the source calls. |
| [`steps`](../LeanC/Native/StaticConstruction.lean#L869) and [`peak`](../LeanC/Native/StaticConstruction.lean#L884) | Bounds on Clight transitions and fresh bytes | Neither changes. The cast is part of an expression. The source still charges it. |
| [`layout`](../LeanC/Native/StaticConstruction.lean#L752) and [`Prepared.fn`](../LeanC/Native/StaticConstruction.lean#L897) | The Clight statement and the function that contains it | Emit the cast around the operand and pass it to the consumer. |
| [`dispatches`](../LeanC/Native/StaticConstruction.lean#L912) and [`directCalls`](../LeanC/Native/TypedCall.lean#L143) | Expected call sites from the source derivation and observed sites in the Clight body | The cast contributes no call. [`Prepared.call_sites`](../LeanC/Native/StaticConstruction.lean#L1022) proves the two lists equal. Both include the sites in a skipped arm. |
| [`evaluate`](../LeanC/Native/StaticConstruction.lean#L1447) and [`inlineCode`](../LeanC/Native/StaticConstruction.lean#L1576) | Proofs about the existing consumer | Apply the conversion law to the operand value. When no slots are needed, prove that the consumer receives a single typed expression. |

**What could be consolidated?** The declarations, target bounds and expected call sites repeat the same recursion through many unary and strict binary nodes. A shared traversal could compute those results together. Preserve the independent observation of the generated statement in `directCalls`. Computing both lists from the same source walk would lose the check against the emitted body. Source accounting must also remain usable before Clight is imported.

### When several functions are called `lower`

There are **19 definitions** in `LeanC/Native/` whose names start with `lower` or `emit`. Reading their bodies gives the following breakdown. This count concerns these names only. Other builders such as [`callCode`](../LeanC/Native/ExternalCall.lean#L62) also construct code.

| Count | What the definitions do | Where to inspect |
|---|---|---|
| 6 | Recursively compile a tree or path. The domains are integer operations, mixed scalar operations, integer control, floating control, nested fields and pointer offsets. Several invoke one another. | [`lowerIntegerWith`](../LeanC/Native/Scalar.lean#L34), [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64), [`Control.emit`](../LeanC/Native/Control.lean#L38), [`FloatControl.emit`](../LeanC/Native/FloatControl.lean#L21), [`lowerPath`](../LeanC/Native/NestedFields.lean#L23), [`Pointer.emit`](../LeanC/Native/PointerOffset.lean#L72) |
| 1 | Handle two floating forms. A literal becomes a constant. An integer conversion casts the result of the shared integer compiler. | [`lowerFloatWith`](../LeanC/Native/FloatFromInteger.lean#L78) |
| 3 | Construct composite declarations needed to interpret field accesses. | [`lowerMember`](../LeanC/Native/CompositeMembers.lean#L37), [`lowerMembers`](../LeanC/Native/CompositeMembers.lean#L95), [`lowerRow`](../LeanC/Native/CompositeRegistration.lean#L12) |
| 9 | Choose a slot convention, convert the small source tree, or expose the code of an existing construction. None adds another recursive Clight translation. | [`lowerScalarExpr`](../LeanC/Native/ScalarExpr.lean#L85), [`lowerFloat`](../LeanC/Native/FloatFromInteger.lean#L88), [`lowerInteger`](../LeanC/Native/Scalar.lean#L57), [small tree](../LeanC/Native/Scalar.lean#L64), [signed I32](../LeanC/Native/Construction.lean#L22), [scalar](../LeanC/Native/ScalarConstruction.lean#L75), [integer control](../LeanC/Native/ControlConstruction.lean#L28), [floating control](../LeanC/Native/FloatControl.lean#L78), [field selection](../LeanC/Native/FieldConstruction.lean#L25) |

The following rows trace the calls to the definition that constructs each Clight node.

| Starting point | Where code is constructed | What the other files do |
|---|---|---|
| [Prepared scalars](../LeanC/Native/ScalarConstruction.lean#L75) | [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64) delegates integer terms to `lowerIntegerWith` and floating leaves to `lowerFloatWith`. The mixed operations preserve the same slot mapping. | The preparation theorem adds input coverage and selects a destination. There is no second recursive scalar compiler in that file. |
| [Prepared integer control](../LeanC/Native/ControlConstruction.lean#L28) | [`Control.certify`](../LeanC/Native/ControlConstruction.lean#L20) uses [`Control.emit`](../LeanC/Native/Control.lean#L38) for conditionals, short-circuit operations and casts. | The prepared form chooses a fresh temporary. The emitter delegates its leaves to the existing arithmetic compilers. |
| [Floating control](../LeanC/Native/FloatControl.lean#L78) | Its [recursive emitter](../LeanC/Native/FloatControl.lean#L21) passes a floating scalar to its consumer or calls [`branchCode`](../LeanC/Native/BranchResources.lean#L22), which uses `Control.emit` for the guard. | There are separate traversals of integer and floating result arms. They share guard lowering. The integer emitter also handles logical normalization. |
| [Nested fields](../LeanC/Native/FieldConstruction.lean#L25) | [`certifyPath`](../LeanC/Native/NestedFields.lean#L174) calls [`lowerPath`](../LeanC/Native/NestedFields.lean#L23) to build the local and field expressions. | [`lowerRow`](../LeanC/Native/CompositeRegistration.lean#L12) and [`lowerMembers`](../LeanC/Native/CompositeMembers.lean#L95) build the composite **declarations** used to interpret the path. One declaration can serve many accesses. |
| [Computed addresses](../LeanC/Native/PointerOffset.lean#L82) | [One emitter](#do-direct-and-computed-pointers-duplicate-lowering) for variables, displacements and guarded choices. | The memory proofs justify the selected allocation and permissions for each consumer. |

### Do direct and computed pointers duplicate lowering?

**They did.** The direct load and store each assembled the final Clight statement separately from the computed path. Both now pass `Pointer.var r` to the [same emitter](../LeanC/Native/PointerOffset.lean#L72) as computed addresses. The [direct read](../LeanC/Native/CertifiedPointer.lean#L67) still hides the mapping from source allocations to target blocks. The [direct store](../LeanC/Native/HeapAssignment.lean#L102) uses the destination's mapping. Lean checks equality of the code and equivalence of the entry conditions for [reads](../Clight/CompCert4LeanProbe.lean#L1917) and [stores](../Clight/CompCert4LeanProbe.lean#L1935). These comparisons leave the two interfaces' postconditions and resource assumptions separate.

| Question | Mechanism | What it guarantees |
|---|---|---|
| Which expression did the author construct? | [The source example](../Examples/SourcePointers.lean#L90) combines typed operand proofs. | Lean infers the expression as an index of the resulting proof. `choice.pointer` recovers it. |
| Which slot is initialized? | [`atRoot`](../LeanC/PointerConstruction.lean#L25) uses the existing guard judgment. | [A defined path selects exactly one slot](../LeanC/PointerConstruction.lean#L70). The caller supplies the live generation, starting index and contents for that input. Two arms can [use different declarations](../Examples/SourcePointers.lean#L232). |
| What prevents a bad read? | [Reversing the arms](../Examples/SourcePointers.lean#L186) can move before the allocation. [Seven units of work](../Examples/SourcePointers.lean#L178) cannot cover the original read. | Both failures are proved in LeanC before any Clight import. |
| Who makes the Clight syntax? | [`Pointer.emit`](../LeanC/Native/PointerOffset.lean#L72) delegates tests to [`branchCode`](../LeanC/Native/BranchResources.lean#L22) and displacements to integer control. | Its [three consumers](../LeanC/Native/PointerOffset.lean#L79) assign the address, read from it or write through it. |
| Who proves that syntax works? | [`selected`](../LeanC/Native/PointerOffset.lean#L115) proves the selected Clight type, pointer value and silent steps. [`form`](../LeanC/Native/ComputedPointer.lean#L78), [`read`](../LeanC/Native/ComputedPointer.lean#L87) and [`assign`](../LeanC/Native/ComputedPointer.lean#L106) justify the different operations. | [`coverage`](../LeanC/Native/PointerConstruction.lean#L154) relates source admission to one delivered address statement with matching states for every input. |

A useful overlap is **`p + (g ? i : j)` versus `g ? p + i : p + j`**. Here `p` is a pointer variable and the offsets have the same already promoted integer type. The [source equivalence](../LeanC/PointerConstruction.lean#L104) covers definedness in both directions, the element position and the number of tests. The [standard work and scratch bounds](../LeanC/PointerConstruction.lean#L140) agree. [The Clight syntax agrees for every consumer](../LeanC/Native/PointerOffset.lean#L90), including the [actual delivered read](../Examples/NativeOffset.lean#L69). An extra resource can distinguish evaluation order. Each source still needs its own admission proof. A computed base containing tests also lies outside this equality.

**Repeated syntax and repeated execution are different questions.** For `g ? p : p` the [checked example](../Clight/CompCert4LeanProbe.lean#L1860) shows two occurrences of the same consumer in the Clight tree. A defined integer leaf test transfers control to one of them in one silent step. This matters for generated code size. [Source path costs](../LeanC/PointerConstruction.lean#L227) charge the selected arm once. The project has no general bound on printed code size.

The remaining duplication is in proof obligations. For example, [one call](../LeanC/Native/HeapCallStore.lean) and [two calls](../LeanC/Native/DoubleCallStore.lean) must each preserve the selected slot and the guard inputs across parameter frames. They already use the shared pointer emitter. A further consolidation should preserve their respective memory, evaluation order and resource contracts.

### What changed for parameter frames

Two examples previously built Clight functions and proved local reads and returns by hand. Both now consume the same family proof.

1. [`ParamValues`](../LeanC/Func.lean#L409) assigns a converted value in range to every position in a list of integer kinds. [`argument`](../LeanC/IntegerCall.lean#L141) derives the reference, initialization and range for that position. A body is the original checked integer expression in that scope.
2. [`definition`](../LeanC/IntegerCall.lean#L215) specializes [`scalarDefinition`](../LeanC/IntegerCall.lean#L154). It stores the prepared scalar body. The same context must admit both the expression and the complete return. The [sum expression](../Examples/SourceCall.lean#L118) costs five units. [`activation_fits`](../Examples/SourceCall.lean#L124) proves that the function requires six units and two parameter cells. [`usage_exact`](../LeanC/IntegerCall.lean#L232) accounts for every live parameter and the return. [`implementation_exact`](../LeanC/IntegerCall.lean#L301) shows that using the executable unary definition preserves the invocation admitted during source construction.
3. [`functionFor`](../LeanC/Native/IntegerCall.lean#L152) changes how the shared compiler reads a slot. It uses a frame variable in the callee. [`returnsFor`](../LeanC/Native/IntegerCall.lean#L159) proves that every admitted tuple produces the promised value and that the frame is released. [`definition_correct`](../LeanC/Native/IntegerCall.lean#L871) combines this proof and the source guarantees with a one-function image that initializes and resolves the exact definition. [`callFor`](../LeanC/Native/IntegerCall.lean#L482) applies the return proof to the actual converted argument outcomes.
4. [The identity index](../Examples/NativeArrayAfter.lean#L48) reuses the general subscript rule and adds the caller’s array lifetime proof. [The sum](../Examples/SourceCall.lean#L285) has a source admission theorem for work, cells and events. [`charges_preserved`](../Examples/NativeArguments.lean#L105) identifies those charges for any admitted limits. The client still proves linkage and the trace and result of its complete caller.
5. [A binary expression](../Examples/SourceCall.lean#L322) uses that same sum as its right operand. [Its constructor](../Examples/NativeBinary.lean#L46) passes the requested work, memory and event limits through the nested call to both sampling operations. The third sample supplies the left operand. [`same_code`](../Examples/NativeBinary.lean#L53) proves that all admitted limits give the identical Clight statement for each operator. The [execution theorem](../Examples/NativeBinary.lean#L130) reuses this equality to cover every admitted event limit.

**Why keep the integer function wrapper?** [`functionFor`](../LeanC/Native/IntegerCall.lean#L152) exposes the integer tree directly. [The shared-slot proof](../LeanC/Native/IntegerPair.lean#L107) uses equality of two trees to show that the same function serves both calls, even if the proofs describe different input families. The [scalar function](../LeanC/Native/IntegerCall.lean#L107) reaches the same `lowerIntegerWith` call through the integer case of [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64). Both use the same frame and return constructor.

**Which entry points enforce the budget?** Both `definition` and `callFor` now take `b.scalar.Prepared limits.forReturn`. The earlier expression proof alone could miss the return cost. [`definition_correct`](../LeanC/Native/IntegerCall.lean#L871) proves the function is exactly the one delivered by the general scalar rule. The raw `functionFor` helper remains public and can construct syntax without this evidence. The restriction is on certified delivery. Making it impossible to bypass that restriction through public code producers is still part of [milestone 8](expression_hardening.md#what-would-establish-complete-coverage).

The integer rule covers arbitrary lists of fixed-width integer parameters and checked integer return expressions. It does not automatically derive the body of the volatile sampler. That statement sequence has an explicit source contract and a [Clight implementation proof](../Examples/NativeCall.lean#L62). A caller still has to establish the input relation for all possible argument results.

### Do mixed parameters duplicate the integer lowering?

**The two source interfaces share a single function builder.** A list of [`ScalarDecl`](../LeanC/Clight/ScalarExpr.lean#L6) values specifies the prototype, including unused slots. [`CVarScope.ofScalars`](../LeanC/Func.lean#L381) builds the existing typed scope from either that list or a list of integer kinds. The list supplies executable information that the caller needs for the prototype and converted inputs. It introduces no identifier strings.

| Responsibility | Where it happens | Why it exists |
|---|---|---|
| Select a value | [`CheckedScalarExpr.parameter`](../LeanC/IntegerCall.lean#L13) takes a bounded position. | The position determines the input type. Its proof of declaration yields the original [`CExpr.var`](../LeanC/Clight/ScalarExpr.lean#L95). The integer interface instead reads an initialized slot through `IntegerBindings`. |
| Prove the result and admit the return | [`ScalarDecl.Body`](../LeanC/Func.lean#L395) abbreviates a checked expression. [`return_iff`](../LeanC/IntegerCall.lean#L33) applies to both interfaces. | The result function is an index of the term. The expression and activation must satisfy the chosen context before delivery. |
| Emit the body | [`scalarCode`](../LeanC/Native/IntegerCall.lean#L103) invokes [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64) and the common return builder. | Both interfaces and the registry use it. An explicit parameter reads a frame variable through [`localPlace`](../LeanC/Native/ScalarExpr.lean#L58), also used by the local-address proof. |
| Prove execution | [`read_input`](../LeanC/Native/Parameters.lean#L361) supplies the additional leaf case in [`scalar_expr_exact_in`](../LeanC/Native/ScalarExpr.lean#L101). [`scalar_frame`](../LeanC/Native/ParameterReturn.lean#L303) serves both interfaces. | The parameter and return files prove binding, conversion, frame release and preservation of old blocks. They do not traverse the expression again to choose Clight instructions. |

**What remains separate.** [`deliverScalar`](../LeanC/Native/IntegerCall.lean#L304) also proves facts about a stored `CFunc` with integer parameters. [`deliverParameters`](../LeanC/Native/IntegerCall.lean#L231) gives a [callable function](clight.md#mixed-scalar-parameters) on already converted mixed inputs. The two interfaces describe inputs differently. A traditional integer body gets initialized `IntegerBindings`. A mixed body gets a dependent tuple. [`withParameters`](../LeanC/Func.lean#L754) retains that tuple’s declarations and the body’s admission in the existing `CFunc`. [`PreparedReturn`](../LeanC/Func.lean#L442) packages either derivation for the caller, tying the exact expression and result function to the callee. Its constructors only retain existing evidence.

**Which part is shared?** [One application rule](../LeanC/Func.lean#L527) prices and executes all converted argument positions. [`registeredReturn`](../LeanC/Native/StaticConstruction.lean#L1867) proves that the registered function equals the selected delivery. [`evalMany`](../LeanC/Native/StaticConstruction.lean#L1277) and [`frame`](../LeanC/Native/StaticConstruction.lean#L1184) establish the actual argument values and the return from the invoked frame. [The example](clight.md#registered-calls-with-mixed-scalar-arguments) exercises both representations in one linked program. There is no extra argument traversal for mixed prototypes.

**Remaining gap.** [The pointer case](#does-a-pointer-argument-need-another-call-compiler) preserves the first result across a second read. General mixed calls still need evidence that earlier values survive later effects. The raw [`returnExpr`](../LeanC/Native/ParameterReturn.lean#L61) helper can still construct syntax without admission.

### Does a mixed scalar return need another compiler?

**No.** [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64) takes a function from a slot and its integer kind to a Clight expression. The caller supplies temporaries. The callee supplies frame variables. [`scalar_expr_exact_with`](../LeanC/Native/ScalarExpr.lean#L129) requires the declared type and value for each slot. [`scalar_domain_exact_with`](../LeanC/Native/ScalarDomain.lean#L101) also proves the reverse implication under the leaf assumptions. Those assumptions include definedness of the integer and floating leaves. The reverse theorem uses the default empty list of explicit scalar parameters.

The [same source term](../Examples/SourceScalar.lean#L147) computes 0.5 on even U64 inputs and 1.0 on odd inputs. Its three uses have different admission thresholds.

| Use | LeanC charges | What Lean proves |
|---|---|---|
| Expression | 11 work units, 0 cells | [`mixed_cost`](../Examples/SourceScalar.lean#L133) fixes the exact charge. |
| Function | 12 work units, 1 cell | [`return_fits`](../Examples/SourceScalar.lean#L161) includes the return and the parameter. [`too_small`](../Examples/SourceScalar.lean#L169) rules out either missing unit. |
| Call | 15 work units, 1 cell | [`call_fits`](../Examples/SourceScalar.lean#L190) adds the caller's slot read, argument conversion and dispatch. |

[`deliverScalar`](../LeanC/Native/IntegerCall.lean#L304) requires the complete return obligation and produces the callable function with its proof. [`scalar_delivery_iff`](../LeanC/Native/IntegerCall.lean#L775) characterizes existence for any checked scalar result over any list of fixed-width integer parameters. The [entry witness](../LeanC/Native/IntegerCall.lean#L817) for the unary call resolves that same function. [`mixed_call`](../Examples/NativeScalar.lean#L89) proves the exact result bits, preservation of other temporaries and existing memory, silence and a bound of seven Clight transitions with eight temporary bytes and zero retained bytes. The result holds in every matching state. It makes no claim about machine cycles or a complete C entry point.

### What the call specializations actually repeat

**One native call node.** [`callCode`](../LeanC/Native/ExternalCall.lean#L62) is the only builder of `Scall` under `LeanC/`. [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) requires evidence for the source call, callee price, slot mapping, signature and return behavior. Its result fixes the statement to the argument sequence around that node. The [nullary adapter](../LeanC/Native/CertifiedCall.lean#L77) invokes the same rule with an empty list. [Allocation and release](../LeanC/Native/HeapCalls.lean#L37) also use `callCode`. Counting nodes alone would miss a duplicate translation of the operands, so we also follow the list construction below.

[Arguments.wrap](../LeanC/Native/Arguments.lean#L42) emits the sequence. [Arguments.execute](../LeanC/Native/Arguments.lean#L179) proves that each operand starts in the state its predecessor reached and that earlier results survive. [Arguments.executeRecorded](../LeanC/Native/Arguments.lean#L129) also retains each operand’s execution segment for [observing writes](../LeanC/Native/Contract/ArgumentHistory.lean). [Arguments.thenUse](../LeanC/Native/OperandUse.lean#L24) applies the original theorem to a consumer, preserving the intermediate memory and both traces. Its premise `KeepsLimits` requires a proof that the combined execution respects the context’s additional target limits. The table describes direct reuse in the implementation. The equality proofs above have narrower statements.

| Files | Work already shared | Remaining specialization |
|---|---|---|
| [IntegerCall](../LeanC/Native/IntegerCall.lean#L482), [CallIndex](../LeanC/Native/CallIndex.lean#L33) | The shared integer return rule uses `lowerIntegerWith` with frame slots. Unary and multi-argument calls reuse `certifyCallIn`. The index uses `certifyArrayAfterIn`. | Establish the linked function and prove that the caller’s selected array element is still initialized. |
| [CallStore](../LeanC/Native/CallStore.lean#L82), [HeapCallStore](../LeanC/Native/HeapCallStore.lean#L147), [PackedCall](../LeanC/Native/PackedCall.lean#L56), [CallOffset](../LeanC/Native/CallOffset.lean#L36) | [Argument.thenUse](../LeanC/Native/OperandUse.lean#L56) sequences the call with a consumer. | The consumers build the specific assignment or offset operation. They prove different facts about a frame, live heap, packed carrier or final address. Repetition lies in composing the effects and establishing the next precondition. |
| [IntegerPair](../LeanC/Native/IntegerPair.lean#L209), [DoubleCallStore](../LeanC/Native/DoubleCallStore.lean#L43) | Both use the pair adapter to the same list rule as the one-operand stores. | The first combines saved values with an operator. The second consumes them as value and displacement. Both need consistent linking and preservation of the first result. |
| [WideSum](../LeanC/Native/WideSum.lean#L36), [CertifiedBinary](../LeanC/Native/CertifiedBinary.lean#L36), [IntegerPair.Binary.assign](../LeanC/Native/IntegerPair.lean#L249) | The widening sum now calls the general builder. | The pair rule reads already typed result temporaries directly. The widening proof does not cover that third form. |

The six corresponding [source cases](#calls-and-combinations-that-deserve-review) specify the computation, resource admission and preservation premises. They do not emit Clight instructions. The [historical integer lowering](rocq_lessons.md#supporting-constructions-in-dependency-order) used a different kernel.

### Does a pointer argument need another call compiler?

**The call uses the existing compiler.** The apparent repetition in [HeapCallStore](../LeanC/Native/HeapCallStore.lean#L336) comes from two different source programs. In one, the caller assigns a returned value. In the other, the callee writes to the caller’s object before it returns. Moving the assignment across that boundary would change what the callee can read.

| Responsibility | Evidence | What is specific to this case |
|---|---|---|
| Construct the source | [`Prepared`](../LeanC/CallStore.lean#L453) uses existing typed slots, the original `CExpr.invoke`, heap generation and sequence costs. | A fixed assignment and return under the prototype `(T*, T) → T`. The [constructor](../LeanC/CallStore.lean#L465) supplies the derived time and cell bounds to `CExpr.invoke` and checks the additional body charges through `coversCall`. The registry has no `CFunc` case for this body yet. |
| Bind arguments | [`Binding`](../LeanC/Native/Parameters.lean#L21) uses one binder for scalars and pointers. [`Frame.enterBody`](../LeanC/Native/ParameterReturn.lean#L73) serves both pure and writing functions. | Preserve the original block and offset in a pointer-sized local. A write to the caller’s object [cannot corrupt that local](../LeanC/Native/Parameters.lean#L231). |
| Choose callee syntax | [`implementation`](../LeanC/Native/HeapCallStore.lean#L402) uses the same [store and return](../LeanC/Native/ParameterReturn.lean#L66) as the packed writer. [`assign_step`](../LeanC/Native/HeapAssignment.lean#L22) and [`Realizes.read`](../LeanC/Native/PointerRead.lean#L78) prove the component operations. | This is a specialized body template. A future registry entry should reuse this function or prove agreement before replacing it. |
| Call and read | [`assign`](../LeanC/Native/HeapCallStore.lean#L757) selects slot zero in [`assignAt`](../LeanC/Native/HeapCallStore.lean#L699), which uses [`callCode`](../LeanC/Native/ExternalCall.lean#L62) and [`Executes.call`](../LeanC/Native/CallResources.lean#L116). [`storeReload`](../LeanC/Native/HeapCallStore.lean#L809) and [`arguments`](../LeanC/Native/HeapCallStore.lean#L870) reuse the same two statements. | A standalone sequence ends after the load. An argument list passes both registers to a consumer. The proof identifies the updated memory in both interfaces. |

[Coverage](../LeanC/Native/HeapCallStore.lean#L786) constructs a state for every admitted input. [`run`](../LeanC/Native/HeapCallStore.lean#L830) proves the result for every matching entry state. [`executeArgs`](../LeanC/Native/HeapCallStore.lean#L916) is a composition theorem. It assumes a continuation that consumes those values. The next theorem supplies a concrete consumer.

### Does the consumer recompile the writer?

**No.** One source occurrence of the writer supplies one statement. The caller saves its result, loads the changed cell into a second temporary, then calls the consumer on the two temporaries. [The ordered evaluation proof](../LeanC/Native/HeapCallStore.lean#L890) identifies both registers. It proves an equality about this execution and emits no instructions.

| Review question | Where to look | What the proof buys |
|---|---|---|
| What must the author construct? | [`Applied`](../LeanC/CallStore.lean#L782) and [the source example](../Examples/SourceCallStore.lean#L373) | Two distinct typed slots, a checked consumer, the exact input pair and the nested resource obligations. The author can use `consumeConstant` without specifying a Clight term or a work count. |
| Which argument representation reaches the function? | [`original`](../LeanC/Native/HeapCallStore.lean#L1258) and [`values`](../LeanC/Native/HeapCallStore.lean#L1195) | The first equality identifies the original two source expressions. The second identifies the two Clight actuals at frame entry. Stored and computed arguments share [one binding proof](../LeanC/Native/ParameterReturn.lean#L20). |
| Where is the second call built? | [`assign`](../LeanC/Native/HeapCallStore.lean#L1311) → [`PreparedReturn.call`](../LeanC/Native/IntegerCall.lean#L445) → [`frameCall`](../LeanC/Native/IntegerCall.lean#L409) → [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) | The last step wraps the existing argument statements around `callCode`. The integer [`scalarCall`](../LeanC/Native/IntegerCall.lean#L465) and [`callFor`](../LeanC/Native/IntegerCall.lean#L482) use the same frame rule. |
| Does linking rebuild either body? | [`pairImage`](../LeanC/Native/IntegerPair.lean#L60) and [`resolves`](../LeanC/Native/HeapCallStore.lean#L1221) | The image installs two existing functions. The proof identifies both definitions and prototypes in the same environment. |
| Can the user obtain verified code for less work? | [`fits_iff`](../LeanC/CallStore.lean#L918), [`deliver`](../LeanC/Native/HeapCallStore.lean#L1463) and [the two client equivalences](../Examples/NativeCallStore.lean#L188) | In this example the same statement can be delivered exactly at or above the source thresholds. Budget proofs precede lowering. The example’s [execution theorem](../Examples/NativeCallStore.lean#L209) specializes the library guarantee to a U16 store and a binary32 sum. |

**Remaining specialization.** The writer uses a fixed body template [shared with packed writes](#does-a-packed-writer-duplicate-field-lowering). This proof supplies a two-function environment and an expression statement. It leaves open registration of the writing body in `CProgram`, execution from a program entry and preservation of argument order by a printer. A raw `CExpr` alone still cannot certify this behavior.

### Does each pointer branch contain a copy of the call?

**No.** Passing a call as the continuation to `Pointer.emit` could place it in both arms of a conditional. [The computed form](../LeanC/Native/HeapCallStore.lean#L561) passes only an address save to that traversal. The writer dispatch follows the completed selection. The caller’s later reload evaluates the source address a second time. That second occurrence is intentional and [charged in LeanC](../LeanC/CallStore.lean#L894).

| Question | Evidence | Consequence |
|---|---|---|
| Is there another pointer language? | [`Actuals`](../LeanC/CallStore.lean#L311) groups two existing typed variables or a `Pointer` and `CheckedScalarExpr` with their shared environment. | The latter form needs the selected base position. Both feed the same `CExpr.invoke` prototype. [`Prepared.defined`](../LeanC/CallStore.lean#L488) recovers the existing pointer judgment in either case. |
| What does the compiler share? | [`dispatch`](../LeanC/Native/HeapCallStore.lean#L673) proves the call once for an exact pointer and scalar. [`assignAt`](../LeanC/Native/PointerConstruction.lean#L110) lets the existing read compiler target a fresh slot. | The selection proof preserves the original slots, including any used by the scalar. |
| How is duplication excluded? | [The source inventory](../LeanC/CallStore.lean#L866) contains exactly the two typed sites in parent-first order. [The target theorem](../LeanC/Native/HeapCallStore.lean#L1321) inspects both branches, both function bodies and the actual caller statement. | Moving the parent call after the operands gives exactly the writer and consumer identifiers. The partial observer [`directCalls`](../LeanC/Native/TypedCall.lean#L143) is shared with the stored compiler. |
| Could an input change the intended result? | [A stale pair is rejected](../Examples/SourceCallStore.lean#L449). | [The client execution theorem](../Examples/NativeCallStore.lean#L251) recovers the same heap value and floating result as the original variable example from the length and root pointer. |

The [source inventory](../LeanC/CallStore.lean#L856) puts the parent first, then records each argument’s calls from left to right. For a writer followed by a reload or another writer, each argument has at most one call. Moving the parent to the end preserves sibling order in both cases. More deeply nested calls require the [recursive argument rule](#does-a-branch-copy-the-calls-that-follow-it).

### Do two writes need two lowerers?

**No.** Both uses of the same typed writer need to execute. The library selects the target syntax in [`codeAt`](../LeanC/Native/HeapCallStore.lean#L645) once for either result position. [`assignAt`](../LeanC/Native/HeapCallStore.lean#L699) supplies the execution proof. The original single writer uses position zero. The second invocation uses position one.

| What looks repeated | What the code does | Why it matters |
|---|---|---|
| Source preparation | [`ThenWrite.next`](../LeanC/CallStore.lean#L581) uses `compute` with the first post-state, the existing function contract and the second part of the sequence proof. | A caller cannot choose a different input heap for the second write. [Both charges](../LeanC/CallStore.lean#L661) must fit the same context. |
| Statement and argument forms | [`sequence`](../LeanC/Native/HeapCallStore.lean#L1092) composes two assignments. [`argumentAt`](../LeanC/Native/HeapCallStore.lean#L860) exposes an assignment as a scalar operand. [`ordered`](../LeanC/Native/HeapCallStore.lean#L1069) recovers the same postcondition and both converted values. | The sequence ends after the two writes. The argument form must also preserve the first register until a consumer can read it. [The linked consumer](clight.md#a-consumer-of-two-saved-writer-results) uses both saved registers. |
| Call-site and execution proofs | [`dispatches`](../LeanC/Native/HeapCallStore.lean#L1105) counts two calls to one identifier and none inside its body. [`run`](../LeanC/Native/HeapCallStore.lean#L1119) proves both effects in order and the final memory, values, trace and bounds. | Counting calls alone cannot distinguish two calls with the same identifier in reverse order. In [the example](../Examples/NativeCallStore.lean#L300), reversing the writes would leave 2 in the only selected cell at length two. The verified result is 1. |

**Why does the second operand need an index?** [`Second`](../LeanC/CallStore.lean#L684) tells the existing application rule which evidence it needs. [`Pair`](../LeanC/CallStore.lean#L728) requires a proved write and reload sequence or the existing `ThenWrite` judgment. A choice alone cannot produce code. [`Applied`](../LeanC/CallStore.lean#L782) requires this evidence, the two exact parameter values, the consumer’s checked body and the full call’s resource proof. The old `h.Applied consumer ref input` still selects a reload. For two writes, `pair.consumeConstant` supplies the second operand and derives the standard bounds.

[The target proof](../LeanC/Native/HeapCallStore.lean#L1250) selects the matching existing argument construction. Both cases share [the same outer dispatch](../LeanC/Native/HeapCallStore.lean#L1311) and [delivery theorem](../LeanC/Native/HeapCallStore.lean#L1463). [The block-map equality](../LeanC/Native/HeapCallStore.lean#L1403) checks that choosing another matching heap realization cannot change the statement. [The example](../Examples/SourceCallStore.lean#L559) excludes a stale input pair at construction, before any target proof is requested.

### Can one writer call have two lowerings?

**Yes.** [`overlap`](../Examples/NativeCallStore.lean#L398) exhibits two accepted proofs for the first call in [this source construction](../Examples/SourceCallStore.lean#L631). Both have the same `CExpr`, initial contents, typed slots, selected cell and value, with limits of 10 work units and two cells. Lean proves equality of the linked images, a singleton list of calls to the same symbol on each side, and **inequality of the delivered statements**.

| Responsibility | Local arguments | Nested arguments |
|---|---|---|
| Construct the call | [`Actuals.invoke`](../LeanC/CallStore.lean#L367) uses [`invokeAt`](../LeanC/CallStore.lean#L328). | [`Evaluation.call`](../LeanC/CallStore.lean#L1107) uses the same invocation. Its second operand must start in the first operand’s resulting heap. |
| Choose argument order and storage | [`codeAt`](../LeanC/Native/HeapCallStore.lean#L645) passes two existing slots directly in the local case. | [`emit`](../LeanC/Native/HeapCallStore.lean#L1517) saves the address, computes the value one level deeper, then puts the return in a [separate scalar slot](../LeanC/Native/HeapCallStore.lean#L1502). It does this even for two locals. |
| Dispatch and execute | [`writerCall`](../LeanC/Native/HeapCallStore.lean#L521) builds the call. [`writerDispatch`](../LeanC/Native/HeapCallStore.lean#L526) proves the shared rule. | [`invoke`](../LeanC/Native/HeapCallStore.lean#L1734) uses the same rule and implementation. [`execute`](../LeanC/Native/HeapCallStore.lean#L1771) proves the ordering and preservation of earlier results by induction. |

**What the extra constructors mean.** `Evaluation` is a second description of the supported shapes. Its indices fix the existing `CExpr`, input and output contents, and typed result. For example, `Evaluation.read` requires an interior position with a known value **after** evaluation of the pointer. A raw `CExpr.deref` alone gives no such proof. The extra description creates a maintenance obligation when the syntax grows. In [the example](../Examples/SourceCallStore.lean#L624), the author still names intermediate heaps and builds evidence for each subexpression. The first proof of defined behavior comes from those indexed constructors. [Admission](../LeanC/CallStore.lean#L1222) adds the initial state and resource obligations before delivery. A client with only the bare tree would still have to supply the missing evidence.

**Where the duplication stops.** The recursive path reuses the integer compiler and the pointer addition and load builders. It makes its own decisions about sequencing, just as the pure pointer compiler does for branching addresses. The [source judgment](../LeanC/CallStore.lean#L1087) and [memory relation](../LeanC/Native/HeapCallStore.lean#L1572) track intermediate states. Neither emits a statement. The [target budget](../LeanC/Native/HeapCallStore.lean#L1546) bounds execution of the chosen schedule.

**What to consolidate.** Keep a single choice for passing pure locals in any common exporter. A proof of the source specification for each schedule permits different temporary contents and step counts. The comparison above establishes no general equivalence of machine states. Recovering a destination by reloading the selector after the second operand would be unsound. [That operand can overwrite the selector](clight.md#nested-writes-in-both-arguments). The original pure route also supports floating values and conditional addresses outside this recursive rule.

### Does a packed writer duplicate field lowering?

**One traversal emits both forms of field access.** The [caller’s local](../Examples/SourceFields.lean#L23) and the [writer’s pointer parameter](../Examples/SourcePackedCall.lean#L617) use the same Lean function to select members `[1, 0, 2]`. The first selection starts at a variable in one case and a dereference in the other. The container, union, record, bit-field and member witnesses are shared.

| Question | Where Lean checks it | What reaches Clight |
|---|---|---|
| Does this path belong to this expression? | [`SelectionFrom`](../LeanC/Clight/CompositeDeclarations.lean#L323) is indexed by the starting term, final term and member ordinals. [`DeclaredFrom`](../LeanC/FieldConstruction.lean#L18) also checks agreement with the actual declaration, tag uniqueness and size. | [`lowerPath`](../LeanC/Native/NestedFields.lean#L23) chooses the root once and calls the same [`fieldCode`](../LeanC/Native/FieldLocation.lean#L96) for every member. [`indirectPlace`](../LeanC/Native/ScalarExpr.lean#L60) also serves scalar pointer loads. |
| Why is there a second view of the field? | [`localView`](../LeanC/FieldConstruction.lean#L120) gives the caller an expression in its own scope with the same member and coordinates. This lets [coverage](../LeanC/Native/PackedCall.lean#L706) reuse the caller’s initialization proof. | The view exists in a proof. Only the [parameter-rooted place](../LeanC/Native/PackedCall.lean#L480) enters the writer. |
| Why does the place occur twice in the body? | The [source sequence](../LeanC/PackedCall.lean#L241) pays for evaluating the location for assignment and again for the return. [Admission](../LeanC/PackedCall.lean#L289) checks the caller’s requirements and the selected slot’s price. | The [scalar](../LeanC/Native/HeapCallStore.lean#L402) and [packed](../LeanC/Native/PackedCall.lean#L488) writers share [`storeAndReturn`](../LeanC/Native/ParameterReturn.lean#L66). Reading before the store would return the wrong bits. |
| Which code does the proof cover? | [`location`](../LeanC/Native/PackedCall.lean#L504) identifies the selected byte and bit positions. [`calleeReturns`](../LeanC/Native/PackedCall.lean#L556) applies [`update_at`](../LeanC/Native/FieldUpdate.lean#L65) and [`Frame.storeReturns`](../LeanC/Native/ParameterReturn.lean#L266). | The [caller](../LeanC/Native/PackedCall.lean#L624) supplies an address and a temporary to `callCode`. [One direct call](../LeanC/Native/PackedCall.lean#L630) appears in the caller and none in the callee. [`implements`](../LeanC/Native/PackedCall.lean#L718) follows execution of the delivered statement. |

**The later read now composes.** [`Prepared.ThenRead`](../LeanC/PackedCall.lean#L374) requires both the carrier relation and the combined source proof. [`advance`](../LeanC/Native/PackedCall.lean#L775) transports writability to the caller. [`ThenRead.implements`](../LeanC/Native/PackedCall.lean#L815) preserves the call result in one slot and the read in another. The [source example](../Examples/SourcePackedCall.lean#L715) distinguishes the signed result −1, the changed byte 112 and the resulting word 28709. Returning the old word violates the source contract.

**What still repeats?** The source specializations each assemble a two-parameter signature and derive activation costs. The target specializations each connect that signature to the frame and call rules. The scalar writer supports a first store to a live heap cell. The packed writer needs the old word and preserves unselected bits in a caller-owned aggregate. A common writer interface would have to retain these distinct preconditions and results. Neither body is a stored `CFunc` entry yet.

### Does a second field access duplicate lowering?

**One builder fixes the final `Sassign`.** [`bitAssignment`](../LeanC/Native/CertifiedUpdate.lean#L39) takes a certified field path, proof that the root fits and evidence for the bit slice. It returns the assignment function together with a proof of its exact destination. [The pure assignment](../LeanC/Native/CertifiedUpdate.lean#L102) applies it to the lowered integer expression. [The call assignment](../LeanC/Native/PackedCall.lean#L36) supplies it to the operand rule, which uses the call result temporary. Both use [`bitUpdateStep`](../LeanC/Native/CertifiedUpdate.lean#L52) to prove the effect of that statement.

| Question | Evidence that the library requires | Does it emit a statement? |
|---|---|---|
| Can both paths refer to these bytes? | [`SameCarrier`](../LeanC/PackedStore.lean#L273) fixes the same typed root and layout and proves equality of byte offsets and carrier sizes. Each path keeps its own bit position, width and signedness. [`Separate`](../LeanC/PackedStore.lean#L315) permits disjoint byte ranges under the same root. [`Overlap`](../LeanC/PackedStore.lean#L335) covers intersecting units of unequal extent. | No. |
| Can two calls supply consecutive writes in this context? | [`ThenCall`](../LeanC/PackedCall.lean#L61) requires compatible definitions for reused slots and a combined source resource proof. [`follow`](../LeanC/PackedCall.lean#L83) derives the second initialization from the bytes written and any required initial contents. | No. |
| Which word is available after a store? | [`Updates`](../LeanC/Native/PackedReload.lean#L428) relates an existing certificate to the exact store, live permissions, trace and caller temporaries. [`CarrierAfter.writable`](../LeanC/Native/PackedReload.lean#L390) proves the second load from the stored and preserved bytes. | No. |
| How are the operations joined? | [Read](../LeanC/Native/PackedReload.lean#L471), [write](../LeanC/Native/PackedReload.lean#L494) and [second call](../LeanC/Native/PackedCall.lean#L191) establish the appropriate next precondition. [`callsFrame`](../LeanC/Native/CallFrame.lean#L50) establishes visibility of both functions. | [`Certified.sequence`](../LeanC/Native/OperationSequence.lean#L35) constructs the enclosing `Ssequence` in all three cases. |
| Does an author need to reprove the generated code? | [The client](../Examples/NativePackedCall.lean#L103) asks for `throughCall.deliver` or `twice.deliver`. [`implements`](../LeanC/Native/PackedCall.lean#L208) proves both actual stores and the frame conditions for every matching entry. | The client selects the existing implementation. The corollary [`two_calls`](../Examples/NativePackedCall.lean#L108) only extracts consequences. |

[The counterexample to reusing the entry word](../Examples/SourcePackedCall.lean#L159) starts at zero. A write of −1 into the unsigned five-bit view leaves 31. An overlapping signed three-bit read yields −1. Writing 1 through that view leaves 25. Using the original word for the read or the second assignment would give 0 or 1 respectively. [The budget counterexample](../Examples/SourcePackedCall.lean#L191) shows why fitting the two operations independently is also insufficient.

**What happens when the same member belongs to two different records?** [The example](../Examples/SourcePackedCall.lean#L355) uses a record directly and inside a union in the existing container. The same five-bit declaration leads to words at offsets 2 and 10. [Lean rejects](../Examples/SourcePackedCall.lean#L416) an attempt to reuse the new value at byte 10 as the argument read at byte 2. The [entry proof](../LeanC/Native/PackedReload.lean#L235) initializes both under the same root. [The emitted code](../Examples/NativePackedCall.lean#L231) reads the correct argument, and [the two-store proof](../Examples/NativePackedCall.lean#L258) identifies the final contents of both words.

**Why are there two files named `PackedStore`?** [The source file](../LeanC/PackedStore.lean#L342) computes the word that a later access may observe. [The target file](../LeanC/Native/PackedStore.lean#L193) relates these numbers to CompCert's encoding in memory. Its [comparison store](../LeanC/Native/PackedStore.lean#L224) is an existential witness in a proof about a load, with no corresponding instruction. In `PackedReload`, [`CarrierAfter.writable`](../LeanC/Native/PackedReload.lean#L390) uses that theorem to discharge the precondition of the second operation. A [Lean equality for every admitted store followed by an ordinary packed read](../Clight/CompCert4LeanProbe.lean#L2495) identifies the entire statement as `Ssequence` of the existing two statements. It also checks that the first statement’s bounds are unchanged.

[The unequal-width example](clight.md#overlapping-storage-units-of-different-sizes) shows what would go wrong if the memory proof were removed. A one-byte store changes the high byte of a two-byte load. [The source rules](../Examples/SourcePackedCall.lean#L600) reject an argument that always uses the original word. [The target corollary](../Examples/NativePackedCall.lean#L174) proves the resulting call receives the updated high byte and the original low byte.

**What changes in the lowering?** [`CarrierAfter.start`](../LeanC/Native/PackedReload.lean#L421) strengthens the entry predicate of the existing certificate. It emits no instructions. The pure and call proofs establish how each right operand reaches the shared assignment. [The argument theorem](../LeanC/Native/PackedCall.lean#L279) excludes competing input values at the same initial memory for fixed paths and a given stored value. The [supported cases](../LeanC/PackedStore.lean#L384) cover identical, disjoint and intersecting byte ranges under one declared root. Both unary callees preserve caller memory. A callee that modifies the object needs a stronger contract.

### Does a load used as an argument need a new call compiler?

**One unary call rule accepts three sources of the argument.** A control expression, a packed field load and a computed heap load each produce a [`ReadResult`](../LeanC/Native/IntegerCall.lean#L513). This is a property of an existing operand certificate. It requires an empty trace, unchanged memory, a result in range for the source type and a precise update to the first fresh temporary. The earlier store occurs before this operand and has its own proof.

| Layer | Shared implementation | Evidence specific to the operand |
|---|---|---|
| LeanC source | [`argumentCharges`](../LeanC/IntegerCall.lean#L258) includes the actual argument, conversion, body, return and dispatch. [`SequenceProof.admission`](../LeanC/OperationSequence.lean#L41) preserves the whole sequence’s requirements. | [Packed](../LeanC/PackedCall.lean#L94) selects the word of the argument field after the write. [Heap](../LeanC/CallStore.lean#L129) selects the known value at the second address in the updated heap. Both fix the input of the checked body. |
| Linkage | [`Compatible.linked`](../LeanC/Native/IntegerPair.lean#L93) shares the definition for a repeated slot. | A local aggregate must leave both callees visible. A heap realization must use blocks distinct from those of the functions. |
| Lowering | [`readArgs`](../LeanC/Native/IntegerCall.lean#L518) reuses `Argument.integer`. [`callRead`](../LeanC/Native/IntegerCall.lean#L600) delegates to `callFor`. [`assignReadAt`](../LeanC/Native/IntegerCall.lean#L643) proves the return and caller frame conditions. | [`exactRead`](../LeanC/Native/PackedCall.lean#L292) uses the field’s result kind. [The heap proof](../LeanC/Native/HeapCallStore.lean#L198) reads a known element from the resulting heap. Neither reimplements argument casting or parameter binding. |
| Delivery | Both instantiate [`Certified.sequence`](../LeanC/Native/OperationSequence.lean#L35). | [The packed case](../LeanC/Native/PackedCall.lean#L345) retains the exact word and write permissions. [The heap case](../LeanC/Native/HeapCallStore.lean#L272) preserves both pointer paths, the values at both addresses and agreement with every known cell. |

The [packed example](../Examples/SourcePackedCall.lean#L263) rules out a stale input. The [heap example](../Examples/SourceCallStore.lean#L178) distinguishes the original negative result from the unsigned value actually written. The clients obtain proved code directly. Changing from a numeric cap to an O(1) proof gives the same AST for the [field](../Examples/NativePackedCall.lean#L138) and the [heap](../Examples/NativeCallStore.lean#L100).

The two delivery proofs still each construct a matching initial state and extract the postcondition of their own store. Their hypotheses differ. A general rule for more effects would need to carry a changed trace or memory across the argument itself. The current `ReadResult` deliberately excludes both.

### Do different addresses need a second heap lowerer?

**The store and the read use the existing pointer emitter.** [`ThenReadCall`](../LeanC/CallStore.lean#L183) specializes [`ThenReadAt`](../LeanC/CallStore.lean#L129) to the original path. Both go through [one delivery proof](../LeanC/Native/HeapCallStore.lean#L272). The general case adds two source obligations.

1. **Can both paths start in the same state?** [`RootsAgree`](../LeanC/PointerConstruction.lean#L265) compares the typed slots selected on this input. One slot must have one allocation generation and one initial element position. For two defined paths and a realizing heap, [`readyPair_iff`](../LeanC/Native/PointerConstruction.lean#L63) proves that precisely this condition permits a common Clight temporary environment. [A conditional example](../Examples/NativeOffset.lean#L54) constrains the left slot only when selected. [An incompatible example](../Examples/SourceCallStore.lean#L212) reaches the same element in two separate evaluations but requires two initial positions for one slot.
2. **Which value is available?** [`observed`](../LeanC/CallStore.lean#L214) distinguishes equal generation and index from a disjoint cell. An alias sees the converted store. Any other cell needs a previously known value. Lean excludes both [an unknown neighbor](../Examples/SourceCallStore.lean#L220) and [a stale value](../Examples/SourceCallStore.lean#L276) before lowering. [The execution proof](../Examples/NativeCallStore.lean#L130) preserves both cells through the second call, including the case in which they coincide.

[`withEntry`](../LeanC/Native/OperationSequence.lean#L74) carries the second pointer and linkage through the first certificate without emitting syntax. The sequence rule still needs a common entry state for every input and a proof that the store establishes the next precondition.

### How does the widening sum reuse the binary rule?

In `c3e2162`, `WideSum.code` built two `Ssequence` nodes and the widening assignment independently of `CertifiedBinary`. The equality of outputs provided a way to remove that duplication. The remaining [source rule](../LeanC/BinaryInteger.lean#L75) requests two signed I64 conversions and a sum. [`apply_iff`](../LeanC/BinaryInteger.lean#L85) proves the result is exactly the mathematical sum of the original signed I32 values. [The charge](../LeanC/BinaryInteger.lean#L98) includes both operand costs and three operations. These facts have no dependency on Clight execution.

[`certifyWideSumIn`](../LeanC/Native/WideSum.lean#L36) uses the code, bounds and execution theorem of [`certifyBinaryIn`](../LeanC/Native/CertifiedBinary.lean#L89). It proves that the second computation can start in the state left by the first and preserves its saved value. The range proof discharges definedness for every reachable pair. The adapter then recovers [the original result relation](../LeanC/Native/WideSum.lean#L20), including the I32 operands, intermediate memory, ordered traces and exact I64 sum. No commutativity assumption is required. [The two-call client](../Examples/NativeCall.lean#L72) keeps its original contract.

### Which table does the subscript read?

Consider a call that copies cell 0 into cell 2 and returns the new contents of cell 2 as the subscript of that same table. The [source counterexample](../Examples/SourceObjects.lean#L195) starts at `[2, 0, 1]`. Using the old subscript 1 would select 0. Using the new subscript 2 with the old contents would select 1. The correct result is **2** and the table becomes `[2, 0, 2]`.

1. [Copy.Prepared](../LeanC/StaticConstruction.lean#L219) requires a writable declaration, an inhabited input family, representable contents and a proof that the signed return selects a valid cell **after** the write. It requires source admission for the call and the enclosing read. [Insufficient work or space](../Examples/SourceObjects.lean#L208) excludes the construction. [An invalid new index](../Examples/SourceObjects.lean#L216) excludes it even with unlimited resources.
2. [Initialized.store](../LeanC/Native/StaticConstruction.lean#L163) proves what changes at the one selected cell. [Returns.afterStatement](../LeanC/Native/CallResources.lean#L50) evaluates the return in the resulting memory. [The callee proof](../LeanC/Native/StaticConstruction.lean#L372) applies these laws to any nonempty sequence of copies in a checked writable table, including aliases. It derives each intermediate state in order.
3. [The caller](../LeanC/Native/CallIndex.lean#L109) uses the existing empty-argument adapter. [The index consumer](../LeanC/Native/EffectfulIndex.lean#L129) uses the same lowering for the original and modified table. Its value premise now refers to the actual state left by the call. [Coverage](../LeanC/Native/CallIndex.lean#L146) constructs matching states for every input. [Execution](../LeanC/Native/CallIndex.lean#L167) covers every matching state. [The concrete client](../Examples/NativeArrayAfter.lean#L98) starts from the declared initializer itself.

**What generalizes.** Each operation determines a state transformation. [`SequentialProcess.seq`](../LeanC/Processes.lean#L17) composes them in order. [`CReturn.run`](../LeanC/Stmt.lean#L23) reads the final state. [`CReturn.bounds`](../LeanC/OperationSequence.lean#L166) derives the source bounds from those same operations, independently of the state type. The table instance uses [typed indices and original expressions](../LeanC/StaticSource.lean#L127). Its [admission proof](../LeanC/StaticSource.lean#L180) is required by `CFunc.withSteps`. There is no longer a measured entry on this path.

### Does each argument need a new lowering rule?

**No.** A function that changes a table can feed another call through the same [typed argument list](../LeanC/Native/Arguments.lean#L42). It does need a proof that the consumer receives the right tuple. Consider a table initially containing `[i, 0, 1]`. Each producer invocation copies cell 1 to cell 2, copies cell 0 to cell 1 and returns cell 2.

| Computation | Memory after the computation | Value passed on |
|---|---|---|
| First invocation | `[i, i, 0]` | U8 value 0 |
| Second invocation | `[i, i, i]` | U16 value `i` |
| Checked addition | The three cells still contain `i` | Signed I32 value `i` |

For `i = 2`, evaluating both operands from the initial table would give zero. An argument proof about each call in isolation would miss that error. The [source result](../Examples/SourceCall.lean#L363) holds for every `i : Fin 3`. [The Clight result](../Examples/NativeArrayAfter.lean#L165) starts directly from the declared initializer for input 2.

| Obligation | Which file discharges it | Why this work is needed |
|---|---|---|
| Specify the consumer on the actual inputs | [`Producer`](../LeanC/StaticConstruction.lean#L366) pairs a typed slot with its existing returning sequence. A function from parameter positions to those entries determines the [converted tuple](../LeanC/StaticConstruction.lean#L376) and [final contents](../LeanC/StaticConstruction.lean#L383). [`Applied`](../LeanC/StaticConstruction.lean#L456) requires a checked consumer for exactly that tuple, unique slots and source admission. | The caller chooses the order once. A proof about a different tuple could allow a wrong answer. The [budget theorem](../LeanC/StaticConstruction.lean#L510) needs no Clight syntax. |
| Order the calls and conversions | [CallIndex](../LeanC/Native/CallIndex.lean#L206) builds an `Arguments` list from [one invocation rule](../LeanC/Native/CallIndex.lean#L85). [The assignment](../LeanC/Native/CallIndex.lean#L375) delegates to [scalarCall](../LeanC/Native/IntegerCall.lean#L465). | This instantiates the common lowering. It introduces no second implementation of argument sequencing, dispatch or frame allocation. |
| Ensure that lowering used the admitted arguments | [`argument_terms`](../LeanC/Native/CallIndex.lean#L218) equates the operands recovered from the target certificates with [the original expressions](../LeanC/StaticConstruction.lean#L394). [`argument_types`](../LeanC/Native/CallIndex.lean#L231) equates their Clight types with the declared parameter types. | An agreement proof prevents a translation from substituting other arguments of the same types. The client supplies neither a second expression list nor this proof. |
| Connect the two semantics | [argument_results](../LeanC/Native/CallIndex.lean#L259) identifies every converted result, witnesses the stores and preserves earlier temporaries. [argument_entry](../LeanC/Native/CallIndex.lean#L286) establishes each next precondition. | These are inductions about the execution of the one generated list. They emit no syntax. |
| Rule out vacuity and wrong linkage | [`names`](../LeanC/Native/CallIndex.lean#L349) proves the slot mapping. [`functions`](../LeanC/Native/CallIndex.lean#L407) installs each definition once. [`noDuplicates`](../LeanC/Native/CallIndex.lean#L419) and [`initialized`](../LeanC/Native/CallIndex.lean#L438) justify the image. [`delivers`](../LeanC/Native/CallIndex.lean#L536) supplies matching states for every input and execution of the delivered assignment from all such states. | A unique lookup alone cannot establish an executable precondition. The proof includes each write, final table, result, surviving slots, empty trace and target bounds. |

**Different bodies use the same rule.** Replace the second call with a function that only copies cell 1 to cell 2 and returns that cell. [The example](../Examples/SourceCall.lean#L466) declares the two producers in slots 2 and 0, with the consumer in slot 1. [The consumer](../Examples/SourceCall.lean#L473) uses [`atInputs`](../LeanC/Clight/Integer.lean#L320) to specialize the original checked addition to the values produced in that order. This reuses the original expression and its proof. On every valid U16 table `[x, y, z]` the [source proof](../Examples/SourceCall.lean#L487) supplies `y` converted to U8 and `x` converted to U16. The [delivered statement](../Examples/NativeArrayAfter.lean#L197) returns their signed sum and leaves `[x, x, x]`. For [three cells holding 300](../Examples/SourceCall.lean#L482), the result is 344. [Two bodies claiming the same slot](../Examples/SourceCall.lean#L554) are rejected before lowering, even with identical prototypes.

The rule covers a finite family of nullary copy sequences on one writable static table, any finite list of fixed-width integer parameters and a pure checked scalar consumer. The [assignment theorem](../LeanC/Native/CallIndex.lean#L513) accepts any matching linkage. The [initializer theorem](../LeanC/Native/CallIndex.lean#L557) constructs the environment for this family. Linking an enclosing caller as a complete program, combining independent tables and composing heap, packed or volatile writes remain open. Target history laws require their own evidence.

### Which order does the printer preserve?

[The native argument rule](../LeanC/Native/Arguments.lean#L42) emits separate statements in the chosen order. [Both orders](../Examples/NativeArrayAfter.lean#L220) have executions from the declared initializer. The retired printer put the calls in one argument list. The [current Lean check](#reproducing-the-counterexamples) shows what changes when only the evaluation order changes.

```c
fn_1(((uint8_t)(fn_2())), ((uint16_t)(fn_0())))
```

| First call on `[2, 0, 1]` | U8 argument from slot 2 and U16 argument from slot 0 | Result and final table |
|---|---|---|
| Slot 2, then slot 0 | 0 and 2 | 2 and `[2, 2, 2]` |
| Slot 0, then slot 2 | 0 and 0 | 0 and `[2, 2, 0]` |

The sketch leaves the argument order unspecified. A printer must preserve the ordered statements and saved argument values. The example proves the two source outcomes. It makes no claim about execution by a particular C compiler.

### Do the sequence traversals duplicate lowering?

The same sequence is visited several times. Only one traversal builds its Clight function body. Follow a single `Write.copy src dst` through the files.

| Use of the operation | What the file produces | Does it emit Clight? |
|---|---|---|
| [Source meaning](../LeanC/StaticSource.lean#L129) | The indices select cells of this table. The type fixes the update to the function that copies the old source value to the destination. [`Write.assignment`](../LeanC/StaticSource.lean#L145) exposes both operands as existing LeanC expressions. | No. The raw operand pair alone would still permit an unwritable destination. |
| [Source costs](../LeanC/OperationSequence.lean#L153) and [call collection](../LeanC/Func.lean#L337) | The resource fold includes the destination, value, store and eventual return. The registry traversal collects calls and slots from those same operands. The current copy leaves contain no nested calls. | No. These computations determine which source constructions are admitted. |
| [`storeCode`](../LeanC/Native/StaticConstruction.lean#L240) and [`fn`](../LeanC/Native/StaticConstruction.lean#L248) | The leaf emits an assignment using [`indexCode`](../LeanC/Native/StaticCertificate.lean#L66) twice. The fold sequences the assignments and appends the return. | Yes. The two indices are the two operands of one assignment. |
| [`written`](../LeanC/Native/StaticConstruction.lean#L255), [`perform`](../LeanC/Native/StaticConstruction.lean#L287) and [`correct`](../LeanC/Native/StaticConstruction.lean#L442) | A relation on successive memories, an induction proving execution of that fold and a theorem about all starts of the linked program. | No. These refer to the same code. Dropping the intermediate memory would lose the reason the next copy sees the previous write. |
| [Invocation](../LeanC/Native/CallIndex.lean#L109) and [the caller’s load](../LeanC/Native/EffectfulIndex.lean#L71) | The caller uses the existing function definition, the [empty argument rule](../LeanC/Native/CertifiedCall.lean#L47) and a load at the returned index. | Yes, for the caller. The function body is shared with the standalone program. |

For [two dependent writes](../Examples/SourceObjects.lean#L227), cell 0 is copied into cell 1 and then cell 1 into cell 2. The second write must read the new middle cell. The same construction supplies the subscript of a caller and the entry point of a [registered program](../Examples/SourceObjects.lean#L254). The [entry theorem](../Examples/NativeArrayAfter.lean#L126) proves that every initial state for the declared table yields three copies of 2, exit value 2, an empty trace and a bound of eight Clight transitions. The [source budget theorem](../LeanC/StaticConstruction.lean#L322) covers any number of these writes. The two-write body costs 14 units and using its call as a subscript costs 17.

**What still specializes.** The registry accepts one effectful family so far. Its leaves are same-table copies and the final observation is a cell cast to I32. [`deliverSteps`](../LeanC/Native/StaticConstruction.lean#L489) requires exactly this one registered function and the corresponding pool entry. The source sequence and resource fold are generic. The Clight proof still performs induction over table writes. Adding a different operation requires proving its state change, accounting for its costs and extending the execution proof. General statements, interactions between objects and linking several registry entries remain open.

### Do the resource traversals duplicate lowering?

No. There is a narrower duplication in **calculating bounds**. [`exprTimeFn`](../LeanC/CostSpec.lean#L340) and [`exprMemFn`](../LeanC/CostSpec.lean#L359) recurse on the source. So does [`resource`](../LeanC/ExprResource.lean#L44) with different charges. [`standard`](../LeanC/ExprResource.lean#L109) proves pointwise equality for every expression and input size. That theorem gives a precise condition for consolidating the calculations.

[`usage_fits`](../LeanC/ExprUsage.lean#L119) has a different job. It bounds work and cells together on each modeled path. For a conditional, a bound on the larger arm alone does not tell us which paths are allowed. [`paths_fits`](../LeanC/ExprUsage.lean#L333) handles additional models by applying the existing traversal to sets of possible charges. Any simplification must preserve the connection between the chosen path and its charges. None of these results establishes the value of the expression or emits a Clight statement.

### Can a source resource requirement be dropped?

For an operation with a fixed context, [`ResourceProof.limiting_iff`](../LeanC/ExprUsage.lean#L383) gives the precise answer. Adding a limit through [`ScopedDraft.limiting`](../LeanC/Context.lean#L197) requires **both** the previous proof and proof that the same operation meets the new limit. The [path proof](../LeanC/ExprUsage.lean#L391), [sequence proof](../LeanC/OperationSequence.lean#L57) and [return proof](../LeanC/Func.lean#L160) cover the paths admitted by the source model. [`denied`](../LeanC/Native/Coverage.lean#L30) rules out a certificate for a refused operation even if someone changes the target estimates or asks for a trivial postcondition.

The [two-sample computation](../Examples/SourceCall.lean#L574) needs 31 units of work, two cells, six events and three dispatches under the chosen models. [A cap of five events](../Examples/NativeArguments.lean#L55) rules out certification. A second risk is an understated callee price. [`CFunc.Accounted`](../LeanC/Func.lean#L866) compares prices with the executable body in each selected model. [The table producer priced at zero](../Examples/SourceCall.lean#L445) fails even when the outer cap can be arbitrarily large. [`Applied.prices`](../LeanC/StaticConstruction.lean#L569) derives the model’s price for each registered slot from the body. The [call-free proof](../LeanC/Func.lean#L60) justifies reusing the model for the consumer. The lookup is local to this application. A registry with unrelated scopes would need to distinguish slots across scopes.

[The mixed example](../Examples/SourceCall.lean#L547) asks for a limit of nine stores, returns and dispatches in total. Lean reduces the charge for each selected body. The author supplies no list of operation counts. The [threshold proof](../Examples/SourceCall.lean#L535) separately shows that any smaller cap fails.

**Does a new resource cause a second translation?** [`Applied.same_code`](../LeanC/Native/CallIndex.lean#L593) proves equality of the delivered Clight statement and linked program for any two admitting contexts and supported history rules, with the same typed producers, order, inputs, consumer and size measure. [The induction](../LeanC/Native/CallIndex.lean#L575) compares the actual registers and statement sequences. Both [the repeated case](../Examples/NativeArrayAfter.lean#L159) and [the mixed case](../Examples/NativeArrayAfter.lean#L191) simply apply the theorem. A resource can prevent admission. The theorem requires both admissions and gives no way to substitute a weaker one.

The [resource interface](complexity_extensibility.md#requesting-an-additional-source-bound) uses the existing [cast evidence](../LeanC/Ops.lean#L176) and [call site](../LeanC/Context.lean#L128). These declarations moved to modules that the context can use without importing the expression or function definitions. A resource author supplies prices and composition laws once. The law bounds model paths. A claim about actual observations still needs a proof connecting them to the model. External leaves assume their contracts. Bare calls and unrestricted program registries still lack a general proof that the implementation behind every slot honors those contracts.

## Where the files accumulate

| Area | Evidence from the files | Assessment |
|---|---|---|
| Source expressions | The [small I32 tree](../LeanC/Clight.lean), [byte and I32 scalars](../LeanC/Clight/Scalar.lean), [general integers](../LeanC/Clight/Integer.lean), [mixed scalars](../LeanC/Clight/ScalarExpr.lean) and [control](../LeanC/Control.lean) have overlapping languages and judgments. | Compare how each maps back to the original `CExpr`. Keep value and conversion laws. Requiring a client to construct or validate the same tree twice is a candidate for removal. |
| Calls in operands | There are separate source and target files for a call in an index, offset, store, packed write, pair and two-call store. | The target shares the sequencing rule. Source contracts still specialize how memory changes and how multiple uses of one slot agree. A general source rule must preserve those obligations. |
| Resource calculations | [CostSpec](../LeanC/CostSpec.lean) and [ExprResource](../LeanC/ExprResource.lean) compute charges. `CExpr.standard` proves agreement on the standard projections. [ExprUsage](../LeanC/ExprUsage.lean) describes possible usages and proves bounds. | The usage relation gives the bound something to quantify over. The two implementations of standard charges merit consolidation if their agreement and clients can be preserved. |
| Context extensions | [`ScopedDraft.admits`](../LeanC/ExprResource.lean#L213) requires work, cells and all [additional source bounds](#can-a-source-resource-requirement-be-dropped). [Target rules](../LeanC/Native/ResourceStore.lean) handle properties of execution histories. | Reuse source admission in each new public constructor. A general linker must still validate prices across registry entries. |
| Storage and layout | [Source layout](../LeanC/FieldLayout.lean) computes coordinates. [Target layout](../LeanC/Native/FieldLayout.lean) proves agreement. [HeapCoverage](../LeanC/Native/HeapCoverage.lean) constructs matching memories. | Two representations are justified when a theorem connects a source declaration with actual target semantics. Preserve that theorem and the input witnesses. |
| Earlier verification routes | The [Rocq review](rocq_lessons.md) preserves the proof scope. The [retired C99 example](scoped_allocation.md) used its own semantics. | Prove the actual Clight contract and the C front-end connection separately. |

## Review order

These are recommendations for the next design review. The local subtype used by the increment example leaves the public expression design open. The signed and small scalar certificate functions now require stronger arguments.

| Priority | Files marked Gap | Why these belong together |
|---|---|---|
| Follow the stored proof to observable behavior | [Expr](../LeanC/Expr.lean), [Func](../LeanC/Func.lean) and [Program](../LeanC/Program.lean) | Raw syntax is still public. The supported bodies carry evidence. General entry and call contracts must connect their individual domains and results across slots. The printer has no general correctness theorem. |
| Correct the foundational sketches before building on them | [Processes](../LeanC/Processes.lean) and [Stmt](../LeanC/Stmt.lean) | The declaration and branching sketches still allow trivial statements or unproved claims. The sequence and return constructors have separate typed evidence. They illustrate the same design risk. They are not all required to reproduce the division example. |

### Proposed sequence

1. **Preserve the construction guarantee when adding executable families.** Keep [the rejected division](../Examples/AllocationOperands.lean#L240), [the admitted short circuit](../Examples/AllocationOperands.lean#L276) and [the input-dependent guard](../Examples/NativeControl.lean#L19) as proof obligations. Connect the stored domain to actual arguments and the required result to actual returns. Include every required extension in source admission. Require the same strength of evidence when extending the registered sequence family to further effects and linked calls.
2. **Use the increment as an acceptance criterion.** The [source example](../Examples/SourceComplexity.lean#L165) now combines operand proofs once and checks resources before lowering. Extend this property to every admitted expression. Check that a client can give the input contract and the required mathematical facts without restating an expression or recounting its charges. Test the design against the same expression in a stricter context.
3. **Generalize composition where the cases proliferate.** Start from [Argument](../LeanC/Native/Argument.lean), [Arguments](../LeanC/Native/Arguments.lean), [CertifiedBinary](../LeanC/Native/CertifiedBinary.lean), [source sequences](../LeanC/OperationSequence.lean) and [target sequences](../LeanC/Native/OperationSequence.lean). The 15 **Case** files are a review list. For each, prove the general rule recovers its domain, evaluation order, conversions, memory and trace behavior, freshness, callee identity and costs. Use the changing table above as a regression case for the general rule. No specialization should disappear merely because a general rule has a similar name.
4. **Keep implementation proofs behind the source contract.** Reuse [Coverage](../LeanC/Native/Coverage.lean#L73) for entry-state existence. Review the actual origin and postcondition chosen for [Certified](../LeanC/Native/CertifiedExpression.lean#L34). A generic parameter of type `Prop` can be instantiated with a weak claim. Separate a program-specific mathematical result, such as a sorting permutation theorem, from the library’s obligation to implement the verified algorithm.
5. **Clean up after checking dependencies.** The [removal record](removal_review.md) covers the prototypes, compatibility imports, weak markers and duplicate logs. Move source-only definitions out of misleading directories when changing module boundaries. Check the [historical coverage gaps](rocq_lessons.md) against any replacement theorem.

## Import findings

The counts below use local Lean imports, followed transitively. A dependency means that a module is loaded. It gives no evidence that a particular theorem is used or that the module cannot be simplified.

- **238 LeanC files.** [LeanC.Native](../LeanC/Native.lean) reaches every module under [its directory](#why-are-there-162-files-in-leancnative). Every library file has at least one local importer. No library file imports an example.
- **12 source examples.** None transitively imports CompCert4Lean. They do use source definitions under `LeanC/Clight/`. The source [FieldLayout](../LeanC/FieldLayout.lean) imports [Native/FieldPath](../LeanC/Native/FieldPath.lean), which imports [Native/CompositeOrder](../LeanC/Native/CompositeOrder.lean). Both are target-independent. Deleting these directories by name would remove source semantics.
- **31 native examples.** All transitively import CompCert4Lean. [NativeAllowed](../Examples/NativeAllowed.lean) alone reaches 36 example modules including itself. Many example proofs share fixtures through long import chains. Split out genuinely shared fixtures before inferring that every imported example is needed by the algorithm.
- **No embedded Rocq inputs remain.** [Lake](../lakefile.toml) builds the Lean library, examples and tests. The [layout tests](../Tests/TestLiteralsExpr.lean) check two fixed Lean fixtures against declarations derived from the source terms. The [probe](../Clight/CompCert4LeanProbe.lean) is Lean code.

### What was checked

The full Lake build and test executable passed after [removing the ten reviewed modules](removal_review.md). The [Lean probe](../Clight/CompCert4LeanProbe.lean) ran 2,901 `#print axioms` checks, including the three new results on promotion and narrowing. Forty-seven reported no axioms. The rest used subsets of `propext`, `Classical.choice` and `Quot.sound`.

This establishes the reported dependencies of the selected declarations. It cannot detect a missing premise in the specification, a missing constructor case outside the admitted family or a printer that bypasses the certified lowering. For each affected family, inspect the type of its admission proof, the statement it delivers, the existence of matching inputs and what the execution theorem requires of every result. The [counterexamples](#reproducing-the-counterexamples) illustrate how to challenge those claims in Lean.

## File inventory

Each row gives a file’s primary role, a representative declaration where applicable, and the contribution or gap to inspect. Links on declarations point to the audited source lines. Several files have more than one responsibility. The counts group files by their main responsibility. They say nothing about how many properties have been proved or how many files could be removed.

| Role | Files | How to interpret it |
|---|---:|---|
| Type | 9 | A declaration, index or classification needed to state a property. Inspect what values can inhabit it. |
| Witness | 18 | Construction carries substantive evidence for a particular invariant. Other obligations can remain. |
| Law | 30 | A reusable definition or theorem used to derive evidence for a family. |
| Check | 8 | Source evidence is attached or required in a separate step. Inspect what raw object already exists and who supplies the derivation. |
| Gap | 5 | A weaker interface can be mistaken for the intended guarantee. Restrict the claim or strengthen its premises. |
| Case | 15 | A specialization worth comparing with a common composition rule. Preserve any extra premises and conclusions. |
| Target | 151 | A Clight representation, semantics or preservation result for the library. Reuse without requiring new client proofs. |
| Client | 46 | An example of using the rules. Check whether it illustrates a consequence or still constructs evidence the library should derive. |
| Legacy | 7 | Earlier design, proof or export route. Check consumers and theorem coverage before retirement. |
| Support | 15 | Build, test or tooling. These can be necessary without proving the source contract. |
| Guide | 13 | Requirements, status or navigation. Confirm implementation claims against the linked code. |

### Jump to a file group

- **LeanC** · [Declarations and context](#declarations-and-context) · [Source semantics and resource obligations](#source-semantics-and-resource-obligations) · [Source storage and effects](#source-storage-and-effects) · [Calls and combinations that deserve review](#calls-and-combinations-that-deserve-review) · [Programs and output](#programs-and-output) · [Complexity mathematics and extensions](#complexity-mathematics-and-extensions) · [Arithmetic and object models](#arithmetic-and-object-models)
- **Clight proofs** · [Clight execution and delivery](#clight-execution-and-delivery) · [Integer and scalar lowering](#integer-and-scalar-lowering) · [Floating-point lowering](#floating-point-lowering) · [Control, operands and effects](#control-operands-and-effects) · [Calls and their specialized uses](#calls-and-their-specialized-uses)
- **Memory and events** · [Frames and aggregate layout](#frames-and-aggregate-layout) · [Field memory and packed updates](#field-memory-and-packed-updates) · [Member arrays and static data](#member-arrays-and-static-data) · [Heap correspondence, access and assignment](#heap-correspondence-access-and-assignment) · [Allocation and resize implementation](#allocation-and-resize-implementation) · [Volatile accesses](#volatile-accesses)
- **Clients** · [Source clients and resource examples](#source-clients-and-resource-examples) · [Clight clients for data and storage](#clight-clients-for-data-and-storage) · [Clight clients for effects and delivery](#clight-clients-for-effects-and-delivery) · [Tests and checks](#tests-and-checks)
- **Checks** · [Lean probe](#checks-and-interoperability) · [Historical Rocq results](rocq_lessons.md)
- **Repository** · [Project files and build](#project-files-and-build) · [Intent, plans and records](#intent-plans-and-records)

### Declarations and context

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/TypeClasses.lean](../LeanC/TypeClasses.lean) | Type | [`IsCType`](../LeanC/TypeClasses.lean#L25) · Declares integer widths and fixed-width integer types. The [integer witness](#does-the-registry-need-another-parameter-compiler) carries an equality. A bare field of type `Prop` still supplies no proof of its proposition. |
| [LeanC/Types.lean](../LeanC/Types.lean) | Type | [`CStructType`](../LeanC/Types.lean#L187) · Installs integer representations, declares qualifiers, pointers, bit-field carriers and widths, tagged aggregates and functions. Reuse these identities and member witnesses for layout and access. |
| [LeanC/Scopes.lean](../LeanC/Scopes.lean) | Type | [`CVarScope`](../LeanC/Scopes.lean#L34) · Retains class witnesses for an ordered list of types. Lookup recovers the instance at a parameter position and keeps the argument type tied to the declaration. |
| [LeanC/Context.lean](../LeanC/Context.lean) | Type | [`ScopedDraft`](../LeanC/Context.lean#L182) · Defines typed slots, call sites, resource composition, local prices and their laws. `limiting` accumulates source limits and callee obligations without changing the scope or target store. |
| [LeanC/Variables.lean](../LeanC/Variables.lean) | Witness | [`CVarRef`](../LeanC/Variables.lean#L8) · A slot carries a lookup equality for its actual type. Same position forces equal types and weakening preserves the reference. Initialization remains a separate fact. |
| [LeanC/Arrays.lean](../LeanC/Arrays.lean) | Type | [`CGlobalStaticMemoryBlock`](../LeanC/Arrays.lean#L56) · Carries static element type and length. Compare the alternate `CArrayType` and its pointer coercion before retaining two descriptions. Neither proves a live load. |
| [LeanC/Literals.lean](../LeanC/Literals.lean) | Type | [`CLiteral`](../LeanC/Literals.lean#L36) · Defines typed constants, UTF-8 storage size and byte extraction, and integer and table fit predicates. A raw literal still needs validation when used as an expression. |
| [LeanC/Ops.lean](../LeanC/Ops.lean) | Type | [`BinOpSig`](../LeanC/Ops.lean#L153) · Defines operator types, signatures, promoted results and permitted casts. A signature gives no guarantee about the values of a divisor or shift count. |
| [LeanC/Expr.lean](../LeanC/Expr.lean) | Gap | [`CExpr`](../LeanC/Expr.lean#L65) · Indexes syntax by context type and C type. Carries literal, cast, member and slot constraints. Computed indexing, dereference and calls still allow missing safety or contract evidence. |
| [LeanC/Storage.lean](../LeanC/Storage.lean) | Law | [`Storage`](../LeanC/Storage.lean#L7) · Composes peak and retained storage through sequencing and alternatives. Reuse for overlapping lifetimes. The model using it chooses the unit. |

### Source semantics and resource obligations

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Verification.lean](../LeanC/Verification.lean) | Law | [`I32EvaluatesIn`](../LeanC/Verification.lean#L37) · Defines initialized bindings and signed arithmetic evaluation. The derivation proves range, division safety and uniqueness and connects evaluated selectors and counts to heap requests. |
| [LeanC/Construction.lean](../LeanC/Construction.lean) | Check | [`CExpr.constructI32`](../LeanC/Construction.lean#L62) · Accepts a finished expression and an evaluation derivation for every input. Packages the domain and derived cost evidence in `DefinedI32`. The client can still build syntax first. |
| [LeanC/CostSpec.lean](../LeanC/CostSpec.lean) | Law | [`CostSpec`](../LeanC/CostSpec.lean#L79) · Relates size-dependent costs to growth classes and device limits. Also computes literal, expression and statement charges. Keep its agreement with the generic fold explicit. |
| [LeanC/ExprResource.lean](../LeanC/ExprResource.lean) | Law | [`resource`](../LeanC/ExprResource.lean#L44) · Folds over operands, arguments and alternatives with `CResource`. Proves the standard projections agree with CostSpec. `ScopedDraft.admits` also requires every selected source bound. |
| [LeanC/ExprUsage.lean](../LeanC/ExprUsage.lean) | Law | [`ResourceProof`](../LeanC/ExprUsage.lean#L201) · Proves upper bounds on modeled paths, including skipped operands and calls. Adding a limit preserves earlier obligations for the same read or write. Definedness is a separate premise. |
| [LeanC/CallUsage.lean](../LeanC/CallUsage.lean) | Law | [`CFunc.invoke_at_size`](../LeanC/CallUsage.lean#L101) · Proves selected work, peak reusable cells and constant growth for stored scalar expressions over finite nested calls. The activation rule accounts for both integer and mixed parameter cells. The guard determines which costs occur. The uniform bound covers all paths. |
| [LeanC/OperationSequence.lean](../LeanC/OperationSequence.lean) | Law | [`SequenceProof`](../LeanC/OperationSequence.lean#L20) · Requires the combined charges of two operations to fit every selected bound. `time`, `cells` and `charges` expose the computed costs without restating the syntax. `CReturn.bounds` covers sequences ending in a return. |
| [LeanC/ScalarConstruction.lean](../LeanC/ScalarConstruction.lean) | Check | [`Prepared`](../LeanC/ScalarConstruction.lean#L220) · Proves constant work and scratch properties of pure scalar terms including parameter reads, and restricts environments to scope. A second preparation step attaches domain and context to an already checked value. |
| [LeanC/Control.lean](../LeanC/Control.lean) | Witness | [`Control`](../LeanC/Control.lean#L14) · Indexes control terms by the original expression. Characterizes evaluation by the selected premises and proves uniqueness of the result and test count. |
| [LeanC/ControlUsage.lean](../LeanC/ControlUsage.lean) | Law | [`pathCost`](../LeanC/ControlUsage.lean#L22) · Proves that the guard fixes the charged branch. Sequences exact charges and bounds the selected path by the complete source expression. |
| [LeanC/ControlConstruction.lean](../LeanC/ControlConstruction.lean) | Witness | [`Computes`](../LeanC/ControlConstruction.lean#L112) · Combines operand proofs on the domains selected by guards. Infers value and test count. Shares the selected-arm cost proofs with floating results and pointers. |
| [LeanC/FloatControl.lean](../LeanC/FloatControl.lean) | Witness | [`Computes`](../LeanC/FloatControl.lean#L166) · Combines guarded floating results using integer tests or floating classification. Proves uniqueness of observations and path charges. Preparation retains the domain and bounds. |
| [LeanC/BinaryInteger.lean](../LeanC/BinaryInteger.lean) | Law | [`Apply`](../LeanC/BinaryInteger.lean#L28) · Relates typed binary operations to source terms and their charges. Proves widening both signed I32 operands preserves the exact sum and accounts for both conversions. |

### Source storage and effects

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Allocation.lean](../LeanC/Allocation.lean) | Witness | [`CDynamicMemoryBlock`](../LeanC/Allocation.lean#L50) · Indexes handles by heap and request. Preparation checks layout and byte bounds. Evaluated requests carry the computation and post-evaluation heap into allocation or resize. |
| [LeanC/AllocationUsage.lean](../LeanC/AllocationUsage.lean) | Law | [`resizePaths`](../LeanC/AllocationUsage.lean#L102) · Bounds allocation alternatives, copying work and peak storage during resize. Includes the interval with both objects live and distinguishes work independent of size from linear copying. |
| [LeanC/AllocationConstruction.lean](../LeanC/AllocationConstruction.lean) | Check | [`PreparedResize`](../LeanC/AllocationConstruction.lean#L59) · Couples evaluated counts, fresh allocation, resizing and release to limits and realizable inputs. The scalar family specializes the more general request mechanism. |
| [LeanC/HeapSource.lean](../LeanC/HeapSource.lean) | Witness | [`ValidContents`](../LeanC/HeapSource.lean#L62) · Models scalar heap contents, valid initialized values, reads, writes and retained prefixes. Makes claims about known cells explicit instead of assuming arbitrary memory is initialized. |
| [LeanC/HeapAccounting.lean](../LeanC/HeapAccounting.lean) | Law | [`liveSize`](../LeanC/HeapAccounting.lean#L18) · Proves live sizes and content validity across heap changes. Use its conditions to justify the source population of heaps accepted for lowering. |
| [LeanC/ObjectConstruction.lean](../LeanC/ObjectConstruction.lean) | Check | [`Prepared`](../LeanC/ObjectConstruction.lean#L40) · Derives local storage from frame declarations and characterizes the selected address and slot. Checks the frame and source requirement together. |
| [LeanC/FieldLayout.lean](../LeanC/FieldLayout.lean) | Law | [`locate`](../LeanC/FieldLayout.lean#L82) · Computes nested aggregate tables, placement and offsets from member encodings. Local and pointer roots both start at offset zero in their object. |
| [LeanC/FieldValue.lean](../LeanC/FieldValue.lean) | Law | [`field_ranges`](../LeanC/FieldValue.lean#L86) · Establishes numeric range for plain field values and extracted bit windows. Useful for discharging representation premises of reads. |
| [LeanC/FieldConstruction.lean](../LeanC/FieldConstruction.lean) | Check | [`DeclaredPath`](../LeanC/FieldConstruction.lean#L26) · Connects declarations, layout, initial carrier, reads and packed updates. [The local view](../LeanC/FieldConstruction.lean#L120) preserves the pointer path’s selected member and coordinates. |
| [LeanC/ArrayConstruction.lean](../LeanC/ArrayConstruction.lean) | Check | [`ArrayAccess`](../LeanC/ArrayConstruction.lean#L12) · Describes an array member and which initialized element a computed subscript reads. Separates forming an index from proving the selected read. |
| [LeanC/StaticSource.lean](../LeanC/StaticSource.lean) | Law | [`resolve`](../LeanC/StaticSource.lean#L18) · Checks static declarations and typed indices. Write.copy computes the complete update and Observe.cell the signed return. Admitted requires a writable table and the source requirement. |
| [LeanC/StaticConstruction.lean](../LeanC/StaticConstruction.lean) | Check | [`PreparedRead`](../LeanC/StaticConstruction.lean#L127) · Checks static reads and table updates. Reuses the caller’s [parameter context](../LeanC/IntegerCall.lean#L7). Derives the converted arguments, memory state and per-use costs from the selected bodies, including prices for added resources. |
| [LeanC/PointerConstruction.lean](../LeanC/PointerConstruction.lean) | Check | [`Pointer`](../LeanC/PointerConstruction.lean#L11) · Indexes variables, additions and conditionals by the original expression. Checks intermediate positions and costs. `RootsAgree` states when two paths can share their selected input slots. |
| [LeanC/ScalarStore.lean](../LeanC/ScalarStore.lean) | Witness | [`PreparedScalarStore`](../LeanC/ScalarStore.lean#L84) · Uses [the common scalar encoding](../LeanC/Clight/ScalarExpr.lean#L37) for the destination representation and derives updated field or heap contents and subsequent reads. [Stored inputs](../LeanC/ScalarStore.lean#L14) retain the range proof or floating bits. |
| [LeanC/PackedStore.lean](../LeanC/PackedStore.lean) | Law | [`replace`](../LeanC/PackedStore.lean#L11) · Computes bit replacement and the next carrier. Proves which bytes a later observation must share with the store. |

### Calls and combinations that deserve review

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/IntegerCall.lean](../LeanC/IntegerCall.lean) | Witness | [`usage_exact`](../LeanC/IntegerCall.lean#L232) · Constructs checked reads for [mixed parameters](#do-mixed-parameters-duplicate-the-integer-lowering) and derives shared return obligations. Transfers the caller’s requirements into parameter scopes. Recovers the declared integer list from the original scope. Types parameter reads, derives exact activation charges and prices the invocation over its actual argument. |
| [LeanC/IntegerPair.lean](../LeanC/IntegerPair.lean) | Case | [`Compatible`](../LeanC/IntegerPair.lean#L18) · Enforces agreement on a shared callee and checks two calls under one binary operator. Reuse the identity condition when generalizing to any number of occurrences. |
| [LeanC/CallIndex.lean](../LeanC/CallIndex.lean) | Case | [`PreparedCall`](../LeanC/CallIndex.lean#L18) · Uses one unary call as the computed index of an array member. Isolate the index result and surviving initialization facts from this placement of a call. |
| [LeanC/CallOffset.lean](../LeanC/CallOffset.lean) | Case | [`CallOffset`](../LeanC/CallOffset.lean#L23) · Specializes pointer formation, reading, writing and reloading to a final call displacement. Generalization must preserve each intermediate bound. |
| [LeanC/CallStore.lean](../LeanC/CallStore.lean) | Case | [`PreparedCallStore`](../LeanC/CallStore.lean#L77) · Checks call results stored into fields or heap cells. `ThenReadAt` checks a later read. [`WriteThrough.Prepared`](../LeanC/CallStore.lean#L453) ties the invocation, input heap, stored representation and derived body price to the original arguments. [Computed addresses](#does-each-pointer-branch-contain-a-copy-of-the-call) determine the charge on each selected path. [The enclosing call](#does-the-consumer-recompile-the-writer) checks the actual input pair, every activation and the total budget. [`ThenWrite`](../LeanC/CallStore.lean#L556) derives the second input heap and checks the combined cost. [Evaluation](../LeanC/CallStore.lean#L1087) threads contents through nested writes and derives the bounds of the original tree. |
| [LeanC/DoubleCallStore.lean](../LeanC/DoubleCallStore.lean) | Case | [`StoreCall`](../LeanC/DoubleCallStore.lean#L22) · Combines a call in the address with another in the value. Keep joint admission and shared-slot compatibility when removing the two-call restriction. |
| [LeanC/PackedCall.lean](../LeanC/PackedCall.lean) | Case | [`PreparedCallUpdate`](../LeanC/PackedCall.lean#L19) · Checks the source sequence, argument value and callee identity using the carrier relation for each pair of packed accesses. [The writer](../LeanC/PackedCall.lean#L193) ties the callee’s selection to parameter zero and derives costs from both visits. `ThenRead` checks a subsequent caller read. |

### Programs and output

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Processes.lean](../LeanC/Processes.lean) | Gap | [`CStatement`](../LeanC/Processes.lean#L9) · SequentialProcess composes state transformations in order. The separate CStatement and branching sketches still accept a proposition without its proof. |
| [LeanC/Stmt.lean](../LeanC/Stmt.lean) | Gap | [`CAssign`](../LeanC/Stmt.lean#L9) · CAssign retains typed operands and CReturn observes the result of a state transformation. CDecl still has a trivial soundness claim. A raw assignment alone cannot authorize a store. |
| [LeanC/Loop.lean](../LeanC/Loop.lean) | Law | [`forNTime`](../LeanC/Loop.lean#L54) · Sums repeated work and takes peak memory for counted loops. Includes fuelled recursion and unbounded markers. The formulas alone give no semantics of an executing loop. |
| [LeanC/Func.lean](../LeanC/Func.lean) | Gap | [`CFunc`](../LeanC/Func.lean#L750) · Stores prepared expressions, returning table sequences, direct chains and computed scalar returns. [Checked scalar leaves](#can-the-same-scalar-be-lowered-two-ways) retain the existing derivation. A guard restricts the domain of each arm. Each [scalar argument](#are-the-two-argument-traversals-duplicate-lowering) can contain its own calls. `withParameters` stores the admitted mixed return. General effects and nonscalar arguments in stored computations remain open. |
| [LeanC/Modules.lean](../LeanC/Modules.lean) | Type | [`CModule`](../LeanC/Modules.lean#L16) · Collects functions and pooled data with positional lookup and maxima. The body cost theorem forwards a supplied premise. Module composition still needs linking semantics. |
| [LeanC/Program.lean](../LeanC/Program.lean) | Gap | [`ProgramMeetsSpec`](../LeanC/Program.lean#L272) · Checks definition identity, entry, costs and linkage, including skipped arms. Characterizes admission for [parameterized helpers](#does-the-registry-need-another-parameter-compiler) and stored scalar returns. Checks the typed slot, body and price of calls inside every scalar argument. General data globals and caller-visible effects remain open. |

### Complexity mathematics and extensions

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Complexity.lean](../LeanC/Complexity.lean) | Support | Collects and explains the cost and complexity submodules. Use the individual proofs to decide which class claims are available. |
| [LeanC/Complexity/BigO.lean](../LeanC/Complexity/BigO.lean) | Law | [`BigO`](../LeanC/Complexity/BigO.lean#L25) · Defines eventual domination and proves uniformization, addition, maximum and transitivity bounds for total natural costs. |
| [LeanC/Complexity/Growth.lean](../LeanC/Complexity/Growth.lean) | Law | [`g1`](../LeanC/Complexity/Growth.lean#L28) · Defines growth representatives and proves comparisons and separations for constant, logarithmic and polynomial costs. Use for genuine asymptotic obligations. |
| [LeanC/Complexity/Classes.lean](../LeanC/Complexity/Classes.lean) | Type | [`CComplexity`](../LeanC/Complexity/Classes.lean#L31) · Defines axes, marker types and relations for named classes. A label needs a cost interpretation before it establishes a bound. |
| [LeanC/Complexity/Lattice.lean](../LeanC/Complexity/Lattice.lean) | Law | [`TagLE`](../LeanC/Complexity/Lattice.lean#L69) · Encodes the closed comparison table and its derived edges. Distinguish stipulated qualitative order from proved inequalities of functions. |
| [LeanC/Complexity/Graph.lean](../LeanC/Complexity/Graph.lean) | Law | [`CComplexityGraph`](../LeanC/Complexity/Graph.lean#L23) · Studies graph membership, inclusion and insertion for the classification system. Organizes known relations without measuring a program. |
| [LeanC/Complexity/Quant.lean](../LeanC/Complexity/Quant.lean) | Law | [`HasQuantRep`](../LeanC/Complexity/Quant.lean#L111) · Orders extensible classes by Big-O of representatives. Supplies an alternative to extending the closed tag table for each new growth class. |
| [LeanC/Complexity/Bridge.lean](../LeanC/Complexity/Bridge.lean) | Law | [`costInClass`](../LeanC/Complexity/Bridge.lean#L47) · Connects `HasCost` to growth proofs. `no_divergent_cost` exposes the limit of total functions. Membership cannot by itself establish operational termination. |

### Arithmetic and object models

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Clight.lean](../LeanC/Clight.lean) | Witness | [`CheckedI32`](../LeanC/Clight.lean#L210) · Relates a signed arithmetic tree to the original `CExpr`, with reification and checked operations. `I32.Admitted` alone proves syntactic membership. [`allocationByte_evaluates`](../LeanC/Clight.lean#L276) preserves the remainder proof from the hosted experiment. |
| [LeanC/Clight/Model.lean](../LeanC/Clight/Model.lean) | Law | [`meaning`](../LeanC/Clight/Model.lean#L58) · Defines small arithmetic trees, evaluation and encoding and decoding. The direct compiler consumes the tree. Review remaining encoding clients separately. |
| [LeanC/Clight/Scalar.lean](../LeanC/Clight/Scalar.lean) | Witness | [`CheckedScalar`](../LeanC/Clight/Scalar.lean#L102) · Bundles U8 and I32 evaluation with typed promotions, narrowing and addition. [`ScalarEval.inScope`](../LeanC/Clight/Scalar.lean#L196) removes unrelated lookup entries while preserving the result. |
| [LeanC/Clight/IntegerModel.lean](../LeanC/Clight/IntegerModel.lean) | Law | [`intMeaning`](../LeanC/Clight/IntegerModel.lean#L168) · Defines fixed-width interpretation, conversions, operator domains and a word codec. Embeds the small I32/U8 language and proves result-kind preservation. |
| [LeanC/Clight/IntegerBits.lean](../LeanC/Clight/IntegerBits.lean) | Law | [`shift_range`](../LeanC/Clight/IntegerBits.lean#L25) · Proves range facts for logical results, unary operators and shifts. These justify actual result representations. |
| [LeanC/Clight/IntegerDivision.lean](../LeanC/Clight/IntegerDivision.lean) | Law | [`DivisionSafe`](../LeanC/Clight/IntegerDivision.lean#L6) · Proves signed and unsigned quotient range and the definedness criterion after conversions. Reuse in division constructors. |
| [LeanC/Clight/Integer.lean](../LeanC/Clight/Integer.lean) | Witness | [`CheckedInteger`](../LeanC/Clight/Integer.lean#L246) · Composes typed arithmetic on the original inputs or a selected subdomain. Checks division after promotion and reuses the same rule when no further casts are needed. |
| [LeanC/Clight/Float.lean](../LeanC/Clight/Float.lean) | Witness | [`FloatLiteral`](../LeanC/Clight/Float.lean#L28) · Connects a typed floating literal to its precise bits and format. Preserve the bit contract if the old character encoding disappears. |
| [LeanC/Clight/FloatExpr.lean](../LeanC/Clight/FloatExpr.lean) | Witness | [`CheckedFloat`](../LeanC/Clight/FloatExpr.lean#L149) · Carries literal or integer-to-float evaluation on an input family. This intermediate language feeds the more general scalar model. |
| [LeanC/Clight/ScalarModel.lean](../LeanC/Clight/ScalarModel.lean) | Law | [`scalarMeaningFor`](../LeanC/Clight/ScalarModel.lean#L354) · Models format changes, rounding, NaNs, arithmetic, comparison and casts. The target parameter matters. Distinguish these definitions from the bundled packet decoder. |
| [LeanC/Clight/ScalarExpr.lean](../LeanC/Clight/ScalarExpr.lean) | Witness | [`CheckedScalarExpr`](../LeanC/Clight/ScalarExpr.lean#L376) · Combines integer and floating trees and [typed parameter values](../LeanC/Clight/ScalarExpr.lean#L26) with a unique result for each input. Recovers pure evaluation for each [floating operation](../LeanC/Clight/ScalarExpr.lean#L363). Needs separate source resource preparation. |
| [LeanC/Clight/Objects.lean](../LeanC/Clight/Objects.lean) | Witness | [`ObjectFrame`](../LeanC/Clight/Objects.lean#L90) · Relates local and temporary declarations to typed slots and addressable object references. Frame encoding alone cannot prove allocation or lifetime. |
| [LeanC/Clight/Aggregates.lean](../LeanC/Clight/Aggregates.lean) | Witness | [`AggregateMemberRef`](../LeanC/Clight/Aggregates.lean#L141) · Describes plain scalar members and projections, including a route from existing struct and union members. Compare its restricted schema with CompositeDeclarations before retaining both. |
| [LeanC/Clight/CompositeDeclarations.lean](../LeanC/Clight/CompositeDeclarations.lean) | Witness | [`CompositeEncoding`](../LeanC/Clight/CompositeDeclarations.lean#L257) · Derives members, tags, dependencies and selections from existing declarations, including nested, array and packed members. [Selection evidence](../LeanC/Clight/CompositeDeclarations.lean#L323) records the starting expression. Preserve this connection through layout. |
| [LeanC/Clight/FieldReads.lean](../LeanC/Clight/FieldReads.lean) | Law | [`FieldRead`](../LeanC/Clight/FieldReads.lean#L19) · Defines the value and admissible carrier for a plain or packed read and relates field requests to member declarations. The location still needs initialization. |
| [LeanC/Clight/StaticLiterals.lean](../LeanC/Clight/StaticLiterals.lean) | Witness | [`CheckedStaticLiteral`](../LeanC/Clight/StaticLiterals.lean#L135) · Packages literal storage, terminators, extents and indexed values. Keep payload and range evidence independent of symbol allocation. |

### Clight execution and delivery

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native.lean](../LeanC/Native.lean) | Support | Imports the native Clight proof families. Reachability through this module indicates inclusion in the library, with no promise of a single constructor covering them all. |
| [LeanC/Native/Resources.lean](../LeanC/Native/Resources.lean) | Target | [`Total`](../LeanC/Native/Resources.lean#L24) · Defines execution histories, progress over all steps and budgets for transitions and accessible bytes. Gives sequencing and weakening laws for actual Clight runs. |
| [LeanC/Native/Steps.lean](../LeanC/Native/Steps.lean) | Target | [`Silent`](../LeanC/Native/Steps.lean#L23) · Relates silent paths, memory observations and truth testing to exact steps. Used to prove which branch executes. |
| [LeanC/Native/ResourceLaw.lean](../LeanC/Native/ResourceLaw.lean) | Target | [`Law`](../LeanC/Native/ResourceLaw.lean#L18) · Interprets resource bounds on target histories and gives laws for composition. Instantiates transitions and storage. These are additional target measurements. |
| [LeanC/Native/ResourceStore.lean](../LeanC/Native/ResourceStore.lean) | Target | [`Rules`](../LeanC/Native/ResourceStore.lean#L16) · Lifts individual laws to a typed store, including extension and the standard pair. Provides reusable composition for context-selected observations. |
| [LeanC/Native/ExpressionResources.lean](../LeanC/Native/ExpressionResources.lean) | Target | [`Pure`](../LeanC/Native/ExpressionResources.lean#L22) · Turns pure evaluation and control execution into silent histories with state and resource guarantees. Distinguish a target step from source work. |
| [LeanC/Native/OperandResources.lean](../LeanC/Native/OperandResources.lean) | Target | [`Executes.binary`](../LeanC/Native/OperandResources.lean#L181) · Combines histories for sequential operand evaluation and the consuming operation. Reuses the intermediate state and accounts for the combined target storage. |
| [LeanC/Native/OperandUse.lean](../LeanC/Native/OperandUse.lean) | Target | [`Arguments.thenUse`](../LeanC/Native/OperandUse.lean#L24) · Applies ordered operand execution to a consumer, including intermediate memory, concatenated traces and additional limits. The singleton adapter also checks conversion. |
| [LeanC/Native/StoreResources.lean](../LeanC/Native/StoreResources.lean) | Target | [`Executes.guardedStore`](../LeanC/Native/StoreResources.lean#L102) · Proves the cost and unchanged permission footprint of writes after tests. Memory contents may change even when storage usage does not. |
| [LeanC/Native/EventResources.lean](../LeanC/Native/EventResources.lean) | Target | [`Executes.event`](../LeanC/Native/EventResources.lean#L45) · Accounts for an observable step with its trace and resource bound. Keeps eventful behavior distinct from silent evaluation. |
| [LeanC/Native/CertifiedExpression.lean](../LeanC/Native/CertifiedExpression.lean) | Target | [`Certified`](../LeanC/Native/CertifiedExpression.lean#L34) · Links statements to source costs, origin and execution for all matching entries. `scalarAssignment` supplies the same typed statement for standalone and registered bodies. Require coverage of the entry conditions. |
| [LeanC/Native/CertifiedLimits.lean](../LeanC/Native/CertifiedLimits.lean) | Target | [`deliverBy`](../LeanC/Native/CertifiedLimits.lean#L167) · Delivers the exact statement with the source proof, a nonempty input type, state coverage, the original contract and resource guarantees. A requested target limit must hold over the same histories. |
| [LeanC/Native/CertifiedComplexity.lean](../LeanC/Native/CertifiedComplexity.lean) | Target | [`lowering_complexity`](../LeanC/Native/CertifiedComplexity.lean#L75) · Transfers growth bounds to observed executions and storage through resource laws. This theorem concerns the lowering model. Source complexity belongs to LeanC. |
| [LeanC/Native/Coverage.lean](../LeanC/Native/Coverage.lean) | Target | [`Covered`](../LeanC/Native/Coverage.lean#L73) · Constructs matching states and proves delivery for each supported expression. The chosen value can feed a return or assignment. The assignment certificate exposes its source behavior, costs and actual execution. |
| [LeanC/Native/OperationSequence.lean](../LeanC/Native/OperationSequence.lean) | Target | [`sequence`](../LeanC/Native/OperationSequence.lean#L35) · Builds one sequence with matching intermediate state, traces, coverage and source charges. `withEntry` and its specialization `withLinks` strengthen entry assumptions without changing code. Coverage must hold for the new entry. |
| [LeanC/Native/Main.lean](../LeanC/Native/Main.lean) | Target | [`Total.all_returns`](../LeanC/Native/Main.lean#L134) · Proves entry for a parameterless function with the given return type, return through a continuation, prefix progress and stopping at program exit. |

### Integer and scalar lowering

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/Arithmetic.lean](../LeanC/Native/Arithmetic.lean) | Target | [`binary_correct`](../LeanC/Native/Arithmetic.lean#L141) · Relates signed integer representation and checked arithmetic to CompCert operators, including division and the small scalar casts. |
| [LeanC/Native/Scalar.lean](../LeanC/Native/Scalar.lean) | Target | [`lower_correct`](../LeanC/Native/Scalar.lean#L170) · Defines the shared integer cast and unary builders, uses the common binary operation and proves exact evaluation for the small I32/U8 language in matching environments. |
| [LeanC/Native/Certificate.lean](../LeanC/Native/Certificate.lean) | Target | [`certifyI32`](../LeanC/Native/Certificate.lean#L60) · Requires the full source contract. [`certifyScalar`](../LeanC/Native/Certificate.lean#L88) requires an inhabited domain and the exact resource proof. The control leaf lemma consumes the run of a selected operand. |
| [LeanC/Native/Construction.lean](../LeanC/Native/Construction.lean) | Target | [`i32_certifiable_iff`](../LeanC/Native/Construction.lean#L72) · Characterizes signed certification in source terms. Reuses the control assignment and proves that the signed and small scalar families have matching states and silent execution. |
| [LeanC/Native/IntegerValues.lean](../LeanC/Native/IntegerValues.lean) | Target | [`int_cast`](../LeanC/Native/IntegerValues.lean#L178) · Relates all fixed widths and signednesses to register values, extension, conversion and common representation. |
| [LeanC/Native/IntegerArithmetic.lean](../LeanC/Native/IntegerArithmetic.lean) | Target | [`ring_correct`](../LeanC/Native/IntegerArithmetic.lean#L57) · Proves addition, subtraction and multiplication at the promoted machine representation, using source overflow conditions. |
| [LeanC/Native/IntegerDivision.lean](../LeanC/Native/IntegerDivision.lean) | Target | [`division_correct`](../LeanC/Native/IntegerDivision.lean#L95) · Establishes signed and unsigned quotient and remainder behavior under the source division safety conditions. |
| [LeanC/Native/IntegerBits.lean](../LeanC/Native/IntegerBits.lean) | Target | [`unary_int_correct`](../LeanC/Native/IntegerBits.lean#L76) · Proves bitwise and unary operations for word and long representations, including logical tests. |
| [LeanC/Native/IntegerComparison.lean](../LeanC/Native/IntegerComparison.lean) | Target | [`comparison_correct`](../LeanC/Native/IntegerComparison.lean#L95) · Relates ordered and equality comparisons at common integer types to the signed integer truth value. |
| [LeanC/Native/IntegerShift.lean](../LeanC/Native/IntegerShift.lean) | Target | [`shift_correct`](../LeanC/Native/IntegerShift.lean#L70) · Proves count conversion and left and right shifts, including differing operand widths. Requires valid count and source shift premises. |
| [LeanC/Native/Integer.lean](../LeanC/Native/Integer.lean) | Target | [`integer_lowering`](../LeanC/Native/Integer.lean#L93) · Proves the shared compiler’s type and result from indexed integer evaluation. A larger operation can use this operand lemma under its own resource proof. |
| [LeanC/Native/BinaryInteger.lean](../LeanC/Native/BinaryInteger.lean) | Target | [`correct`](../LeanC/Native/BinaryInteger.lean#L28) · Provides the common Clight node and operator semantics for pure trees, binary assignments and stored integer returns. The enclosing proof supplies exact operands and their types. |
| [LeanC/Native/ScalarExpr.lean](../LeanC/Native/ScalarExpr.lean) | Target | [`certifyScalarExpr`](../LeanC/Native/ScalarExpr.lean#L198) · Compiles mixed scalars over temporary and frame slots. Supplies the common local variable and pointer dereference builders. Proves agreement whenever the two slot conventions agree on every typed reference. Integer and floating clients share this compiler. [Binary floating nodes](../LeanC/Native/ScalarExpr.lean#L22) and their value proofs also serve stored calls. |
| [LeanC/Native/ScalarDomain.lean](../LeanC/Native/ScalarDomain.lean) | Target | [`scalar_domain_exact`](../LeanC/Native/ScalarDomain.lean#L115) · Proves the reverse connection between successful scalar evaluation and the source domain given ready leaves. Useful for ruling out a mismatch of domains. |
| [LeanC/Native/ScalarConstruction.lean](../LeanC/Native/ScalarConstruction.lean) | Target | [`implements`](../LeanC/Native/ScalarConstruction.lean#L84) · Turns prepared scalars into fixed code with proofs for every input. Supplies assignments without client reasoning about individual target operators. |
| [LeanC/Native/ScalarStorage.lean](../LeanC/Native/ScalarStorage.lean) | Target | [`scalar_stored`](../LeanC/Native/ScalarStorage.lean#L14) · Relates scalar observations to values stored, loaded and converted by CompCert. Shared by storage proofs for multiple destination forms. |

### Floating-point lowering

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/FloatDecode.lean](../LeanC/Native/FloatDecode.lean) | Target | [`decoded_class`](../LeanC/Native/FloatDecode.lean#L105) · Matches the model’s classification of input bits with the port’s Flocq decoder. Establishes the starting value for bit-exact proofs. |
| [LeanC/Native/FloatEncode.lean](../LeanC/Native/FloatEncode.lean) | Target | [`normalized_bits`](../LeanC/Native/FloatEncode.lean#L56) · Proves the bits obtained from packing valid values, linking a mathematical class back to the register representation. |
| [LeanC/Native/FloatLiteral.lean](../LeanC/Native/FloatLiteral.lean) | Target | [`float_literal_coverage`](../LeanC/Native/FloatLiteral.lean#L55) · Proves exact type and bit observations for every Clight floating constant, including special encodings. The prepared scalar certificate uses the same constants. |
| [LeanC/Native/FloatResidual.lean](../LeanC/Native/FloatResidual.lean) | Target | [`residual_round`](../LeanC/Native/FloatResidual.lean#L90) · Relates discarded bits and remainders to the rounding decision. Shared arithmetic reasoning which clients should never repeat. |
| [LeanC/Native/FloatRound.lean](../LeanC/Native/FloatRound.lean) | Target | [`normalize_eq`](../LeanC/Native/FloatRound.lean#L355) · Proves agreement between the model and Flocq normalization and rounding, including classification of discarded precision. |
| [LeanC/Native/FloatIntegerRound.lean](../LeanC/Native/FloatIntegerRound.lean) | Target | [`integer_round`](../LeanC/Native/FloatIntegerRound.lean#L318) · Proves the rounding needed when converting integers to a given floating precision, including negative inputs. |
| [LeanC/Native/FloatFromInteger.lean](../LeanC/Native/FloatFromInteger.lean) | Target | [`float_exact`](../LeanC/Native/FloatFromInteger.lean#L112) · Lowers the literal and integer-conversion fragment with exact results. Reuses checked integer evaluation and the rounding correspondence. |
| [LeanC/Native/FloatNaN.lean](../LeanC/Native/FloatNaN.lean) | Target | [`narrow_nan`](../LeanC/Native/FloatNaN.lean#L121) · Proves payload and quiet-bit behavior when changing NaN formats. Keep the target-specific assumptions visible. |
| [LeanC/Native/FloatBinaryNaN.lean](../LeanC/Native/FloatBinaryNaN.lean) | Target | [`binary_nan`](../LeanC/Native/FloatBinaryNaN.lean#L56) · Proves which NaN wins in binary operations on the selected target. A different architecture needs its own selection argument. |
| [LeanC/Native/FloatUnpack.lean](../LeanC/Native/FloatUnpack.lean) | Target | [`unpack_model`](../LeanC/Native/FloatUnpack.lean#L101) · Extracts the mathematical operands, including signs and finite significands, from target values for arithmetic. |
| [LeanC/Native/FloatModelRound.lean](../LeanC/Native/FloatModelRound.lean) | Target | [`normalize_sum`](../LeanC/Native/FloatModelRound.lean#L141) · Relates model shifts and quotients to normalized rounded results. Supplies the intermediate arithmetic equalities used by the operation proofs. |
| [LeanC/Native/FloatPack.lean](../LeanC/Native/FloatPack.lean) | Target | [`pack_model`](../LeanC/Native/FloatPack.lean#L101) · Connects calculated model components and final target bits after arithmetic. Distinct from decoding the inputs. |
| [LeanC/Native/FloatOperations.lean](../LeanC/Native/FloatOperations.lean) | Target | [`div_model`](../LeanC/Native/FloatOperations.lean#L85) · Proves the arithmetic model for addition, subtraction, multiplication and division using the packing and rounding facts. |
| [LeanC/Native/FloatArithmetic.lean](../LeanC/Native/FloatArithmetic.lean) | Target | [`float_division`](../LeanC/Native/FloatArithmetic.lean#L113) · Lifts arithmetic and division correspondence to Clight operator evaluation and represented results. |
| [LeanC/Native/FloatUnary.lean](../LeanC/Native/FloatUnary.lean) | Target | [`FloatRep`](../LeanC/Native/FloatUnary.lean#L136) · Relates register bits and observations and proves negation, zero tests and logical negation. Supplies typed code evidence for further operations. |
| [LeanC/Native/FloatComparison.lean](../LeanC/Native/FloatComparison.lean) | Target | [`float_comparison`](../LeanC/Native/FloatComparison.lean#L82) · Proves comparison semantics for converted operands, including unordered outcomes for NaNs and the resulting integer truth value. |
| [LeanC/Native/FloatFormat.lean](../LeanC/Native/FloatFormat.lean) | Target | [`float_format_cast`](../LeanC/Native/FloatFormat.lean#L155) · Proves widening and narrowing and uses a single rule for same-format and mixed comparisons. Reuses finite rounding and NaN proofs. |
| [LeanC/Native/FloatToInteger.lean](../LeanC/Native/FloatToInteger.lean) | Target | [`float_to_int`](../LeanC/Native/FloatToInteger.lean#L136) · Relates truncation, representability and target cast success. Both paths truncate. The exact path proves that narrowing preserves the truncated integer and reuses the ordinary cast. |

### Control, operands and effects

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/Control.lean](../LeanC/Native/Control.lean) | Target | [`emit_correct`](../LeanC/Native/Control.lean#L216) · Builds integer tests and short-circuit branches for pure and stored computations. Proves the pure traversal follows the selected source path. |
| [LeanC/Native/ControlConstruction.lean](../LeanC/Native/ControlConstruction.lean) | Target | [`implements`](../LeanC/Native/ControlConstruction.lean#L37) · Requires preparation in the actual context, selects the first fresh slot and packages the one control emitter with its proof. |
| [LeanC/Native/FloatControl.lean](../LeanC/Native/FloatControl.lean) | Target | [`implements`](../LeanC/Native/FloatControl.lean#L85) · Passes the selected floating arm to any consumer and proves its type, exact value and silent tests. The assignment and direct return reuse the same selection. |
| [LeanC/Native/BranchResources.lean](../LeanC/Native/BranchResources.lean) | Target | [`Executes.branch`](../LeanC/Native/BranchResources.lean#L100) · Composes a pure guard with the executed branch, including the skip alternative and bounds. Avoids requiring execution of both arms. |
| [LeanC/Native/CertifiedBranch.lean](../LeanC/Native/CertifiedBranch.lean) | Target | [`certifyBranchIn`](../LeanC/Native/CertifiedBranch.lean#L27) · Builds a branch certificate from two certified arms using a common context and pure test. Requires entry conditions on the path taken. |
| [LeanC/Native/EffectfulBranch.lean](../LeanC/Native/EffectfulBranch.lean) | Target | [`certifyEffectfulBranchIn`](../LeanC/Native/EffectfulBranch.lean#L113) · Runs an effectful condition before the selected arm and propagates updated temporaries, memory, trace and costs. |
| [LeanC/Native/ShortCircuit.lean](../LeanC/Native/ShortCircuit.lean) | Target | [`certifyShortCircuitIn`](../LeanC/Native/ShortCircuit.lean#L140) · Implements conjunction and disjunction with effectful operands. Proves when the right operand runs and what remains observable. |
| [LeanC/Native/Argument.lean](../LeanC/Native/Argument.lean) | Target | [`Argument`](../LeanC/Native/Argument.lean#L21) · Packages one operand statement with saved result, evaluation and conversion evidence. Conversion must remain valid when later arguments finish. |
| [LeanC/Native/Arguments.lean](../LeanC/Native/Arguments.lean) | Target | [`Arguments`](../LeanC/Native/Arguments.lean#L19) · Indexes a list of operand proofs by the parameter scope. Sequences statements and proves earlier results survive until argument conversion. |
| [LeanC/Native/CertifiedBinary.lean](../LeanC/Native/CertifiedBinary.lean) | Target | [`certifyBinaryIn`](../LeanC/Native/CertifiedBinary.lean#L89) · Uses the shared binary node for two saved operands. Checks definedness on jointly reachable values and threads the intermediate state. |
| [LeanC/Native/WideSum.lean](../LeanC/Native/WideSum.lean) | Case | [`certifyWideSumIn`](../LeanC/Native/WideSum.lean#L36) · Adapts the shared binary certificate to the contract for widening two signed I32 results. Derives definedness and register preservation and returns the original operand evidence. |
| [LeanC/Native/EffectfulIndex.lean](../LeanC/Native/EffectfulIndex.lean) | Target | [`certifyArrayAfterIn`](../LeanC/Native/EffectfulIndex.lean#L104) · Uses the shared argument sequence for one index and proves a member or global read in the resulting memory. A global may have changed. |

### Calls and their specialized uses

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/ExternalCall.lean](../LeanC/Native/ExternalCall.lean) | Target | [`Executes.externalCall`](../LeanC/Native/ExternalCall.lean#L139) · Relates exact argument evaluation and the chosen external function to allowed outcomes, traces and bounds. Its provider assumptions must be explicit. |
| [LeanC/Native/CallResources.lean](../LeanC/Native/CallResources.lean) | Target | [`Executes.call`](../LeanC/Native/CallResources.lean#L116) · Proves dispatch and resumption. Returns.afterStatement derives a parameterless I32 return from a certified statement followed by a read in the resulting state. |
| [LeanC/Native/CertifiedCall.lean](../LeanC/Native/CertifiedCall.lean) | Case | [`certifyNullaryIn`](../LeanC/Native/CertifiedCall.lean#L47) · Adapts the empty argument list to certifyCallIn. Reuses the general code, bounds and execution proof. The callee proof only needs to handle that list. |
| [LeanC/Native/TypedCall.lean](../LeanC/Native/TypedCall.lean) | Target | [`certifyCallIn`](../LeanC/Native/TypedCall.lean#L97) · Requires source admission and a callee price justification. Sequences converted arguments, resolves the slot and invokes the linked definition with a return proof for each admitted outcome. Shares the [call-site observer](../LeanC/Native/TypedCall.lean#L143) with stored and pointer calls. [KeepsCall](../LeanC/Native/TypedCall.lean#L37) specifies how additional target requirements survive a call. |
| [LeanC/Native/Parameters.lean](../LeanC/Native/Parameters.lean) | Target | [`frame_exists`](../LeanC/Native/Parameters.lean#L199) · Derives bindings and formal slots for both parameter interfaces. Binds scalars and pointers to scalars or aggregates, separates caller objects from parameter blocks, and releases the frame after stores. |
| [LeanC/Native/ParameterReturn.lean](../LeanC/Native/ParameterReturn.lean) | Target | [`Frame.returns`](../LeanC/Native/ParameterReturn.lean#L152) · Builds the common expression return and proves its prototype and return conversion for both parameter interfaces. Shares the argument representation proof between stored and computed values. Proves entry, return, release and bounds with or without an intervening store. Provides [the shared writer body](../LeanC/Native/ParameterReturn.lean#L66). |
| [LeanC/Native/IntegerCall.lean](../LeanC/Native/IntegerCall.lean) | Target | [`returnsFor`](../LeanC/Native/IntegerCall.lean#L159) · Delivers [integer and mixed parameter functions](#do-mixed-parameters-duplicate-the-integer-lowering) through one scalar compiler and frame rule. `PreparedReturn.fn` selects the delivered function for calls. Proves the [stored function agrees](#does-the-registry-need-another-parameter-compiler) with the standalone compiler. Uses [one frame rule](../LeanC/Native/IntegerCall.lean#L409) for calls over ordered operands, including writes. Shares single-function linkage and dispatch bounds with the pointer case. |
| [LeanC/Native/IntegerPair.lean](../LeanC/Native/IntegerPair.lean) | Case | [`thenUse`](../LeanC/Native/IntegerPair.lean#L209) · Links compatible definitions independently of argument origin. Shares [two-function linkage](../LeanC/Native/IntegerPair.lean#L60) with the pointer case. Uses the common binary node and proves assignment, result preservation and coverage. |
| [LeanC/Native/CallFrame.lean](../LeanC/Native/CallFrame.lean) | Target | [`callFrame`](../LeanC/Native/CallFrame.lean#L30) · Proves the caller’s local aggregate preserves function visibility and layout for a single call or two compatible calls. The packed writer reuses its function visibility proof. |
| [LeanC/Native/CallIndex.lean](../LeanC/Native/CallIndex.lean) | Case | [`assign`](../LeanC/Native/CallIndex.lean#L29) · Uses calls as subscripts or ordered arguments. Reuses the common global resolution proof and call compiler to prove execution of the delivered assignment. |
| [LeanC/Native/CallOffset.lean](../LeanC/Native/CallOffset.lean) | Case | [`atAddress`](../LeanC/Native/CallOffset.lean#L36) · Executes a final call displacement and proves pointer formation, reads, writes and reload. Review alongside the general pointer and operand rules. |
| [LeanC/Native/CallStore.lean](../LeanC/Native/CallStore.lean) | Case | [`asRhs`](../LeanC/Native/CallStore.lean#L40) · Uses the call result as an assignment operand and proves conversion for any resolved callee identifier. Also proves ordinary field assignment and reload. |
| [LeanC/Native/HeapCallStore.lean](../LeanC/Native/HeapCallStore.lean) | Case | [`callBlocks`](../LeanC/Native/HeapCallStore.lean#L100) · Proves stores followed by reads through independent paths. [The pointer callee](#does-a-pointer-argument-need-another-call-compiler) establishes a changed heap for the next operand, including first initialization. [The consumer](#does-the-consumer-recompile-the-writer) preserves this write and returns its own typed result. [Address selection](#does-each-pointer-branch-contain-a-copy-of-the-call) cannot duplicate a call. [Two writes](#do-two-writes-need-two-lowerers) preserve each return value through the enclosing call. [The recursive schedule](#can-one-writer-call-have-two-lowerings) saves the address through nested writes, reuses the writer and overlaps with the direct path on local arguments. |
| [LeanC/Native/DoubleCallStore.lean](../LeanC/Native/DoubleCallStore.lean) | Case | [`assign`](../LeanC/Native/DoubleCallStore.lean#L43) · Runs the value call first and then the displacement call. Proves the heap store and reload for that order. A general rule must preserve ordering and memory facts. |
| [LeanC/Native/PackedCall.lean](../LeanC/Native/PackedCall.lean) | Case | [`argument_unique`](../LeanC/Native/PackedCall.lean#L279) · Applies the shared assignment and unary call rules. Establishes the actual argument and preservation of storage across frames. The [pointer writer](#does-a-packed-writer-duplicate-field-lowering) also proves a change to the caller’s carrier across frame release. [Its additional target condition](../LeanC/Native/PackedCall.lean#L644) reuses the same rule as nested writes. `ThenRead.implements` retains both observations. |

### Frames and aggregate layout

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/FrameLayout.lean](../LeanC/Native/FrameLayout.lean) | Target | [`local_nth`](../LeanC/Native/FrameLayout.lean#L102) · Relates the source split between temporaries and locals to Clight frame lists, positions, sizes and distinct names. |
| [LeanC/Native/FrameAllocation.lean](../LeanC/Native/FrameAllocation.lean) | Target | [`allocated_local`](../LeanC/Native/FrameAllocation.lean#L85) · Identifies the actual block allocated for a local and proves lookup and block counts. Ties a positional declaration to a live location. |
| [LeanC/Native/FrameRelease.lean](../LeanC/Native/FrameRelease.lean) | Target | [`local_released`](../LeanC/Native/FrameRelease.lean#L102) · Proves deallocation of the frame’s ranges and loss of local permissions, including after initialization. |
| [LeanC/Native/FrameBudget.lean](../LeanC/Native/FrameBudget.lean) | Target | [`Extra.frame`](../LeanC/Native/FrameBudget.lean#L40) · Bounds bytes acquired by a frame and retained after release. Supports storage reasoning independent of the value returned. |
| [LeanC/Native/LocalAddress.lean](../LeanC/Native/LocalAddress.lean) | Target | [`certifyLocalAddress`](../LeanC/Native/LocalAddress.lean#L113) · Proves correct typed lvalue location and address evaluation for a local under matching frame assumptions. |
| [LeanC/Native/ObjectConstruction.lean](../LeanC/Native/ObjectConstruction.lean) | Target | [`implements`](../LeanC/Native/ObjectConstruction.lean#L67) · Builds a matching frame for each prepared local object and proves the delivered address assignment. Uses declaration-derived storage facts. |
| [LeanC/Native/CompositeOrder.lean](../LeanC/Native/CompositeOrder.lean) | Law | [`declarations_ordered`](../LeanC/Native/CompositeOrder.lean#L115) · Checks member validity, tag uniqueness and dependency order. Used by source layout as well as target registration. Its placement under Native obscures that reuse. |
| [LeanC/Native/FieldPath.lean](../LeanC/Native/FieldPath.lean) | Law | [`inspect`](../LeanC/Native/FieldPath.lean#L60) · Selects the original member encoding from a local or dereferenced variable and propagates inherited volatility. Source code imports this target-independent module. |
| [LeanC/Native/CompositeMembers.lean](../LeanC/Native/CompositeMembers.lean) | Target | [`lowerMembers`](../LeanC/Native/CompositeMembers.lean#L95) · Converts checked member encodings to CompCert members, including bit carriers, result types and distinct names. |
| [LeanC/Native/CompositeRegistration.lean](../LeanC/Native/CompositeRegistration.lean) | Target | [`registration_iff`](../LeanC/Native/CompositeRegistration.lean#L121) · Relates ordered declarations and distinct tags to successful composite registration. Supplies an environment for later layout proofs. |
| [LeanC/Native/LayoutArithmetic.lean](../LeanC/Native/LayoutArithmetic.lean) | Target | [`aligned_end`](../LeanC/Native/LayoutArithmetic.lean#L77) · Proves alignment and bit-to-byte arithmetic needed to bound field positions and aggregate ends. |
| [LeanC/Native/CompositeExtent.lean](../LeanC/Native/CompositeExtent.lean) | Target | [`room`](../LeanC/Native/CompositeExtent.lean#L67) · Establishes available room and alignment for members in struct and union layouts. Supports containment of the entire accessed carrier. |
| [LeanC/Native/CompositeOffset.lean](../LeanC/Native/CompositeOffset.lean) | Target | [`Built.offset`](../LeanC/Native/CompositeOffset.lean#L86) · Produces the byte position and bit slice for a registered member and proves agreement with CompCert field offsets. |
| [LeanC/Native/FieldLayout.lean](../LeanC/Native/FieldLayout.lean) | Target | [`table_eq`](../LeanC/Native/FieldLayout.lean#L204) · Proves the source layout table agrees with registered CompCert sizes and alignments. This comparison justifies the distinct source calculation. |
| [LeanC/Native/FieldLocation.lean](../LeanC/Native/FieldLocation.lean) | Target | [`Built.field`](../LeanC/Native/FieldLocation.lean#L103) · Builds Clight field lvalues and measures coordinates relative to the root object. A pointer parameter starts at the pointed-to object. |
| [LeanC/Native/NestedFields.lean](../LeanC/Native/NestedFields.lean) | Target | [`certifyPath`](../LeanC/Native/NestedFields.lean#L174) · Walks both root forms using the shared fieldCode builder. [The location proof](../LeanC/Native/NestedFields.lean#L112) takes the actual starting lvalue as a premise. |
| [LeanC/Native/FieldCoordinates.lean](../LeanC/Native/FieldCoordinates.lean) | Target | [`locate_eq`](../LeanC/Native/FieldCoordinates.lean#L123) · Relates the source path’s computed position to target coordinates for [both starting expressions](../LeanC/Native/FieldCoordinates.lean#L103). |
| [LeanC/Native/FieldBounds.lean](../LeanC/Native/FieldBounds.lean) | Target | [`Built.bounds`](../LeanC/Native/FieldBounds.lean#L230) · Proves nested subobject containment and transitivity of byte intervals, including the full width of a stored carrier. |

### Field memory and packed updates

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/FieldStorage.lean](../LeanC/Native/FieldStorage.lean) | Target | [`LiveField`](../LeanC/Native/FieldStorage.lean#L41) · Relates a contained field to a live allocated root block, with representable offsets and required permissions. |
| [LeanC/Native/FieldReadLayout.lean](../LeanC/Native/FieldReadLayout.lean) | Target | [`LiveField.access`](../LeanC/Native/FieldReadLayout.lean#L133) · Establishes chunk selection, alignment and valid access for a plain scalar or packed carrier at the field location. |
| [LeanC/Native/FieldInitialization.lean](../LeanC/Native/FieldInitialization.lean) | Target | [`LiveField.initialize`](../LeanC/Native/FieldInitialization.lean#L69) · Creates a readable field by an actual memory store and proves scalar or carrier round trip. |
| [LeanC/Native/FieldEvaluation.lean](../LeanC/Native/FieldEvaluation.lean) | Target | [`read_at`](../LeanC/Native/FieldEvaluation.lean#L167) · Proves lvalue dereference and exact readback for the chosen field, including correspondence to the source field value. |
| [LeanC/Native/FieldLifetime.lean](../LeanC/Native/FieldLifetime.lean) | Target | [`LiveField.after_release`](../LeanC/Native/FieldLifetime.lean#L97) · Proves stability under permitted unrelated stores and loss of readability on free or frame release. |
| [LeanC/Native/CertifiedField.lean](../LeanC/Native/CertifiedField.lean) | Target | [`certifyFieldReadIn`](../LeanC/Native/CertifiedField.lean#L81) · Connects frame, selected path and initial contents to the generated field read with an execution certificate. |
| [LeanC/Native/FieldConstruction.lean](../LeanC/Native/FieldConstruction.lean) | Target | [`PreparedRead.covered`](../LeanC/Native/FieldConstruction.lean#L127) · Uses prepared source declarations to build the composite environment and initialized frame for reads and packed updates. Shares the layout program with the pointer writer. Proves matching entries exist. |
| [LeanC/Native/FieldStore.lean](../LeanC/Native/FieldStore.lean) | Target | [`PreparedStore.assign`](../LeanC/Native/FieldStore.lean#L154) · Proves a scalar member write, its state update, behavior outside the destination and coverage, including previously unwritten storage. |
| [LeanC/Native/FieldUpdate.lean](../LeanC/Native/FieldUpdate.lean) | Target | [`update_at`](../LeanC/Native/FieldUpdate.lean#L65) · Relates a packed update to the value subsequently readable and to preservation of other slices. |
| [LeanC/Native/BitWindow.lean](../LeanC/Native/BitWindow.lean) | Target | [`extract_window`](../LeanC/Native/BitWindow.lean#L86) · Proves signed and unsigned interpretation of a bit window on the supported bit numbering convention. |
| [LeanC/Native/BitInsert.lean](../LeanC/Native/BitInsert.lean) | Target | [`inserted_bit`](../LeanC/Native/BitInsert.lean#L82) · Derives shift and mask behavior at each bit and identifies positions occupied by the inserted slice. |
| [LeanC/Native/BitExtract.lean](../LeanC/Native/BitExtract.lean) | Target | [`extract_insert`](../LeanC/Native/BitExtract.lean#L62) · Proves reading the inserted field and preservation of disjoint extractions, using only the bits in the relevant windows. |
| [LeanC/Native/BitConversion.lean](../LeanC/Native/BitConversion.lean) | Target | [`normalized`](../LeanC/Native/BitConversion.lean#L47) · Relates casting a supported integer to the normalized low bits written into a packed field. |
| [LeanC/Native/BitAssign.lean](../LeanC/Native/BitAssign.lean) | Target | [`exact_step`](../LeanC/Native/BitAssign.lean#L46) · Proves existence and uniqueness of the CompCert bit-field assignment and its statement step. |
| [LeanC/Native/BitReload.lean](../LeanC/Native/BitReload.lean) | Target | [`read_back`](../LeanC/Native/BitReload.lean#L55) · Establishes the value read after a bit-field store and behavior of adjacent fields. |
| [LeanC/Native/CertifiedUpdate.lean](../LeanC/Native/CertifiedUpdate.lean) | Target | [`certifyBitUpdateIn`](../LeanC/Native/CertifiedUpdate.lean#L85) · `bitAssignment` fixes the packed destination for direct and call operands. `bitUpdateStep` proves the actual assignment and readback. The direct certificate supplies the checked integer. |
| [LeanC/Native/PackedStore.lean](../LeanC/Native/PackedStore.lean) | Target | [`Written.exactStore`](../LeanC/Native/PackedStore.lean#L87) · Proves the exact store and the byte encoding of each carrier. Reconstructs a typed load from the bytes and access permission. |
| [LeanC/Native/PackedReload.lean](../LeanC/Native/PackedReload.lean) | Target | [`PreparedUpdate.storeReload`](../LeanC/Native/PackedReload.lean#L570) · Establishes matching states for both fields. Proves uniqueness and writability of the next word across identical, disjoint or overlapping byte ranges. |
| [LeanC/Native/StoreReload.lean](../LeanC/Native/StoreReload.lean) | Target | [`PreparedStore.storeReload`](../LeanC/Native/StoreReload.lean#L27) · Establishes the intermediate memory needed to compose ordinary field or heap scalar stores with a subsequent read. |

### Member arrays and static data

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/ArrayField.lean](../LeanC/Native/ArrayField.lean) | Target | [`PlainArray.inside`](../LeanC/Native/ArrayField.lean#L68) · Proves array member layout, element offset, access rights and revocation. A one-past address is distinct from a valid element. |
| [LeanC/Native/ArrayElement.lean](../LeanC/Native/ArrayElement.lean) | Target | [`PlainArray.load`](../LeanC/Native/ArrayElement.lean#L66) · Reuses pointer addition and dereference. Proves array decay, the selected address and value, and separation from other elements. |
| [LeanC/Native/ArrayContents.lean](../LeanC/Native/ArrayContents.lean) | Target | [`LiveField.fill`](../LeanC/Native/ArrayContents.lean#L75) · Constructs the declared initialized positions, proves their values and tracks preservation and release. Supplies realizable inputs for array reads. |
| [LeanC/Native/CertifiedArrayField.lean](../LeanC/Native/CertifiedArrayField.lean) | Target | [`certifyArrayIndexIn`](../LeanC/Native/CertifiedArrayField.lean#L37) · Proves constant and computed member selections return the indexed value in matching frames under the relevant bounds. |
| [LeanC/Native/ArrayConstruction.lean](../LeanC/Native/ArrayConstruction.lean) | Target | [`PreparedRead.covered`](../LeanC/Native/ArrayConstruction.lean#L104) · Turns a prepared source member and initialized cells into target states and certified index or read operations. |
| [LeanC/Native/StaticLayout.lean](../LeanC/Native/StaticLayout.lean) | Target | [`initializable`](../LeanC/Native/StaticLayout.lean#L96) · Constructs global integer initializers and proves object size, alignment and layout facts required by initialization. |
| [LeanC/Native/StaticLoads.lean](../LeanC/Native/StaticLoads.lean) | Target | [`initialized_element`](../LeanC/Native/StaticLoads.lean#L107) · Relates initialized global bytes to typed element loads, including sign extension for narrow values. |
| [LeanC/Native/StaticStorage.lean](../LeanC/Native/StaticStorage.lean) | Target | [`init_exists`](../LeanC/Native/StaticStorage.lean#L74) · Separates the global definition and permissions from the current vector of values. Initial memory realizes the declared contents. |
| [LeanC/Native/StaticIndex.lean](../LeanC/Native/StaticIndex.lean) | Target | [`index_exact`](../LeanC/Native/StaticIndex.lean#L121) · Proves constant global element addressing and exact dereference. Also excludes a read from the one-past endpoint. |
| [LeanC/Native/StaticCertificate.lean](../LeanC/Native/StaticCertificate.lean) | Target | [`StorageCorrect`](../LeanC/Native/StaticCertificate.lean#L24) · Relates the source static literal and index to their exact global definition and read code. |
| [LeanC/Native/StaticPool.lean](../LeanC/Native/StaticPool.lean) | Target | [`realized`](../LeanC/Native/StaticPool.lean#L154) · Installs a collection of literals with assigned symbols, blocks and a corresponding initial memory. Separates global storage from local slots. |
| [LeanC/Native/StaticLifetime.lean](../LeanC/Native/StaticLifetime.lean) | Target | [`Initialized.release`](../LeanC/Native/StaticLifetime.lean#L70) · Proves that initialized global objects survive frame entry and release under the stated separation conditions. |
| [LeanC/Native/CertifiedStatic.lean](../LeanC/Native/CertifiedStatic.lean) | Target | [`certifyStaticIn`](../LeanC/Native/CertifiedStatic.lean#L40) · Combines global storage accounting, entry conditions and certified address or index evaluation. Includes preservation across frames. |
| [LeanC/Native/ComputedIndex.lean](../LeanC/Native/ComputedIndex.lean) | Target | [`computed_correct`](../LeanC/Native/ComputedIndex.lean#L75) · Proves a computed index is valid for the selected load and relates its widening and address calculation to the result. |
| [LeanC/Native/CertifiedComputedIndex.lean](../LeanC/Native/CertifiedComputedIndex.lean) | Target | [`certifyComputedIndexIn`](../LeanC/Native/CertifiedComputedIndex.lean#L59) · Packages integer or control-derived static indices with access, frame and resource obligations. |
| [LeanC/Native/StaticConstruction.lean](../LeanC/Native/StaticConstruction.lean) | Target | [`PreparedRead.implements`](../LeanC/Native/StaticConstruction.lean#L88) · Proves static access and table programs. The [argument fold](#are-the-two-argument-traversals-duplicate-lowering) preserves previous results and establishes mixed bindings with [the shared argument proof](../LeanC/Native/ParameterReturn.lean#L31). The [stored scalar traversal](#do-stored-floating-results-require-another-float-compiler) delegates whole scalar leaves and shares the cast and negation builders. [Straight-line returns](../LeanC/Native/StaticConstruction.lean#L1605) have no temporary or memory change when call-free. The registry compiler proves [parameterized function identity](#does-the-registry-need-another-parameter-compiler), [call-site preservation](#does-a-branch-copy-the-calls-that-follow-it), exact linkage, startup through exit and [conditions for delivery](#does-arithmetic-over-calls-need-another-integer-compiler). |

### Heap correspondence, access and assignment

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/HeapMemory.lean](../LeanC/Native/HeapMemory.lean) | Target | [`malloc`](../LeanC/Native/HeapMemory.lean#L57) · Models the CompCert allocation header and usable region. Proves the memory returned by allocation and the effect of release. |
| [LeanC/Native/HeapRelation.lean](../LeanC/Native/HeapRelation.lean) | Target | [`Realizes`](../LeanC/Native/HeapRelation.lean#L21) · Connects source heap generations to target blocks. Preserves identity across stores, extension and release. |
| [LeanC/Native/HeapScalar.lean](../LeanC/Native/HeapScalar.lean) | Target | [`Initialized`](../LeanC/Native/HeapScalar.lean#L73) · Relates each known scalar to the target bytes and proves fresh uninitialized and disjoint cell behavior. |
| [LeanC/Native/HeapContents.lean](../LeanC/Native/HeapContents.lean) | Target | [`Agrees`](../LeanC/Native/HeapContents.lean#L25) · Lifts individual initialized cells to agreement for the whole known heap and proves preservation by updates and release. |
| [LeanC/Native/HeapCoverage.lean](../LeanC/Native/HeapCoverage.lean) | Target | [`realizeContents`](../LeanC/Native/HeapCoverage.lean#L121) · Constructs a target memory for valid presupposed source contents. This input existence proof avoids charging each access for creating its input. |
| [LeanC/Native/HeapTransitions.lean](../LeanC/Native/HeapTransitions.lean) | Target | [`Realizes.allocate`](../LeanC/Native/HeapTransitions.lean#L48) · Connects the concrete allocator outcomes to abstract allocation and resize decisions, including representability requirements. |
| [LeanC/Native/PointerValidity.lean](../LeanC/Native/PointerValidity.lean) | Target | [`Realizes.alias_iff`](../LeanC/Native/PointerValidity.lean#L55) · Proves validity, aliasing and one-past restrictions using matched live blocks and scalar offsets. |
| [LeanC/Native/PointerRead.lean](../LeanC/Native/PointerRead.lean) | Target | [`Realizes.read`](../LeanC/Native/PointerRead.lean#L78) · Proves successful initialized loads and exclusion of stale, misaligned or one-past accesses under the stated conditions. |
| [LeanC/Native/CertifiedPointer.lean](../LeanC/Native/CertifiedPointer.lean) | Target | [`certifyHeapReadIn`](../LeanC/Native/CertifiedPointer.lean#L67) · Supplies the direct read contract. Uses the general variable path and proves the value for every matching initialization. |
| [LeanC/Native/PointerOffset.lean](../LeanC/Native/PointerOffset.lean) | Target | [`selected`](../LeanC/Native/PointerOffset.lean#L115) · Builds common scalar addresses, loads and stores. The load delegates to the shared dereference builder. Proves the type, scaled offset and execution of the selected pointer expression. |
| [LeanC/Native/ComputedPointer.lean](../LeanC/Native/ComputedPointer.lean) | Target | [`form`](../LeanC/Native/ComputedPointer.lean#L78) · Uses preserved inputs, fresh result temporaries and offset execution to prove address formation, reads and assignments. |
| [LeanC/Native/HeapAssignment.lean](../LeanC/Native/HeapAssignment.lean) | Target | [`Destination.assign`](../LeanC/Native/HeapAssignment.lean#L70) · Uses the variable path for a direct store. Proves that the new value can be read even when the previous cell was uninitialized. |
| [LeanC/Native/CertifiedOffset.lean](../LeanC/Native/CertifiedOffset.lean) | Target | [`certifyPointerIn`](../LeanC/Native/CertifiedOffset.lean#L41) · Builds target certificates for pointer arithmetic, reads and writes, keeping the separate validity conditions for each use. |
| [LeanC/Native/PointerConstruction.lean](../LeanC/Native/PointerConstruction.lean) | Target | [`coverage`](../LeanC/Native/PointerConstruction.lean#L154) · Constructs matching states for addresses, reads and stores. [A fresh destination](../LeanC/Native/PointerConstruction.lean#L110) allows a load to follow another result. `readyPair_iff` characterizes a simultaneous binding for two independently selected paths in a realizing heap. |

### Allocation and resize implementation

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/HeapCalls.lean](../LeanC/Native/HeapCalls.lean) | Target | [`allocate_statement`](../LeanC/Native/HeapCalls.lean#L125) · Connects allocation and release statements to external calls, memory effects and the corresponding resource behavior. |
| [LeanC/Native/HeapBudget.lean](../LeanC/Native/HeapBudget.lean) | Target | [`malloc_space`](../LeanC/Native/HeapBudget.lean#L40) · Accounts for changes in target byte permissions caused by allocation, free and copying. Keep distinct from source cell complexity. |
| [LeanC/Native/AllocationBranch.lean](../LeanC/Native/AllocationBranch.lean) | Target | [`request_statement`](../LeanC/Native/AllocationBranch.lean#L36) · Compiles the checked request and guard. Proves behavior for both the requested operation and a skipped allocation. |
| [LeanC/Native/HeapCopy.lean](../LeanC/Native/HeapCopy.lean) | Target | [`copy_prefix`](../LeanC/Native/HeapCopy.lean#L53) · Proves a common byte prefix can be loaded and written in another region under the required memory conditions. |
| [LeanC/Native/HeapPrefix.lean](../LeanC/Native/HeapPrefix.lean) | Target | [`Copied.step`](../LeanC/Native/HeapPrefix.lean#L133) · Extends a byte-copy invariant by one position and preserves unaffected bytes. Covers memory contents beyond initialized scalar values. |
| [LeanC/Native/CopyLoop.lean](../LeanC/Native/CopyLoop.lean) | Target | [`move_step`](../LeanC/Native/CopyLoop.lean#L82) · Implements the byte move and counter update in Clight. Proves the address calculation and individual move step. |
| [LeanC/Native/CopyExecution.lean](../LeanC/Native/CopyExecution.lean) | Target | [`run`](../LeanC/Native/CopyExecution.lean#L87) · Proves execution of the actual loop by composing silent moves, including termination and the resulting copy invariant. |
| [LeanC/Native/CopyLength.lean](../LeanC/Native/CopyLength.lean) | Target | [`minimum`](../LeanC/Native/CopyLength.lean#L31) · Proves selection of the smaller payload size, execution of the corresponding copy and bounds for its history. |
| [LeanC/Native/ResizeStatement.lean](../LeanC/Native/ResizeStatement.lean) | Target | [`execute`](../LeanC/Native/ResizeStatement.lean#L64) · Proves the composed resize statement, its scratch registers, resulting memory and execution budget. |
| [LeanC/Native/ResizeBranch.lean](../LeanC/Native/ResizeBranch.lean) | Target | [`request`](../LeanC/Native/ResizeBranch.lean#L41) · Integrates request evaluation and guard with the resize statement so the action occurs only on the selected path. |
| [LeanC/Native/ResizeMemory.lean](../LeanC/Native/ResizeMemory.lean) | Target | [`Result.read`](../LeanC/Native/ResizeMemory.lean#L92) · Connects post-resize reads to the old initialized prefix and distinguishes uninitialized extension and stale pointers. |
| [LeanC/Native/ResizeContents.lean](../LeanC/Native/ResizeContents.lean) | Target | [`Agrees.resize`](../LeanC/Native/ResizeContents.lean#L21) · Lifts the resized prefix result to agreement for the client’s known heap contents. |
| [LeanC/Native/AllocationConstruction.lean](../LeanC/Native/AllocationConstruction.lean) | Target | [`PreparedResize.deliver`](../LeanC/Native/AllocationConstruction.lean#L81) · Links allocator symbols and supplies delivery and coverage for prepared allocation, resize and release operations. |

### Volatile accesses

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [LeanC/Native/VolatileValue.lean](../LeanC/Native/VolatileValue.lean) | Target | [`numeric_iff`](../LeanC/Native/VolatileValue.lean#L116) · Relates external replies to register and scalar observations, including which replies can represent numeric values for narrow reads. |
| [LeanC/Native/VolatileEvent.lean](../LeanC/Native/VolatileEvent.lean) | Target | [`load_iff`](../LeanC/Native/VolatileEvent.lean#L39) · Characterizes allowed volatile load and store events and the conversion of numeric replies. External behavior belongs in the contract. |
| [LeanC/Native/VolatileGlobal.lean](../LeanC/Native/VolatileGlobal.lean) | Target | [`Bound.no_plain_access`](../LeanC/Native/VolatileGlobal.lean#L77) · Constructs the target global binding and proves restrictions on ordinary access to that volatile object. |
| [LeanC/Native/VolatileStep.lean](../LeanC/Native/VolatileStep.lean) | Target | [`read_step`](../LeanC/Native/VolatileStep.lean#L62) · Establishes the lvalue address and exact builtin read and write steps, including symbol resolution. |
| [LeanC/Native/VolatileResources.lean](../LeanC/Native/VolatileResources.lean) | Target | [`execute_read`](../LeanC/Native/VolatileResources.lean#L36) · Proves the histories and resource claims for volatile reads and writes with observable events. |
| [LeanC/Native/CertifiedVolatile.lean](../LeanC/Native/CertifiedVolatile.lean) | Target | [`certifyVolatileReadIn`](../LeanC/Native/CertifiedVolatile.lean#L87) · Packages target read and store certificates with ready-state and reply conditions. Still needs a uniform source construction rule for these effects. |

### Source clients and resource examples

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [Examples/Resources.lean](../Examples/Resources.lean) | Client | [`ExactCount`](../Examples/Resources.lean#L73) · Defines example resources, including the event limit and its composition rules. A custom instance alone cannot require every construction to prove a bound. |
| [Examples/ComplexityLinear.lean](../Examples/ComplexityLinear.lean) | Client | [`TimeComplexity_linear`](../Examples/ComplexityLinear.lean#L56) · Adds a linear representative and proves graph insertion and growth comparisons. Demonstrates extending the classification without redefining expressions. |
| [Examples/AllocationOperands.lean](../Examples/AllocationOperands.lean) | Client | [`payload`](../Examples/AllocationOperands.lean#L25) · Checks guarded allocation operands and stored callers. Proves exact admission, selected work, rejection of same-cost substitutions and failure under a stricter program budget. |
| [Examples/SourceComplexity.lean](../Examples/SourceComplexity.lean) | Client | [`increment`](../Examples/SourceComplexity.lean#L165) · Constructs an increment directly from operand proofs. Proves rejection under a one-unit limit and excludes nested linear calls under a constant requirement. |
| [Examples/SourceScalar.lean](../Examples/SourceScalar.lean) | Client | [`guardReady`](../Examples/SourceScalar.lean#L126) · Constructs mixed precision and guarded floating results from checked operands. Proves expression, return and call thresholds, including a mixed four-parameter activation. Rejects stored bodies under a tighter return budget. |
| [Examples/SourceObjects.lean](../Examples/SourceObjects.lean) | Client | [`insufficient`](../Examples/SourceObjects.lean#L168) · Uses restricted subdomains for guarded reads. Rejects the reversed guard and an empty standalone operand. Checks changing table indices, stores and registry budgets. |
| [Examples/SourceFields.lean](../Examples/SourceFields.lean) | Client | [`selectedField`](../Examples/SourceFields.lean#L42) · Reuses nested tagged structs, unions, padding and bit-fields for layout, initialized selection and updates. [One selector](../Examples/SourceFields.lean#L23) serves the local and pointer examples. |
| [Examples/SourceArrayField.lean](../Examples/SourceArrayField.lean) | Client | [`missing_zero`](../Examples/SourceArrayField.lean#L91) · Uses an input-dependent array member index and shows that missing initialization on a reachable branch defeats the read contract. |
| [Examples/SourcePointers.lean](../Examples/SourcePointers.lean) | Client | [`invalidOther_rejected`](../Examples/SourcePointers.lean#L207) · Checks guarded paths and selected slots. Supplies the same checked address to the writing-call example. Rejects a reversed guard, a low budget and an unrepresentable value elsewhere. Proves exactly when a second path can use the left slot. |
| [Examples/SourceAllocation.lean](../Examples/SourceAllocation.lean) | Client | [`growing_rejected`](../Examples/SourceAllocation.lean#L110) · Proves resource requirements for guarded allocation, capped input, resize and release. Shows why unrestricted capacity fails the fixed requirement. |
| [Examples/SourceStore.lean](../Examples/SourceStore.lean) | Client | [`pair_fits_iff`](../Examples/SourceStore.lean#L58) · Proves the joint threshold for a write and reload and demonstrates a rounded floating heap store. Separate cost acceptance is insufficient for sequencing. |
| [Examples/SourceCall.lean](../Examples/SourceCall.lean) | Client | [`fits_iff`](../Examples/SourceCall.lean#L285) · Checks order, conversions, slot agreement and joint limits [with and without a call](../Examples/SourceCall.lean#L1229). Rejects underpricing. Derives costs for guarded calls, skipped frames and nested arguments. Derives [joint limits](../Examples/SourceCall.lean#L1297) for a registered mixed prototype. Shows why an unused parameter still costs one cell and why [its argument still runs](../Examples/SourceCall.lean#L987). [A cast from infinity](../Examples/SourceCall.lean#L1106) requires an unreachable operand. Proves the [precision-sensitive sum](../Examples/SourceCall.lean#L1153) and [unordered comparison](../Examples/SourceCall.lean#L1182). |
| [Examples/SourceCallStore.lean](../Examples/SourceCallStore.lean) | Client | [`pair_fits_iff`](../Examples/SourceCallStore.lean#L142) · Checks field stores, displacements and heap arguments. Excludes incompatible slots, stale and unknown values. Proves the 31-unit and 23-unit thresholds for two consumers and [the 12-unit requirement](../Examples/SourceCallStore.lean#L329) for the pointer call and reload. [The sum](../Examples/SourceCallStore.lean#L378) needs 21 units and two cells. [Computed operands](../Examples/SourceCallStore.lean#L473) give 30 or 34 units according to the guard. [Successive writes](../Examples/SourceCallStore.lean#L519) require 29 units. [Adding a consumer](../Examples/SourceCallStore.lean#L567) requires 38 over the full domain. [Three nested writes](../Examples/SourceCallStore.lean#L668) require 35 units and two cells. The value operand must see the preceding write. |
| [Examples/SourceDoubleCall.lean](../Examples/SourceDoubleCall.lean) | Client | [`shared`](../Examples/SourceDoubleCall.lean#L33) · Demonstrates distinct and shared function slots, binary results and two-call storage with a joint resource threshold. |
| [Examples/SourcePackedCall.lean](../Examples/SourcePackedCall.lean) | Client | [`fits_iff`](../Examples/SourcePackedCall.lean#L43) · Checks source charges and excludes stale words, wrong units, invalid ranges and insufficient budgets. Derives both orders of a one-byte and two-byte access. [Checks three resource limits](../Examples/SourcePackedCall.lean#L634) on the pointer writer. |

### Clight clients for data and storage

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [Examples/NativeAllocation.lean](../Examples/NativeAllocation.lean) | Client | [`operands_exact`](../Examples/NativeAllocation.lean#L29) · Verifies the count and payload code on matching inputs. Also checks signed 256, wrapped 0 and impossibility of lossless narrowing for the same sum. These are expression guarantees. |
| [Examples/NativeControl.lean](../Examples/NativeControl.lean) | Client | [`guarded_exact`](../Examples/NativeControl.lean#L36) · Checks guards, empty-domain rejection, binary64 returns and exit through stored calls. Verifies call sites and exact results for straight-line and short-circuit expressions. |
| [Examples/NativeScalar.lean](../Examples/NativeScalar.lean) | Client | [`guardedAssignment`](../Examples/NativeScalar.lean#L26) · Checks exact scalar and floating control bits and executes the four-parameter function on every input tuple. Proves [its linked caller exits with 1](../Examples/NativeScalar.lean#L428). Executes a U64-to-binary64 call in a four-function registry, preserves the old entry and verifies signatures including unused parameters. Proves delivery limits and startup results for nested arguments. Checks [the F32 return bits](../Examples/NativeScalar.lean#L283) and the result after two calls. Instantiates the library’s [execution bounds](../Examples/NativeScalar.lean#L346) for two binary floating computations. [Two entries](../Examples/NativeScalar.lean#L381) return 19 with different call counts. |
| [Examples/NativeComposite.lean](../Examples/NativeComposite.lean) | Client | [`delivered`](../Examples/NativeComposite.lean#L44) · Connects the nested declaration to concrete layout and read code, checking offsets, size and path agreement on this instance. |
| [Examples/NativeResources.lean](../Examples/NativeResources.lean) | Client | [`no_nested_code`](../Examples/NativeResources.lean#L78) · Demonstrates mandatory bounds, an event extension and the inability to deliver the nested linear call under a constant requirement. Also compares identical target statements. |
| [Examples/NativeStatic.lean](../Examples/NativeStatic.lean) | Client | [`distinct_tables`](../Examples/NativeStatic.lean#L25) · Checks distinct symbols, initializer sizes, addresses and loads for a string and repeated integer tables. |
| [Examples/NativeUpdates.lean](../Examples/NativeUpdates.lean) | Client | [`write_read`](../Examples/NativeUpdates.lean#L58) · Works through a packed write and read with an observable event limit. Compare its manual sequencing with the later reusable reload rule. |
| [Examples/NativeIndex.lean](../Examples/NativeIndex.lean) | Client | [`guarded_read`](../Examples/NativeIndex.lean#L64) · Uses short-circuit computation as a static index. Derives the chosen element and target limits for each input. |
| [Examples/NativeHeap.lean](../Examples/NativeHeap.lean) | Client | [`run`](../Examples/NativeHeap.lean#L186) · Combines allocation, independently computed pointers, write, read and release. The client assembles intermediate state and execution costs explicitly. |
| [Examples/NativeHeapMain.lean](../Examples/NativeHeapMain.lean) | Client | [`all_starts`](../Examples/NativeHeapMain.lean#L132) · Proves behavior of a particular closed heap harness from initial states. Identifies remaining client work for a general program constructor. |
| [Examples/NativeOffset.lean](../Examples/NativeOffset.lean) | Client | [`delivered_past`](../Examples/NativeOffset.lean#L82) · Proves identical loads for two pointer formulations and uses them in a closed program. Characterizes when a conditional path and a second pointer share a Clight state. |
| [Examples/NativeBranch.lean](../Examples/NativeBranch.lean) | Client | [`skipped`](../Examples/NativeBranch.lean#L105) · Proves conditional selection of a heap read or fallback. The skipped path requires no heap object. |
| [Examples/NativeAdmission.lean](../Examples/NativeAdmission.lean) | Client | [`delivered`](../Examples/NativeAdmission.lean#L33) · Connects the prepared allocation decision to the guarded target statement, including failure paths and size limits. Adds a monitored execution instance. |
| [Examples/NativeResize.lean](../Examples/NativeResize.lean) | Client | [`delivered`](../Examples/NativeResize.lean#L34) · Uses the source resize with a target event bound and verifies success or refusal on the original U16 allocation. The client supplies the event law. |
| [Examples/NativeArrayField.lean](../Examples/NativeArrayField.lean) | Client | [`deliveredFixed`](../Examples/NativeArrayField.lean#L83) · Derives constant and computed member reads, frame layout and costs. Confirms the monitored instance uses the same code. |
| [Examples/NativeArrayAfter.lean](../Examples/NativeArrayAfter.lean) | Client | [`all_inputs`](../Examples/NativeArrayAfter.lean#L48) · Uses the shared proofs for an effectful subscript, a two-write program and a sum over changing inputs. Covers every valid three-cell table for the mixed call example and both orders at initialization. |
| [Examples/NativeStore.lean](../Examples/NativeStore.lean) | Client | [`checkedPair`](../Examples/NativeStore.lean#L34) · Uses the ordinary write and reload rule for a member and a computed heap cell. Shows the same statements survive adding observation limits. |

### Clight clients for effects and delivery

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [Examples/NativeVolatile.lean](../Examples/NativeVolatile.lean) | Client | [`choose_run`](../Examples/NativeVolatile.lean#L89) · Builds a conditional observable read and write with numeric replies. Supplies object readiness and proves permitted event sequences for this body. |
| [Examples/NativeVolatileMain.lean](../Examples/NativeVolatileMain.lean) | Client | [`all_returns`](../Examples/NativeVolatileMain.lean#L119) · Proves the concrete volatile main’s starts, prefixes and return behavior. Whole-program execution is still assembled by the client. |
| [Examples/NativeVolatileRuns.lean](../Examples/NativeVolatileRuns.lean) | Client | [`observations_iff`](../Examples/NativeVolatileRuns.lean#L89) · Constructs runs realizing the permitted input replies and characterizes observations. Complements safety with reachability for this example. |
| [Examples/NativeShortCircuit.lean](../Examples/NativeShortCircuit.lean) | Client | [`skip_exact`](../Examples/NativeShortCircuit.lean#L118) · Uses volatile logical operands to show which events occur and when the right operand and its binding can be omitted. |
| [Examples/NativeCall.lean](../Examples/NativeCall.lean) | Client | [`sample_run`](../Examples/NativeCall.lean#L62) · Supplies a particular function, link and body argument for a call involving volatile input, then proves repeated calls and a main harness. |
| [Examples/NativeArguments.lean](../Examples/NativeArguments.lean) | Client | [`charges_preserved`](../Examples/NativeArguments.lean#L105) · Verifies two converted volatile calls, the enclosing program and its actual trace. Proves no certificate can bypass the five-event limit. |
| [Examples/NativeBinary.lean](../Examples/NativeBinary.lean) | Client | [`run`](../Examples/NativeBinary.lean#L130) · Uses source admission for three samples and a nested call. Proves code identity across budgets, ordered observations and a binary result in the linked environment. |
| [Examples/NativeLimits.lean](../Examples/NativeLimits.lean) | Client | [`deliver`](../Examples/NativeLimits.lean#L67) · Demonstrates delivery, source bounds and extra limit comparisons for that calculation. Separate target limits do not replace prior source admission. |
| [Examples/NativeGrowth.lean](../Examples/NativeGrowth.lean) | Client | [`event_bound`](../Examples/NativeGrowth.lean#L26) · Uses growth proofs for target histories including an event projection and heap use. These claims refer to actual Clight histories. |
| [Examples/NativeAllowed.lean](../Examples/NativeAllowed.lean) | Client | [`Allowed`](../Examples/NativeAllowed.lean#L18) · Adds a predicate restricting observable events without requiring a numeric projection. Demonstrates extension at the target boundary. |
| [Examples/NativeCallIndex.lean](../Examples/NativeCallIndex.lean) | Client | [`delivered`](../Examples/NativeCallIndex.lean#L13) · Obtains a linked call and selected array read directly from source evidence. Compares the code with a monitored version. |
| [Examples/NativeCallStore.lean](../Examples/NativeCallStore.lean) | Client | [`shiftedPair`](../Examples/NativeCallStore.lean#L47) · Obtains checked field and heap operations. Proves the cases of an alias or a preserved neighbor, specializes [the pointer call and reload](../Examples/NativeCallStore.lean#L166), and compares code under different budgets. [The linked sum](../Examples/NativeCallStore.lean#L209) proves the floating result and surviving write. [Computed arguments](../Examples/NativeCallStore.lean#L245) preserve both with one dispatch per function. [Two calls to one function](../Examples/NativeCallStore.lean#L300) preserve both results through aliasing. [The enclosing sum](../Examples/NativeCallStore.lean#L352) receives them in order. [The local overlap](../Examples/NativeCallStore.lean#L398) has unequal caller statements. [The nested call](../Examples/NativeCallStore.lean#L438) preserves the selected address and writes the correct cells. |
| [Examples/NativeDoubleCall.lean](../Examples/NativeDoubleCall.lean) | Client | [`sameCallee`](../Examples/NativeDoubleCall.lean#L17) · Instantiates the shared and distinct two-call rules and derives the sum and memory effect. Checks the particular pairing. |
| [Examples/NativePackedCall.lean](../Examples/NativePackedCall.lean) | Client | [`delivered`](../Examples/NativePackedCall.lean#L19) · Requests the existing delivery proofs for shared, disjoint and overlapping carriers. Extracts the final loads, results and trace. [The linked writer](../Examples/NativePackedCall.lean#L307) preserves all eleven unselected bits. |

### Tests and checks

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [Tests/TestMain.lean](../Tests/TestMain.lean) | Support | [`test`](../Tests/TestMain.lean#L13) · Compares a fixed string with itself to exercise the runner. No LeanC property depends on this check. |
| [Tests/TestComplexity.lean](../Tests/TestComplexity.lean) | Support | [`test`](../Tests/TestComplexity.lean#L316) · Exercises complexity relations, insertion and typed resource stores. Separate the Lean lemmas from the runtime assertions when assessing coverage. |
| [Tests/TestCostSpec.lean](../Tests/TestCostSpec.lean) | Support | [`add2Measured`](../Tests/TestCostSpec.lean#L236) · Exercises budgets and growth classes. A measured call has a unique registry binding and valid costs, yet cannot supply a program proof. |
| [Tests/TestAllocation.lean](../Tests/TestAllocation.lean) | Support | [`no_value_when_rejected`](../Tests/TestAllocation.lean#L97) · Exercises request validation, handle transitions and rejected arithmetic. Specific failures illustrate source domain requirements. |
| [Tests/TestLiteralsExpr.lean](../Tests/TestLiteralsExpr.lean) | Support | [U32 result bounds](../Tests/TestLiteralsExpr.lean#L37) · Checks literal, conversion, layout and expression examples. Nested field and bit-field rows have fixed expected encodings in Lean. |
| [Tests/TestProgram.lean](../Tests/TestProgram.lean) | Support | [`demoProof`](../Tests/TestProgram.lean#L43) · Checks source admission of an entry returning 3, empty call lists and rejection of zero work. |

### Checks and interoperability

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [Clight/CompCert4LeanProbe.lean](../Clight/CompCert4LeanProbe.lean) | Support | [`signed_construction_in_integer`](../Clight/CompCert4LeanProbe.lean#L1340) · Compares overlapping lowerings and checks selected native theorems, examples and their axioms. The printed dependency reports apply to named declarations and cannot establish coverage of the intended language. [Nested calls](../Clight/CompCert4LeanProbe.lean#L3646) include the comparison of two caller statements. |

### Project files and build

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [AGENTS.md](../AGENTS.md) | Guide | Sets the contributor obligations for constructor reuse, resource derivation and separate compiler correctness. Use it to review changes to the public interface. |
| [README.md](../README.md) | Guide | Entry point for supported fragments, migration status, build commands and examples. Interpret each guarantee at the scope of the linked declaration. |
| [lakefile.toml](../lakefile.toml) | Support | Defines the Lean libraries, CompCert4Lean dependency, default build and test executable. |
| [lake-manifest.json](../lake-manifest.json) | Support | Locks the resolved CompCert4Lean dependency. Reproducing a claim requires the same dependency revision or a new proof build. |
| [lean-toolchain](../lean-toolchain) | Support | Pins Lean 4.37.0-rc2 for elaboration and kernel checking. A toolchain pin does not certify the application. |
| [test.lean](../test.lean) | Support | [`runAll`](../test.lean#L9) · Imports six suites, runs five runtime tests and stops on a failing return code. The Lean kernel checks declarations during elaboration. |
| [.gitignore](../.gitignore) | Support | Excludes the Lake build and dependency directory. Generated objects and dependency checkouts are outside this file census. |
| [lean_c.code-workspace](../lean_c.code-workspace) | Support | Opens the repository as a single editor folder. No role in formation or checking. |

### Intent, plans and records

| File | Role | Purpose and contribution to the guarantee |
|---|---|---|
| [doc/lean_review.html](lean_review.html) | Guide | Filter by layer and recommendation or search the Lean snapshot by file, declaration, constructor or contract. Open locally in a browser. |
| [doc/removal_review.md](removal_review.md) | Guide | Retired modules, migration paths and preserved tests. |
| [doc/rocq_lessons.md](rocq_lessons.md) | Guide | Records the contracts in the 35 removed units and identifies the combined allocation theorem still required in Lean. |
| [doc/ideas.md](ideas.md) | Guide | Defines construction first, reusable lowering second, typed identity and proof obligations. Use as the normative statement of intent. |
| [doc/expression_hardening.md](expression_hardening.md) | Guide | Records the eight expression milestones, candidate bypasses, migration and acceptance criteria. Compare the supported domain to the desired public constructors. |
| [doc/roadmap.md](roadmap.md) | Guide | Orders type, expression, statement, function, module and program work. Later stages must preserve evidence established earlier. |
| [doc/modules.md](modules.md) | Guide | Maps groups of modules to responsibilities. This audit adds a per-file account of exactly where evidence is required. |
| [doc/program_as_proof_audit.md](program_as_proof_audit.md) | Guide | This inventory records the proof obligations, reusable fragments and possible duplication. Refresh it when moving a constructor or changing its premises. |
| [doc/allocation_contract.md](allocation_contract.md) | Guide | Describes computed allocation requests, liveness, source costs and correspondence to memory behavior. Use when reviewing heap transitions. |
| [doc/complexity_extensibility.md](complexity_extensibility.md) | Guide | Explains independent source complexity, extra resources and publication requirements. Differentiates existing mechanisms from research goals. |
| [doc/clight.md](clight.md) | Guide | Documents verified target fragments, selected architecture and the remaining C printer obligations. |
| [doc/scoped_allocation.md](scoped_allocation.md) | Legacy | Records the hosted interpreter experiment, how to reproduce it and what its theorem establishes. Keep distinct from target-language correctness. |
| [doc/complexity_proposal.md](complexity_proposal.md) | Legacy | Historical motivation for resource axes, classes and combination. Compare old qualitative assumptions with the current Bridge results. |
| [doc/implementation_plan.md](implementation_plan.md) | Legacy | Original complexity task graph and interface plan. Useful for reconstructing design history. Current Lean declarations determine what was implemented. |
| [doc/implementation_plan_literals_expr.md](implementation_plan_literals_expr.md) | Legacy | Earlier literals and expressions plan with historical interfaces. Avoid using those signatures as the current public contract. |
| [doc/next_task.md](next_task.md) | Legacy | Records P0 and P1 work on costs, linking and prototype output. Its completion criteria predate the present expression guarantee. |
| [doc/next_step.md](next_step.md) | Legacy | Records P2 implementation decisions and tasks. Interpret as history when replacing earlier workarounds. |
| [doc/stdlib_friction.md](stdlib_friction.md) | Legacy | Lists problems encountered by the library pilot and past fixes. References to string-based call constructors are stale under the typed context design. |

## Reproducing the counterexamples

The following is one Lean file checked with the project toolchain. Save the block to a temporary Lean file and run `lake env lean` on it from the project root after building the imports. It uses the project’s ordinary instances for the division and program examples. The local statement instance illustrates what an extension is permitted to declare.

```lean
import LeanC.Program
import LeanC.Native.Certificate
import Examples.AllocationOperands
import Examples.NativeControl
import Examples.SourceObjects
import Examples.SourceCall
import Examples.SourceScalar

open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Audit

-- A statement instance can exist even if its declared proposition is false.
inductive EmptyClaim where | mk
local instance : CStatement DraftCtx EmptyClaim where
  isStatementSound := False
example : ¬ CStatement.isStatementSound DraftCtx (α := EmptyClaim) := id

def bad : CExpr DraftCtx CInt32Type :=
  .binop CDivOp.div (.lit (.intLit .I32 true 1 rfl) rfl)
                    (.lit (.intLit .I32 true 0 rfl) rfl)

abbrev limits := ((ScopedDraft.empty []).requiring (.time TimeComplexity_O1)).requiring
  (.memory MemoryComplexity_O1)

theorem undefinedAt (env : I32Bindings DraftCtx) (v : Int) :
    ¬ I32EvaluatesIn env bad v := by
  intro h
  have impossible := h.agrees
  change (none : Option Int) = some v at impossible
  cases impossible

theorem rejected {I : Type u} (env : I → I32Bindings DraftCtx) (f : I → Int) :
    ¬ bad.DefinedI32 limits env f := by
  intro h
  obtain ⟨i⟩ := h.domain
  exact undefinedAt _ _ (h.value i)

-- Resource bounds alone hold for this expression.
example : CExpr.ResourceProof limits bad := sourceResources

theorem noBody : ¬ Nonempty (CFunc.Body.{u} [] bad) :=
  Examples.BodyAdmission.bad_rejected

theorem refused : ¬ ProgramMeetsSpec Examples.BodyAdmission.invalid :=
  Examples.BodyAdmission.no_program

-- Membership still holds, but no Clight expression can carry this certificate.
theorem member : I32.Admitted bad := ⟨.div (.literal 1 rfl) (.literal 0 rfl), rfl⟩

theorem noCode {I : Type u} (ctx : DraftCtx) (env : I → I32Bindings DraftCtx) (f : I → Int) :
    ¬ ∃ code, I32Correct ctx bad env f code := by
  rintro ⟨_,h⟩
  obtain ⟨i⟩ := h.defined.domain
  exact undefinedAt _ _ (h.defined.value i)

section
open Examples.CopyIndex.Mixed LeanC.Native.Static LeanC.Clight.IntegerModel

-- Keep argument positions and casts fixed. Change only which call runs first.
theorem orderSensitive :
    let s := element Examples.CopyIndex.lit.source
    let first := Examples.CopyIndex.advance.run s
    let second := finish.run first.1
    let early := finish.run s
    let late := Examples.CopyIndex.advance.run early.1
    convertInt .u8 first.2 + convertInt .u16 second.2 = 2 ∧
    convertInt .u8 late.2 + convertInt .u16 early.2 = 0 ∧
    second.1 Examples.CopyIndex.dst = 2 ∧ late.1 Examples.CopyIndex.dst = 0 := by
  decide +kernel

end

section
open Examples.NativeScalar Examples.NativeScalar.MixedFrame

-- No constant result can be attached to this same term and input family.
theorem nonconstant (z : Int) :
    ¬ ∃ b : ScalarDecl.Body decls (.integer (.fixed .s32)) id (fun _ => z),
        b.term = body.term := by
  rintro ⟨b, same⟩
  have all (i : Inputs) : z = result i := by
    apply (body.evaluates_iff i z).mp
    rw [← same]
    exact b.evaluates i
  have h := (all (tuple 0x3f000000 1 0x4000000000000000 0)).symm.trans
    (all (tuple 0x7fc00001 1 0x4000000000000000 0))
  rw [finite, unordered] at h
  contradiction

-- The expression fits. The complete return still needs one more unit.
theorem missingReturn :
    body.Prepared (MixedFrame.limits 10 4) ∧ ¬ body.Prepared (MixedFrame.limits 10 4).forReturn ∧
      ¬ body.Prepared (MixedFrame.limits 11 3).forReturn := by
  refine ⟨body.prepare _, ?_⟩
  rw [admission, admission]
  decide

end

section
open Examples.NativeScalar.Registry.Floating.Mixed
open Examples.NativeScalar

-- The last formal does not occur in the comparison, yet replacing
-- its input with zero would break the required tuple equality.
theorem wrongLastArgument :
    MixedFrame.tuple 0xbf800000 37 0x4042800000000000 0 ≠
      CExpr.ComputesScalar.scalarOperands (ds := MixedFrame.decls) (args 42 4 15) () := by
  rw [values.1]
  intro eq
  have last := congrFun eq (3 : Fin MixedFrame.decls.length)
  exact (by decide : (0 : Int) ≠ 37) (congrArg Subtype.val last)

-- Time and cells suffice, but the context requires a third resource.
theorem missingDispatch :
    ¬ (comparison 42 4 14).Prepared := by
  rw [admission]
  decide

end

#print axioms wrongLastArgument
#print axioms missingDispatch
#print axioms nonconstant
#print axioms missingReturn
#print axioms orderSensitive

#print axioms rejected
#print axioms noBody
#print axioms refused
#print axioms Examples.BodyAdmission.skipped_exact
#print axioms noCode

end Audit
```

The [mixed comparison](../Examples/SourceScalar.lean#L242) evaluates to one for a finite input and zero for a NaN input. `nonconstant` proves that no checked body can attach a constant result to this term on the same input family. `missingReturn` rejects an insufficient work limit even though the expression fits. It also rejects a budget that omits the unused parameter. Both arguments use only the source definitions.

For the [registered mixed call](clight.md#registered-calls-with-mixed-scalar-arguments), `wrongLastArgument` rules out claiming a different argument tuple even when the difference has no effect on the return value. `missingDispatch` rejects the same source computation with enough time and cells but one fewer allowed dispatch or return. Both judgments are checked before lowering.

Lean proves `rejected` and `noCode` for the signed family. [`no_zero_divisor`](../Examples/AllocationOperands.lean#L222) covers every current body constructor for division or remainder with a literal integer zero at the root. The proof inspects the existing evaluation evidence. It adds no syntactic filter to construction. `noBody` specializes that result and `refused` rules out using the cost-only registry to obtain a program proof.

[`skipped_exact`](../Examples/NativeControl.lean#L121) establishes the actual Clight result zero for `0 && (1 / 0)`, one test, the final assignment, unchanged memory and an empty trace.

The [registered two-write example](../Examples/SourceObjects.lean#L254) has a [Clight program](../Examples/NativeArrayAfter.lean#L126). A future printer must preserve both stores and the return value.
