# Machine-checked Clight arithmetic and allocation

LeanC lowers an admitted source construction to Clight using the pinned x86-64 semantics in Lean. See the [program and printer review](program_as_proof_audit.md#carrying-the-program-proof-to-c) for the proof obligations at each step and the [Rocq review](rocq_lessons.md) for historical AArch64 guarantees.

## Clight in the Lean kernel

CompCert4Lean ports the CompCert 3.17 compiler core to Lean 4. At revision `7bf26a4`, the port defines Clight expressions, lvalues, small-step execution, CompCert memory, traces, external-call contracts and bit-field loads and stores. These definitions suffice as the target semantics for the eight expression milestones on x86-64. LeanC can return the port’s AST paired with a proof relating its execution directly to the original `CExpr`. A client can use that proof without a Rocq import or a serialized expression on this path. [Port paper, November 2026](https://arxiv.org/abs/2611.21084) · [Clight semantics](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/Cfrontend/Clight.lean) · [Scalar and bit-field operations](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/Cfrontend/Cop.lean)

The upstream CI for this revision built the library and checked 83,132 declarations across 191 modules for admitted proofs. The compiler theorem `transf_c_program_correct` covers successful compilation from typed CompCert C to x86-64 assembly under its stated certificates and external-call semantics. Its statement starts at `Csyntax.program`. For a future assembly claim starting at our directly constructed `Clight.program`, compose the compiler passes beginning at `transf_clight_program` and apply that result to the actual artifact. Exact transition counts and allocation bounds need their own proofs on the executions they describe. [CI run](https://github.com/fanlong/compcert4lean/actions/runs/48772630055) · [Compiler and theorem](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/Driver/Compiler.lean) · [Counted steps](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/Common/Smallstep.lean)

The repository pins Lean 4.37.0-rc2 and the full CompCert4Lean revision in [Lake](../lakefile.toml). The native verification target is x86-64 Linux with a 32-bit `int` and 64-bit pointers. Clight is a formal language within the compiler. Its expressions are pure and its statements sequence effects such as calls. A Clight result is a guarantee about this target and AST. An implementation of the source text printer, a parser, assembly emission and a particular runtime each need an appropriate connection before extending that guarantee.

### What the native constructors prove

- [`I32.reify_iff`](../LeanC/Clight.lean) relates the original scoped `CExpr` to the scalar tree on every input, including undefined ones. Structural evidence `I32.Admitted` restricts the operators to the built-ins. Every `I32EvaluatesIn` derivation supplies that evidence.
- [`certifyI32` and `certifyScalar`](../LeanC/Native/Certificate.lean) require inhabited input domains and source resource proofs. The former takes `source.DefinedI32 ctx bindings result`. The latter takes a `CheckedScalar` and a `CExpr.ResourceProof` for its actual expression. [`ScalarEval.inScope`](../LeanC/Clight/Scalar.lean) proves that entries outside the declaration list are irrelevant. [`ScalarCorrect.implements`](../LeanC/Native/Construction.lean) constructs a finite matching state and proves silent assignment for every matching state. [`lower_correct`](../LeanC/Native/Scalar.lean) proves exact evaluation in CompCert4Lean. The source excludes signed overflow even when the machine operation would wrap.
- [`scalar_certifiable_iff`](../LeanC/Native/Coverage.lean) characterizes exactly when I32/U8 code has a certificate. The context must accept the expression and one tree must satisfy the source evaluations for all inputs of a nonempty domain. `ScalarCorrect.covered` adds entry witnesses and requires the target laws for the selected context. [The byte assignment](../Examples/NativeAllocation.lean) uses this delivery proof.
- [`lowerIntegerWith`](../LeanC/Native/Scalar.lean) builds Clight operations for both the small I32/U8 language and the full fixed-width integer language. [`Tree.toInteger`](../LeanC/Clight/IntegerModel.lean) preserves the small tree’s result kind and explicit casts. Byte addition still relies on implicit promotion. The [proof comparisons](program_as_proof_audit.md#which-files-duplicate-lowering) distinguish sharing this compiler from rebuilding the source through different constructors.
- [`certifyInteger`](../LeanC/Native/ScalarExpr.lean) specializes the prepared scalar certificate to `CheckedInteger.scalar`. The [integer proof](../LeanC/Native/Integer.lean) uses the existing `IntegerTerm.expr` and `IntegerTerm.Evaluates`. Its proof identifies the exact returned Clight AST, root type, mathematical result, register representation and unique target evaluation. [`int_cast` and `common_values`](../LeanC/Native/IntegerValues.lean) prove casts and usual arithmetic conversions for all 64 operand-type pairs. This interface encodes character bytes explicitly as U8. A plain `char` in separately printed C would need its own signedness justification.
- The integer induction composes [arithmetic](../LeanC/Native/IntegerArithmetic.lean), [division and remainder](../LeanC/Native/IntegerDivision.lean), [comparisons](../LeanC/Native/IntegerComparison.lean), [unary and bitwise operators](../LeanC/Native/IntegerBits.lean) and [shifts](../LeanC/Native/IntegerShift.lean). The source checks the quotient domain even for remainder. For a shift, the bound refers to the promoted left width, independently of the count register. Right shift of a negative signed value follows this target’s arithmetic shift rule.
- [`certifyFloatLiteral`](../LeanC/Native/ScalarExpr.lean) specializes the prepared scalar certificate to `FloatLiteral.checked`. `certified_literal_bits` identifies the exact bit vector in the returned expression. [`float_literal_coverage`](../LeanC/Native/FloatLiteral.lean) covers the original `CExpr.lit (.floatBits …)` and every 32- or 64-bit payload. An evaluation exists exactly for the value with those bits in the declared format. The proof uses bit observations, so it preserves the sign of zero and the sign, signaling bit and payload of a NaN. The scalar proof below uses this representation for arithmetic and conversions.
- [`decoded_class`](../LeanC/Native/FloatDecode.lean) identifies the port’s Flocq fields with LeanC’s floating-point decoder. [`FloatCode`](../LeanC/Native/FloatUnary.lean) is indexed by the existing `CheckedScalarExpr`. Its constructors accept an exact literal or a certified operand. Unary minus toggles exactly the sign bit. Logical negation yields signed I32 one for both zeros and zero for every other bit pattern. The [comparison law](../LeanC/Native/FloatComparison.lean) covers all six comparisons, including unordered NaNs. [`FloatCode.compareMixed`](../LeanC/Native/FloatFormat.lean) inserts certified casts to the common precision for either order of operands. Import `LeanC.Native.FloatFormat` for `FloatCode.compare` and `FloatCode.castSame`. They specialize the general rules to equal formats. Lean infers the format from the operands. Explicit named arguments for this format now use `src` in place of `fmt`.
- [`FloatCode.cast`](../LeanC/Native/FloatFormat.lean) preserves the bits of a same-format operand. `FloatFields.converted` proves agreement with the source for every F32 → F64 and F64 → F32 bit pattern, including subnormals, signed zeros and infinities. A format change [quiets a signaling NaN](../LeanC/Native/FloatNaN.lean), preserves its sign and shifts the payload to the destination width on x86-64.
- [`certifyFloat`](../LeanC/Native/ScalarExpr.lean) specializes the same certificate to `CheckedFloat.scalar`. For conversions, [`lowerFloat`](../LeanC/Native/FloatFromInteger.lean) lowers the original integer subtree with `lowerInteger`, then emits a Clight cast to F32 or F64. [`normalize_eq`](../LeanC/Native/FloatRound.lean) relates LeanC’s nearest-even rule to the port’s Flocq normalization for arbitrary dyadic inputs. [`normalized_bits`](../LeanC/Native/FloatEncode.lean) proves that storing its output in the bit-vector carrier preserves the decoded fields. [`integer_round`](../LeanC/Native/FloatIntegerRound.lean) identifies both those fields and the rounded mathematical integer for all magnitudes below 2⁶⁴, including a carry to 2⁶⁴ itself. `ScalarIntegerCode.toFloat` also accepts earlier scalar results such as comparisons and truncations.
- [`FloatCode.cast_evaluation`](../LeanC/Native/FloatToInteger.lean) proves that a Clight cast to any fixed-width integer has a derivation exactly when the source conversion succeeds, and identifies the returned value. `FloatCode.toInteger` takes the existing proof for all admitted inputs. `FloatCode.toIntegerExact` derives the ordinary cast premise from the source’s truncation and destination-range proofs. It reuses the same code and evaluation theorem. [Lean comparisons and counterexample](program_as_proof_audit.md#which-files-duplicate-lowering) `ScalarIntegerCode.correct` recovers the source judgment, type, range, result and unique Clight evaluation. See [floating-to-integer casts](#floating-to-integer-casts) for the target’s register and narrowing rules.
- [`certifyScalarExpr`](../LeanC/Native/ScalarExpr.lean) takes an x86-64 `CheckedScalarExpr` with the default empty parameter list and its `Prepared` proof. For explicit scalar parameters use [function delivery](#mixed-scalar-parameters). Its result retains that proof, equality with the structural lowering and `ScalarExprCorrect` for the original `CExpr` and result function on the declared slots. [`scalar_expr_coverage`](../LeanC/Native/Coverage.lean) characterizes admission in both directions. It requires a nonempty domain, accepted costs and one matching scalar term that computes the specified result for every input. It supplies a finite environment even if the mathematical lookup has infinite support. For every supported target resource context the delivered assignment stores that same AST at the first temporary beyond the scope. `scalar_expr_exact` proves the unique value by induction, including nested conversions and arithmetic. `ScalarExprCorrect.execute` also proves that storing the value in a temporary takes one silent Clight step and preserves memory.
- [`scalar_domain_exact`](../LeanC/Native/ScalarDomain.lean) works even on terms with failed casts. Given a matching environment and defined leaves, a Clight evaluation exists with value `v` exactly when a source derivation gives a result represented by `v`. The leaves must be defined because Clight can wrap an overflowing signed integer operation that the source excludes. `scalar_inputs_ready` derives this premise for every checked input.
- The [mixed-precision example](../Examples/NativeScalar.lean) computes `((float)(n % 2) + 1.0) / 2.0f` for a U64 temporary. The two operations widen a different operand each time. `mixed_exact` proves the result bits of 0.5 on even inputs and 1.0 on odd ones for every matching environment and memory.
- `ExactValue.step_set` proves that consuming such a result in an assignment to a temporary takes one `Clight.step1` transition, with an empty trace and unchanged memory. Both count and converted byte in the [allocation example](../Examples/NativeAllocation.lean) now have this native expression guarantee. The [combined allocation contract](rocq_lessons.md#the-combined-claim-to-recover-in-lean) remains open in Lean.
- [`Control.certify`](../LeanC/Native/ControlConstruction.lean) takes the original fixed-width integer expression’s prepared source contract. It requires definedness for every input, an inhabited domain and the context's resource proof. It selects the first temporary beyond the declared slots. [`Control.emit_correct`](../LeanC/Native/Control.lean) is the reusable structural rule for subexpressions. Its source judgment evaluates only the chosen paths of nested `?:`, `&&` and `||`. The lowering passes the chosen value to the enclosing code. Each test takes one transition, including normalization of a selected logical right operand, followed by one final assignment to a fresh result slot. All source bindings and memory survive. [`Silent.exact`](../LeanC/Native/Steps.lean) turns proof of a unique, enabled transition at every step into an equivalence for CompCert4Lean’s counted `starN` relation. These counts measure Clight transitions. Machine instruction counts and CPU time are separate claims.
- `Control.select` uses the common integer type, so two byte arms yield I32 and an S64/U64 pair yields U64. Only the selected arm executes its conversion. For mixed logical operands, `logicalAnd` and `logicalOr` use explicit U64 casts to fit the homogeneous binary syntax. Lean proves these preserve the zero test for every signed and unsigned input. The result is signed I32 zero or one.
- [`certifyBranchIn`](../LeanC/Native/CertifiedBranch.lean) lowers `CExpr.tern` with an integer guard and certified arms of the same promoted integer type. Each arm can have its own input domain, memory requirements and effects. The contract gives the result in the common destination and the selected arm's full postcondition. [`Examples.NativeBranch.skipped`](../Examples/NativeBranch.lean) proves `flag ? *ptr : -1` with a zero flag in any memory, even with the pointer slot absent. Both paths take at most two transitions and add zero live bytes.
- The [source construction](../Examples/AllocationOperands.lean) admits guarded division and rules out the unguarded quotient for inputs from 0 through 2147483647. It derives two units of work on the skipped path and five on the other path. The [guarded division proof](../Examples/NativeControl.lean) concerns the actual statement delivered from that construction. At zero, `n && (n / n)` skips the division and yields 0 in two steps. Otherwise it yields 1 in three steps. Both results hold for all matching initial states. The same file proves guarded division on the full U64 domain, signed 64-bit short-circuiting with a nonzero high word, byte promotion and exact execution of `n ? n : (int64_t)-1` for U64 input. This last expression returns the original nonzero input or the maximum U64 at zero in two steps.

- [`certifyLocalAddress`](../LeanC/Native/LocalAddress.lean) uses the client's existing `LocalObjectRef` to return a Clight lvalue and address paired with a proof of scalar layout, fresh storage, unique location and permission revocation. See [addressable locals](#addressable-locals).

- [`certifyPath`](../LeanC/Native/NestedFields.lean) lowers an existing `LocalSelection` using its original `MemberEncodings`. [`declarations_ordered`](../LeanC/Native/CompositeOrder.lean) derives dependency order even with shared nested types. [`declarations_iff`](../LeanC/Native/CompositeRegistration.lean) proves that CompCert registration succeeds exactly when distinct collected definitions have unique tags. The certificate contains the computed environment, exact local field code and computed byte and bit coordinates. [`PathCorrect.live`](../LeanC/Native/FieldStorage.lean) proves the live byte range and its revocation under frame allocation. [Nested example](../Examples/NativeComposite.lean)
- [`certifyFieldReadIn`](../LeanC/Native/CertifiedField.lean) returns the actual `Sset` statement and proves the value of every admitted nonvolatile nested scalar or bit-field read, including read-back from the temporary. [Initialization and execution](#reading-initialized-fields)
- [`certifyBitUpdateIn`](../LeanC/Native/CertifiedUpdate.lean) proves the actual `Sassign` statement for a checked integer and a writable nonvolatile packed field. [Assignment and readback](#writing-a-packed-field)
- [`certifyStaticIn` and `certifyStaticIndexIn`](../LeanC/Native/CertifiedStatic.lean) use the original static literal and index. Lean proves global memory contents, exact reads, the initializer size and the additional cost of evaluation. [Static strings and integer tables](#static-strings-and-integer-tables)
- [`certifyComputedIndexIn`](../LeanC/Native/CertifiedComputedIndex.lean) consumes an input-dependent integer expression in the array load. [Computed indexing](#computed-indexing)
- [Heap certificates](#dynamic-storage-and-pointer-access) connect live allocation generations to initialized scalar pointer reads and scalar stores. The proof includes actual allocator calls and their resource bounds.
- [Volatile scalar globals](#volatile-scalar-globals) use CompCert's event semantics. A fixed program includes initialization, a conditional input, a narrowing output and return.
- [Certified expression resources](../LeanC/Native/CertifiedExpression.lean) include transition count, peak and retained bytes, and every additional resource selected by the context. [Scope and extension requirements](complexity_extensibility.md#resources-at-expression-construction)

The [assumption check](../Clight/CompCert4LeanProbe.lean) reports only `propext`, `Classical.choice` and `Quot.sound` for the native certificates, their coverage and execution theorems and their example clients. The normalization certificates used by the port’s Clight relation are supplied by proved instances. All the native proofs above build without the Rocq sources. No proof in this chain assumes that an external evaluator interprets a serialized word correctly.

### What a guarded expression proves

In `n && (n / n)`, the denominator must be nonzero exactly when the division runs. The [U64 construction](../Examples/SourceObjects.lean#L17) uses the existing checked variable, restricted to the inputs selected by the guard.

```lean
def nonzero := input.atInputs (fun i : {i : Input // i.val ≠ 0} => i.val)
def quotient := nonzero.dividePromoted .quotient nonzero
  (fun i => ⟨i.property,fun eq => (i.property eq).elim⟩)

abbrev division := (Control.Computes.integer input).land (.integer quotient)
```

The first mathematical premise follows from the subtype. The second excludes the exceptional division at the lower bound, which is zero for U64. [`dividePromoted`](../LeanC/Clight/Integer.lean#L326) also checks that the operands already have a promoted type. General division calls that same constructor after performing the usual conversions.

[`Control.Computes`](../LeanC/ControlConstruction.lean#L112) abbreviates the existing evaluation judgment over the input family. Its indices determine the original expression, control term, result and test count. [`land`](../LeanC/ControlConstruction.lean#L206) restricts the right operand to nonzero inputs. [`lor`](../LeanC/ControlConstruction.lean#L220) requires that operand at zero. [`select`](../LeanC/ControlConstruction.lean#L184) puts the common-type conversions inside the selected arms. [The floating rule](../LeanC/FloatControl.lean#L218) uses the source classification of the guard, including the two signed zeros and NaNs.

The [integer](../LeanC/Control.lean#L304) and [floating](../LeanC/FloatControl.lean#L265) determinism proofs apply to a fixed control term and environment. Each defined input selects one result. Its [integer](../LeanC/ControlConstruction.lean#L310) or [floating](../LeanC/FloatControl.lean#L281) path has one work charge at all sizes and uses zero scratch cells in this pure fragment. The worked [signed example](../Examples/AllocationOperands.lean#L88) costs two units when the guard skips the division and five when it executes. A requested limit still applies to the source bound for the complete expression.

**When delivery exists.** For any original expression of the appropriate result type, [`control_coverage`](../LeanC/Native/Coverage.lean#L276) and [`float_control_coverage`](../LeanC/Native/Coverage.lean#L320) characterize this route by three source conditions.

1. The whole input type is inhabited.
2. The source context admits the original expression, including its additional requirements.
3. One structural witness for that expression evaluates to the specified result for every input. A branch needs a value only when selected.

For every supported target resource context the library supplies matching states and the same Clight statement. For every matching state the proof identifies the selected expression and its Clight type, proves its value and follows the silent steps to the assignment. The result is stored beyond the input scope, with input slots and memory preserved. The returned [`Delivered`](../LeanC/Native/CertifiedLimits.lean#L147) proof carries the original admission, state witnesses, source bounds and execution guarantees under the requested target limits.

**Failures checked in Lean.** [Changing `&&` to `||`](../Examples/SourceObjects.lean#L81) makes the quotient run at zero. No result function or resource allowance admits that construction on all U64 inputs. In [a second example](../Examples/SourceObjects.lean#L39), a constant high word always skips the division by zero. The enclosing [Clight statement succeeds](../Examples/NativeControl.lean#L103). The unreachable operand [cannot be prepared on its own](../Examples/SourceObjects.lean#L53). [Restricting a valid certificate to the empty branch](../Examples/NativeControl.lean#L97) cannot yield a delivery either.

These theorems concern pure integer and floating results in temporary slots. Calls, volatile effects and memory updates require their respective effect and state proofs. The result concerns the actual Clight statement and makes no claim about subsequent printing.

### Floating arithmetic on the selected architecture

[`FloatTarget`](../LeanC/Clight/ScalarModel.lean) indexes the source evaluator and [checked scalar expressions](../LeanC/Clight/ScalarExpr.lean). The default is `.x86_64`. The source model also supports `.aarch64` when lifting integer or floating leaves through `.scalar .aarch64`. Every subsequent constructor preserves that index, so two targets cannot mix in a proof.

Lean relates the integer significands and exponents in the source to the unpacked floating model used by CompCert4Lean. [Unpacking](../LeanC/Native/FloatUnpack.lean) handles all non-NaN input patterns. [Residual bits](../LeanC/Native/FloatResidual.lean) account for both the discarded bits and any remainder from division, including the distinction between an exact tie and a value just above halfway. [Rounding](../LeanC/Native/FloatModelRound.lean) and [packing](../LeanC/Native/FloatPack.lean) cover carry, subnormals, signed zero and overflow to infinity. [All four operations](../LeanC/Native/FloatOperations.lean) use these results. [`binary_nan`](../LeanC/Native/FloatBinaryNaN.lean) covers input payloads and invalid operations. [`float_arithmetic` and `float_division`](../LeanC/Native/FloatArithmetic.lean) connect the resulting bits to Clight’s `sem_binary_operation`.

The port defines the x86-64 floating-point NaN selection rule, which picks the first candidate. Our AArch64 rule gives signaling NaNs priority. For example, subtracting the signaling F32 NaN `0xff800002` from the quiet NaN `0x7fc00001` gives `0x7fc00001` on x86-64 and `0xffc00002` in the [AArch64 source model](../LeanC/Clight/ScalarModel.lean). For invalid operations with no NaN operand, F64 zero divided by zero gives `0xfff8000000000000` on x86-64 and `0x7ff8000000000000` on AArch64. A claim of correspondence with upstream Rocq semantics would still need a proof of that correspondence. [Port target configuration](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/X86_64/Archi.lean)

## Output after Clight

**Required printer theorem.** The [six-function image](#six-function-library-image) meets this requirement for a restricted direct reader. General coverage remains open. Fix the target, C dialect, preprocessing and header environment, parser, type checker and translation to CompCert4Lean Clight. Call this entire front end `readC`. State the supported subset of delivered Clight programs independently of whether printing succeeds. For each program `P` in that subset and its proved contract `G`, establish

```text
Verified(P, G) ∧ PrintableClight(P) →
  ∃ text Q, printC(P) = ok text ∧ readC(text) = ok Q ∧ Verified(Q, G)
```

These names specify the general goal. The theorem must apply to the actual output bytes and consume them completely. A proof conditional on a successful round trip would allow a printer that always fails. A checker can establish preservation for individual outputs, with a separate coverage proof for the advertised subset.

* Exact recovery of `P` lets the library transport the proof by equality. For changed identifiers or temporaries, prove the correspondence of bindings, public symbols, entry point, layouts, initial data and states. Transport the observations and every promised bound. For example, a change in statement count may invalidate a transition bound even if the return value is unchanged.
* For a semantic proof, cover every admitted input, establish initialization and safety, and show every execution of `Q` respects the promised result, memory relation, trace and progress or termination of `P`. Preserve any promised converse as well. Keep the separately proved LeanC work and storage model tied to the same computation.
* Preserve integer widths, signedness, casts, floating observations and sequenced effects. Retain the saved temporaries in the [ordered argument example](program_as_proof_audit.md#which-order-does-the-printer-preserve). Test the [two entry slots](../Examples/NativeControl.lean#L166) whose observable returns differ.
* State any trusted front-end components. Recovery of verified Clight under this front end gives the requested Clight check. Claims about all C implementations or machine execution require their own semantics and proofs.

The [retired output paths](removal_review.md) bypassed the delivered Clight program. One discarded entry results. The [hosted allocation experiment](scoped_allocation.md) used a separate decoder and interpreter.

The first artifact is the Clight AST with its proof. The [pinned CompCert4Lean driver](https://github.com/fanlong/compcert4lean/blob/7bf26a4c66bd06d91c8dae9256e02415c7925c68/CompCert4Lean/Driver/Compiler.lean) exposes `transf_clight_program` from a Clight program to a result containing assembly or a compilation error. Its `print_Clight` hook returns unit. The [port's compiler description](https://github.com/fanlong/compcert4lean) distinguishes executable support from the remaining proof work. To claim a guarantee for machine code, review the pass proofs and the assembler, linker and runtime assumptions.

[CompCert's `-dclight`](https://compcert.org/man/manual003.html) produces a C-like intermediate listing. [CertiRocq](https://zoep.github.io/blog/2026/12/04/certirocq-verified-compiler/) generates C files from Clight with an OCaml printer outside its proof. Both can inform formatting choices. Neither provides the Lean theorem above. A route through Rocq would also require a proof relating the Lean and Rocq trees and their semantics.

### Six-function library image

[MemoryLibrary.delivery](../LeanC/Printer/MemoryDelivery.lean) covers the [linked memory library and record consumer](roadmap.md#five-byte-operations-and-a-record-consumer). Its coverage predicate identifies the admitted image independently of the printer. The [source proof](../LeanC/Contract/MemoryModule.lean) checks the registry, behavioral contracts, caller admission and resources. The [implementation proof](../LeanC/Native/MemoryDelivery.lean) establishes initialization, public typed lookup, and the six call guarantees. Its refinement theorem relates each client return to a source execution, including the same final memory contents. The observed Clight trace is externally silent. The source log of search and write events is a separate observation.

[The printer](../LeanC/Printer/Library.lean) traverses the delivered definitions in order. The interface supplies spellings, parameter and local read-only qualifications. A compound block delimits each pair of sequential statements. The [Lean reader](../LeanC/Printer/LibraryReader.lean) consumes the entire UTF-8 file, parses the declarations and fully parenthesized expressions, checks references and direct calls against the preceding declarations and constructs Clight directly. Parameters remain addressable and unaddressed locals become temporaries. The last public symbol is the designated client. This is a library translation unit with no hosted startup.

The specified front end uses the x86-64 CompCert4Lean target, C11, eight-bit bytes, signed 32-bit `int`, LP64 and a `<stddef.h>` environment defining `size_t` as unsigned long. It assumes ASCII-compatible UTF-8 and no other preprocessing changes to the emitted tokens. The [kernel proof](../LeanC/Printer/MemoryLibrary.lean) recovers the entire delivered program by equality. This preserves the call proofs and their bounds. The theorem is specific to this front end and image. Equivalence to the pinned `SimplExpr` translation, a production compiler, arbitrary ISO C implementations and machine timing remain outside the proof.

The [snapshot test](../Tests/TestPrinterMemorySnapshot.lean) compares the file in the repository with the verified bytes. Run the following commands from the repository root to reproduce the output and compare its behavior with the host library.

```sh
lake build
lake env lean --run Tests/TestPrinterMemoryLibrary.lean > /tmp/leanc-memory.c
cmp Examples/MemoryLibrary.c /tmp/leanc-memory.c
cc -std=c11 -pedantic-errors -Wall -Wextra -Werror -O2 /tmp/leanc-memory.c scripts/check_memory_library.c -o /tmp/leanc-check
/tmp/leanc-check
```

### First printer input

The [source test](../Tests/TestProgram.lean) already proves admission for `1 + 2` and rejects zero work. The following independent Lean check uses [`ClosedExpressions.deliver`](../LeanC/Native/StaticConstruction.lean#L2272) to obtain a whole program from that same construction. After `lake build`, save the block in a temporary Lean file and check it with `lake env lean`.

```lean
import Tests.TestProgram
import LeanC.Native.StaticConstruction

open LeanC TestProgram
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem closed : demoProg.ClosedExpressions (.signed demoReady) :=
  demoProg.prepareExpressions (.signed demoReady)

def delivered := closed.deliver

example : closed.result () = 3 := rfl
example : closed.Implements delivered.val := delivered.property

open LeanC.Native

example : delivered.val.prog_defs =
    [(delivered.val.prog_main, .Gfun (.Internal (Main.functionOf []
      (.Sreturn (some (.Ebinop .Oadd (integerLiteral .s32 1)
        (integerLiteral .s32 2) (intType .s32)))))))] := rfl

open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)

example (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state delivered.val s ∧
      starN (step1 xi) (globalenv delivered.val) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = Native.word 3 :=
  delivered.property.returns_iff () xi tr r
```

The printer input is `delivered.val`. Its sole definition is the selected entry. It returns the signed addition directly, with no arguments, locals or temporaries. Keep `delivered.property` as the evidence about that program, including initialization and execution from every initial state. The last check isolates the exact terminating result and trace. A C wrapper that discards the addition and returns 0 would fail it.

**Experimental C11 output.** [The domain](../LeanC/Printer/Signed.lean) fixes a single public `int main(void)` with the default calling convention, empty layouts and a direct return. The entry identifier is `poolId 0 0`. Every literal and intermediate sum must fit a signed 32-bit integer. The grammar also supports casts to that type. The target is the pinned x86-64 Linux model. [The printer](../LeanC/Printer/Closed.lean) selects the definition by `prog_main` and emits its expression with explicit parentheses. It spells the minimum as `(-2147483647 - 1)` to stay within representable positive decimal tokens.

After `lake build`, regenerate [the example](../Examples/PrinterDemo.c) with

```sh
lake env lean --run Tests/TestPrinterBytes.lean > Examples/PrinterDemo.c
```

**What the bytes prove.** `File.recovery` retains the original implementation proof and establishes full consumption of the emitted UTF-8 file by `readTyped`. This restricted grammar fixes whitespace, has no headers, macros or directives, and assigns the sole identifier `main` its entry binding. It reconstructs typed CompCert C expressions from the text. `readC` then runs the pinned `SimplExpr` for any fresh identifier context. [The tests](../Tests/TestPrinterBytes.lean) include nested addition at the signed minimum, reject trailing text and prove that replacing the return with zero fails the demo's result requirement at every cap.

**Where preservation fails.** [Translation](../LeanC/Printer/Translation.lean) inserts `Ssequence Sskip` around the return. Entering the sequence and resuming after the skip each cost one transition. [Execution](../LeanC/Printer/Execution.lean) and `File.execution` prove startup and the exact cap thresholds under the same exit predicate. Two steps suffice for the delivered tree and four are necessary and sufficient after recovery. The exit predicate checks the result, silent trace, intermediate memory, zero additional storage and supported pure resource laws. `File.preserves_exit_iff` applies the [original budget](../LeanC/Native/StaticConstruction.lean#L2236) unchanged. The demo fails this test. The [typed C experiment](../Tests/TestPrinterRecovery.lean) also isolates the issue independently of the byte reader.

**Can another typed C program meet the two-step promise?** [No, for an internal entry under the pinned simplifier](../Tests/TestPrinterLowerBound.lean). `program_steps` covers every successful program translation and every terminating integer exit from such an entry. The proof inverts lookup of the actual definition. No translated body can return an integer immediately or reach a value return in its first body step. Entry and the final return bring the minimum to four steps, even with arbitrary globals, temporaries and control flow.

For every supported delivery, `original_tests` recovers zero guard tests from the direct return. Its original cap is therefore two. `optimal` proves that some typed program with an internal entry can meet the result and exit conditions exactly when the cap is at least four. The witness is the program recovered from this file. `no_replacement` excludes the original bound even if the parser or C spelling changes. This comparison concerns Clight transitions. It leaves LeanC work and storage charges unchanged.

**Proof boundary.** Correspondence between this reader and an ISO C implementation's preprocessing, parsing, typing and name assignment remains unproved. A host compiler run checks the example only. Any proposed normalization must preserve the advertised bounds on actual executions. Removing a skip solely from the tree used for comparison leaves the four-step execution unexplained. The [composition example](program_as_proof_audit.md#carrying-the-program-proof-to-c) shows what exact recovery would provide.

### Removing the empty prelude

[The projection experiment](../Tests/TestPrinterProjection.lean) reads the output of `readC` and removes only the initial `Ssequence Sskip` around a value return in a single internal definition. It preserves the expression recovered from the bytes. For every supported file the delivered, recovered and projected programs start with the same memory, exit silently with the same final state and take exactly two, four and two transitions respectively. The projected program satisfies the original `Outcome` at its original cap. The pinned reader still returns the four-step program.

For the addition demo the projected program equals the delivery. For the signed minimum, the reader recovers subtraction in place of a literal. The proof of `minimum_differs` rules out the exact code equality required by `Implements`. The experiment leaves the reader, trusted assumptions and export domain unchanged.

### Semantic preservation after projection

[The preservation experiment](../Tests/TestPrinterPreservation.lean) defines `readProjected` as the pinned reader followed by the checked removal of the empty prelude. `recover` computes the image from the complete emitted file and returns it with `Preserved` evidence for every member of the signed entry family. No successful parse is assumed. The proof retains the source delivery, checks the recovered expression's type and evaluation in every environment, and establishes resolution at each registered position. The original and projected calls agree on result, memory and step count for every continuation and input.

`Preserved.startup` relates initial memory across the delivery, parsed typed C, pinned Clight and projected Clight. The two exit equivalences give the projected result and trace and identify them with the typed C executions in both directions. The signed minimum satisfies these semantic claims despite failing exact code equality. Trailing bytes and a return changed to zero are negative tests.

This experiment covers the restricted C11 spelling and pinned CompCert4Lean semantics on x86-64 Linux. The unprojected image still takes four transitions. The projection has not been adopted in the export contract. General ISO C preprocessing, parser correspondence and portability across implementations remain open.

### C11 characters and integer range

[`File.spelling_induction`](../LeanC/Printer/Closed.lean) relates the emitted bytes, the expression recovered by the typed reader and the signed result of the delivered entry. The [C11 experiment](../Tests/TestPrinterC11.lean) uses it to check every supported file. Each basic character occupies one byte in the emitted UTF-8. The alphabet excludes the introducers for trigraphs, directives, splices and comments. Each numeral is a nonempty sequence of digits with the claimed value. Only zero starts with a zero digit.

The expression proof checks representability of the unsigned spelling of each magnitude, the result of negation, casts, addition and the subtraction used for the minimum. The complete literal family fits exactly when the mathematical `int` range contains `[-2147483648,2147483647]`. A symmetric range of `[-2147483647,2147483647]` accepts the numerals in `(-2147483647 - 1)` but cannot represent its result.

This argument assumes a hosted implementation decoding the emitted ASCII bytes with LF newlines, no interfering macro substitution, adequate translation limits, and matching binding and signed arithmetic rules. It checks the signed value returned by `main`. Process status conversion is separate. The typed reader and projected Clight execution remain tied to the pinned semantics. Agreement with a real implementation's translation phases and parser is still open.

### Work and transitions for a printed return

[The comparison proof](../Tests/TestPrinterCosts.lean) runs the typed program parsed from the complete file in CompCert4Lean's `Csem`, before `SimplExpr`. Every allowed evaluation order makes progress, terminates silently, preserves memory and returns the source result word. `TypedExit.iff` gives the exact length of every terminating run. The table uses the pinned x86-64 Linux semantics.

| Returned expression | LeanC work including return | Delivered Clight steps | Typed C steps | Recovered Clight steps |
|---|---:|---:|---:|---:|
| `1 + 2` | 2 | 2 | 4 | 4 |
| `-1 + 4` | 2 | 2 | 5 | 4 |
| `(-2147483647 - 1) + (1 + 2)` | 3 | 2 | 7 | 4 |

In `Csem`, entering the function, starting the return and returning the value cost three transitions. Each unary operation, binary operation and cast adds one. For a printable body constructed by `DefinedI32`, LeanC's work `W` counts the original operators and the return. Let `S` count the extra operations in literal spellings. A nonnegative literal contributes zero, a negative literal contributes one and the signed minimum contributes two. The exact typed C cost is `W + 2 + S`.

The proof uses the range of each defined sum to bound `S` by `W + 1`. Thus the source charge alone gives `W + 2 ≤ steps ≤ 2W + 3`. Both endpoints occur at `W = 1`, for zero and the signed minimum. Even knowing the source result and scratch space does not determine the exact typed C cost, as the first two rows show.

[Cost transport](../Tests/TestCostTransport.lean) uses the existing LeanC definition of `BigO`. Every growth bound on a source cost transfers to a target cost exactly when some fixed natural numbers `a,b` bound the latter by `a × source + b` at every size. `signed_growth` applies this to families of printed returns, including a different expression at each size. A concrete cap still needs a separate proof. Two independent executions of a printed minimum literal take ten typed steps in total. Applying `2W + 3` once to the combined work gives only seven. This comparison concerns two complete runs, with no claim about the cost of an internal call.

These measurements apply to different semantics. In Clight a single return transition can evaluate a whole expression. The typed C proof neither resolves the original Clight budget failure nor establishes a hardware timing bound. Correspondence between the restricted reader and an ISO C front end remains open.

### Portability of the same C source

The initial theorem concerns one configured front end. The portability claim quantifies over a declared set of C implementations. **Choose the output bytes once per delivered program, before quantifying over implementations.** For every supported implementation, prove acceptance of those files and preservation of the source specification on its full declared input domain. Establish that the assumptions are realizable. Document which components are modeled in Lean and which are trusted.

| Potential difference | What the proof must establish |
|---|---|
| Integer widths, signedness, promotions and casts | Literal spelling, intermediate types and conversions give the intended values without undefined behavior. Include signed minima and the signedness of plain `char` where used. |
| Names, linkage and evaluation order | Declarations bind the intended objects and functions. The selected entry becomes `main`. Sequenced statements retain saved operands, side effects and volatile event order. |
| Pointers, layout and storage | Required widths, alignment, byte order, field offsets and bit-field allocation agree wherever observable. Loads, stores and pointer arithmetic respect object lifetimes and bounds. |
| Floating point | State formats, rounding and allowed observations, including signed zero and NaNs. The [architecture-dependent NaN example](#floating-arithmetic-on-the-selected-architecture) rules out silently generalizing exact x86-64 bit results. |
| Environment and resources | Give header, startup, allocator, failure and external-call contracts. Retain the LeanC work and storage proofs. Give a separate transport argument for any promised target-specific costs. |

If a target violates a required assumption, exclude it explicitly or prove a portable implementation of the operation. Changing the accepted inputs, observable results or resource requirements requires revisiting the source specification. A successful build with multiple compilers is useful integration evidence. It cannot establish this universal claim.

### Library output for memchr and memcmp

The [search](../Tests/TestLibcFunction.lean) and [comparison](../Tests/TestLibcMemcmp.lean) experiments require source admission at every length before constructing a single function for each routine. The implementation proofs cover the x86-64 Linux CompCert4Lean model. The [shared file producer](../Tests/TestLibcFiles.lean) takes each image paired with its proof. It reads the declarations, [statements](../Tests/TestLibcStatements.lean) and [expressions](../Tests/TestLibcExpressions.lean) from the delivered definition. The external names allow comparison with the host library. Read-only pointee qualifications are supplied separately because the Clight types erase them.

The [restricted reader](../Tests/TestLibcReader.lean) consumes the complete UTF-8 output, resolves identifiers, records parameter qualifiers and builds a Csyntax definition. Its environment assumes C11 LP64 with eight-bit bytes, 32-bit `int`, `size_t` equal to `unsigned long` and no macro substitutions. Lean proves that the pinned `SimplExpr.transl_program` accepts each file under this reader and the recovered public symbol passes the same typed import check. Duplicate names, unbound names and trailing input have rejection tests.

| Emitted file | Delivered temporaries | Frame bytes before translation back from C | Frame bytes after |
|---|---|---:|---:|
| [lc_memchr](../Examples/LibcMemchr.c) | U64 cursor | 20 | 28 |
| [lc_memcmp](../Examples/LibcMemcmp.c) | U64 cursor and I32 difference | 24 | 36 |

The translated functions declare the temporaries as addressable locals. [The frame theorem](../LeanC/Native/FrameExact.lean) proves that every successful `function_entry1` step makes exactly the sum of the declared object sizes newly accessible. It constructs a disjoint list of the allocated byte addresses and proves that binding parameters preserves permissions. Consequently every total return proof for these translated functions needs at least the indicated peak, independent of the input length. This is a Clight permission measure, with no physical stack claim.

[The local assignment proof](../Tests/TestLibcLocals.lean) relates an initialized temporary to its addressable counterpart. A fresh local needs no initial value. If the two right-hand sides compute the same typed datum, the `Sset` and `Sassign` each take one silent step, the assigned value becomes readable and other bindings survive. A two-slot regression checks cursor and difference storage. [The common return rule](../LeanC/Native/PointerReturn.lean) allows updates before release and requires preservation of caller blocks.

**Exact zero-length execution.** [The recovery proof](../Tests/TestLibcRecovery.lean) uses the translated definition selected by the public import. It follows cursor initialization, loop entry, the failed extent test, return and release. For both files the result contract holds exactly when the transition cap is at least 18 and the peak allowance covers the recovered frame. Search returns null and comparison returns zero, silently and with zero retained bytes. Increasing just the peak cannot restore the original seven-transition cap. The proof leaves the unexecuted probe and increment arbitrary.

**All admitted lengths.** [The file theorems](../Tests/TestLibcReplay.lean) identify the entire body of the imported definition by reduction on the bytes. [One loop proof](../Tests/TestLibcWalk.lean) follows the same source `Visits` evidence as the original Clight implementation. The guard and increment reuse the integer proofs for the original cursor. The frame invariant keeps the parameters readable through every store. [The probe proofs](../Tests/TestLibcRecoveredProbe.lean) read the preserved caller bytes, including overlapping comparison inputs. The comparison branch returns the saved difference. Both functions return silently, preserve all caller blocks and release the entire frame.

Let `j` be the zero-based index of the first match or mismatch on an early exit. The counts include call entry and return.

| Recovered function | Early exit at `j` | Exhaustion at `n` | Peak bytes |
|---|---:|---:|---:|
| `lc_memchr` | `18j + 21` | `18n + 18` | 28 |
| `lc_memcmp` | `23j + 26` | `23n + 18` | 36 |

The [budget equivalence](../Tests/TestLibcRecovery.lean) proves necessity and sufficiency for each input under the standard Clight rules. The exhaustion count suffices for any input of that length. The proof covers the restricted reader and pinned translation above. Correspondence with an ISO C implementation's actual front end remains open.

Reproduce the outputs and host checks from the repository root.

```sh
lake build +Tests.TestLibcBytes +Tests.TestLibcMemcmpBytes +Tests.TestLibcReplay +Tests.TestLibcSequence +Tests.TestLibcBody
lake env lean --run Tests/TestLibcBytes.lean > /tmp/lc_memchr.c
lake env lean --run Tests/TestLibcMemcmpBytes.lean > /tmp/lc_memcmp.c
cmp /tmp/lc_memchr.c Examples/LibcMemchr.c
cmp /tmp/lc_memcmp.c Examples/LibcMemcmp.c
python3 -B scripts/check_libc_memchr.py
python3 -B scripts/check_libc_memcmp.py
```

The [search checks](../scripts/check_libc_memchr.py) compare exact pointer results. The [comparison checks](../scripts/check_libc_memcmp.py) compare the sign against the host library and the exact difference against a separate byte calculation. Both check final buffer contents. These tests cannot detect all extra reads.

## Byte promotion and narrowing

For checked U8 operands the [source addition](../LeanC/Clight/Scalar.lean#L170) produces a signed I32. Every possible sum is between 0 and 510. [Certification](../LeanC/Native/Certificate.lean#L88) gives the type and exact Clight value for all matching input states. In [the boundary example](../Examples/NativeAllocation.lean#L73), 255 plus 1 evaluates to 256. The explicit U8 cast yields 0. A specification requiring the original value in the byte needs the [range proof](../LeanC/Native/Coverage.lean#L513) for all admitted inputs, as well as resource admission for the cast. A modulo specification permits wrapping.

## Integer conversions at all four widths

The [source integer constructors](../LeanC/Clight/Integer.lean) preserve the operand trees, conversion types and input constraints. [Integer values](../LeanC/Native/IntegerValues.lean) handle promotion and casts. The [integer compiler](../LeanC/Native/Scalar.lean) uses [common binary rules](../LeanC/Native/BinaryInteger.lean) for arithmetic, division, bitwise operations, comparison and shifts. The [file review](program_as_proof_audit.md#integer-and-scalar-lowering) distinguishes exact domain results from theorems requiring a successful source evaluation.

See the [floating proofs](program_as_proof_audit.md#floating-point-lowering) for conversions, comparisons, arithmetic and exceptional values. The [target choice](#floating-arithmetic-on-the-selected-architecture) affects which observation must be preserved.
## Floating-to-integer casts

[`FloatCode.cast_evaluation`](../LeanC/Native/FloatToInteger.lean#L155) gives an equivalence. In a matching environment the Clight cast evaluates to a value exactly when the source conversion succeeds and that value represents its result at the destination width. [`toIntegerExact`](../LeanC/Native/FloatToInteger.lean#L197) needs both the truncation result and evidence that it fits. The selected register conversion and subsequent narrowing can otherwise differ from the mathematical integer the caller wanted.

## Addressable locals

[Source construction](../LeanC/ObjectConstruction.lean) checks the existing frame declarations and computes the sum of all automatic scalar object sizes. [The lowering proof](../LeanC/Native/ObjectConstruction.lean) identifies this sum with the actual Clight allocation sizes, reserves a fresh destination, and proves address formation requires one transition and zero new bytes. Frame release revokes access to the selected local, leaves zero additional accessible bytes and preserves the caller's memory.

`ObjectFrame` assigns each declared source slot to automatic storage or to a Clight temporary. `LocalObjectRef` requires evidence that the slot is an automatic object of the requested type. It supplies both the variable lvalue and its address. Lean proves the encoded frame and reference decode to that declaration. The current source constructor covers the eight fixed-width integers, byte characters and both floating formats. [Lean declarations and reference](../LeanC/Clight/Objects.lean)

`certifyLocalAddress` returns the exact `Evar` and `Eaddrof` with their certificate. The frame generates separate, duplicate-free `fn_vars` and `fn_temps` lists with disjoint identifiers. Only entries in `fn_vars` consume blocks. For example, source slot three after two temporaries and one automatic object gets the second fresh block. Lean proves its actual Clight size and alignment, that its lvalue uniquely designates the full object at offset zero, and that its address evaluates to the pointer to that block. `distinct_locals` proves that two different local slots receive different blocks. [Declarations and layout](../LeanC/Native/FrameLayout.lean) · [Native certificate](../LeanC/Native/LocalAddress.lean)

The allocation proof works for any list of Clight local types with distinct names. It derives freshness and the exact byte extent from `alloc_variables`. Initially each byte in the extent has freeable permission. A freshly allocated frame can be released by Clight’s `free_list`, and any successful release of that frame removes every permission within each local’s extent. Taking an address requires no initial value in the object. The lifetime proof concerns permissions. An old pointer value can still exist after release. A load or store needs a proof of current permission and a read also needs initialization. [Native allocation](../LeanC/Native/FrameAllocation.lean) · [Native release](../LeanC/Native/FrameRelease.lean)

## Struct and union member locations

The native `CStructType` and `CUnionType` store their original member lists and support field selection through arbitrarily nested aggregates. A declaration can acquire a nominal tag with `.named`. For ordinary scalar fields, `AggregateDecl.ofStruct` and `.ofUnion` derive the CompCert member description and prove that its represented field types agree with the original list. For example, a byte followed by a signed I32 places the integer at byte four in a struct and byte zero in a union. Existing nil/cons construction and induction are supported. Code using the old generated recursors can use `inductionOnMembers` for structs and variable scopes. [Native types](../LeanC/Types.lean) · [Field selection](../LeanC/Expr.lean) · [Scalar member encoding](../LeanC/Clight/Aggregates.lean)

For nested members, `LocalSelection.fromStruct` and `.fromUnion` take the original declaration and evidence about an existing local field expression. Lean derives the dependency-ordered declaration table, root slot, member ordinals and expected result type. Its exactness theorems cover every evidenced nonempty selection in this interface. A named bit-field needs a positive width within an 8-, 16- or 32-bit integer carrier. Unnamed padding can have zero width. A volatile aggregate qualifies each selected member, including an aggregate used for the next selection. An already volatile member keeps its qualification. A narrow unsigned bit-field has CompCert’s signed result at the carrier size. [Native declarations](../LeanC/Types.lean) · [Source selection and encoding proofs](../LeanC/Clight/CompositeDeclarations.lean)

The [source layout](../LeanC/FieldLayout.lean) folds the existing dependency-ordered declarations into a table of byte sizes and alignments. A struct cursor counts bits so that it can handle shared carriers, a slice that crosses a carrier boundary, and zero-width padding. Union members start at zero. [`FieldLayout.table_eq`](../LeanC/Native/FieldLayout.lean) proves agreement with CompCert for the entire registered set. [`FieldLayout.exact`](../LeanC/Native/FieldCoordinates.lean) proves agreement on the byte and bit positions reached through the original expression. The source constructor checks the root size against the unsigned 64-bit limit. A [U64 array of length 2⁶¹](../Examples/SourceFields.lean) exceeds it.

On x86-64, [`Agrees`](../LeanC/Native/FieldPath.lean) checks the source member and result type at every ordinal. It rejects padding and guards against incompatible custom field tables. [Member lowering](../LeanC/Native/CompositeMembers.lean) proves the type from CompCert’s `type_member` and LeanC's propagation of enclosing volatility through `change_attributes`. [Offset resolution](../LeanC/Native/CompositeOffset.lean) proves that every selectable ordinal has a CompCert layout, including the carrier and width of a bit-field. [Field location](../LeanC/Native/FieldLocation.lean) and [nested paths](../LeanC/Native/NestedFields.lean) then prove unique Clight lvalue evaluation in every environment with that composite table and root binding. For structs, the [layout proof](../LeanC/Native/FieldBounds.lean) uses alignment of the enclosing object’s final size to show that even the last packed field has room for its complete carrier. A union member fits at offset zero. Containment and alignment compose along the path. For root sizes representable by `size_t`, [the frame proof](../LeanC/Native/FieldStorage.lean) recovers the mathematical offset from the unsigned Clight pointer. Every byte of the field has current and maximal permissions after allocation and loses them at frame exit.

## Reading initialized fields

### Direct Lean proof on x86-64

[`FieldAccess.domain`](../LeanC/FieldConstruction.lean) proves that an admitted nonvolatile field read has a source value exactly when the initial carrier fits its representation. [`prepareCarrierConstant`](../Examples/SourceFields.lean) derives the result and both constant resource bounds. An author can instead supply an intended result and prove it agrees with that observation. [Delivery](../LeanC/Native/FieldConstruction.lean) builds a matching frame for every source input, allocates a result slot beyond the declared inputs and proves the same value for every matching state.

[`certifyFieldReadIn`](../LeanC/Native/CertifiedField.lean) starts from the existing `PathCorrect` proof. It checks the parent's inherited qualification as well as the member's own declaration. The entry condition requires the computed composite environment, the expected root binding and a load of the in-range initial carrier at the computed offset. [Initialization](../LeanC/Native/FieldInitialization.lean) derives that condition from frame allocation and an actual store. The store initializes the entire carrier.

The [evaluation proof](../LeanC/Native/FieldEvaluation.lean) proves source definedness, every Clight result and read-back of the destination register. The observation is the mathematical value for integers and the complete bit pattern for binary32 or binary64. The [window proof](../LeanC/Native/BitWindow.lean) covers both signed and unsigned 8-, 16- and 32-bit carriers. Sign extension depends on the declared carrier, even when a narrow unsigned field has a signed result type. [Lifetime theorems](../LeanC/Native/FieldLifetime.lean) prove preservation after a disjoint write. Loss of readability for any carrier byte, including through partial release or frame exit, rules out every Clight evaluation through that binding.

The [nested read example](../Examples/NativeResources.lean) allocates a 16-byte local, stores any 16-bit input into the carrier at byte 10 and consumes the five-bit field selected through a struct, union and inner struct. Lean proves the destination receives the input modulo 32. Reading into the destination takes one Clight transition, changes no memory, adds zero live bytes and satisfies the client's limit of zero observable events. Allocation and initialization are prerequisites of this measurement.

#### Ordinary scalar stores and reloads

[Source construction](../LeanC/ScalarStore.lean) reuses the existing declaration path or computed heap pointer and a checked scalar expression at the destination representation. Put conversions in the right operand so their definedness and work are part of the proof. [Storage representation](../LeanC/Native/ScalarStorage.lean) ties the exact Clight value to the source integer or IEEE bits, including observations rounded from integers.

A [full member store](../LeanC/Native/FieldStore.lean) needs a writable range. The coverage proof allocates a fresh local with the declared composite layout. Execution also works on any matching writable object. The assignment preserves the temporaries, emits no event and leaves all memory outside the selected byte range unchanged. For a union, another member can overlap that range. The proof recovers both the stored bits and a writable location for further assignments. A packed write needs its carrier initialized first.

[Sequential delivery](../LeanC/Native/OperationSequence.lean) takes a combined source proof, coverage for the first operand and a proof that every allowed intermediate state satisfies the next operation's preconditions. It preserves both traces in order and requires the combined target costs to respect the original context extensions. [Field and pointer reloads](../LeanC/Native/StoreReload.lean) supply the intermediate-state proof in the library.

The [source example](../Examples/SourceStore.lean) writes a converted U64 to the byte at offset eight through a nested struct and union. The [target theorem](../Examples/NativeStore.lean) proves the actual assignment and reload return that byte within four transitions and zero newly accessible bytes. The proof includes a zero-event limit. A second theorem handles every I64 input, selects a cell by testing the input, converts it to binary32, stores the rounded value and reloads the exact representation in at most six transitions. Both statements start with existing storage. The enclosing scope accounts for the frame or heap allocation.

#### Calls in assignments and pointer displacements

[The assignment constructor](../LeanC/CallStore.lean) uses the same [checked integer call](#deriving-an-integer-callee-from-its-source-body) for an ordinary integer member or a computed integer heap destination. It charges the conversion to the destination width in LeanC. The [operand rule](../LeanC/Native/OperandUse.lean) evaluates the call once, then supplies the saved value, conversion law and resulting memory to the next statement. The rule requires the combined execution to meet the original context limits. The [field proof](../LeanC/Native/CallStore.lean) transports write permission through the call. The [heap proof](../LeanC/Native/HeapCallStore.lean) preserves all live allocation headers, known values and the inaccessibility of retired generations. Every caller temporary outside the result slot survives, including the root pointer.

[The displacement constructor](../LeanC/CallOffset.lean) extends an existing checked pointer path by one call. The sum of the prefix position and the callee result must lie between zero and the element count, inclusive, in mathematical integers. The [target proof](../LeanC/Native/CallOffset.lean) establishes the address with Clight pointer arithmetic. The call runs before the pure path tests. Forming the one-past pointer is legal. Reading and writing require a strictly interior position. A write accepts a checked scalar right operand and initializes the cell. Reloading repeats the call, so the source sequence must charge both invocations.

[The example](../Examples/SourceCallStore.lean) starts with an existing U16 array of any positive signed I64 length `n`. The prefix reaches one past the array and the function returns `-n`. The program writes the low 16 bits of `n` to cell zero and reads them back. [The execution theorem](../Examples/NativeCallStore.lean) exhibits both intermediate call memories, the actual store, the value still in memory after the second call, the result register and the empty trace. The bound is 22 Clight transitions and eight extra live bytes with none retained. The enclosing heap allocation is outside the expression.

[Two checked integer calls](../LeanC/IntegerPair.lean) can also supply the operands of a binary operator at the widths required by the existing integer rules. [The linking proof](../LeanC/Native/IntegerPair.lean) constructs an image with one definition for a shared context slot or two definitions for distinct slots. A shared slot requires matching parameter and result kinds, body tree and cost contract. Both calls run. The first result survives in a separate temporary while the second call reuses the argument slot.

[The same proof](../LeanC/Native/DoubleCallStore.lean) runs the value call first and the displacement call second for an integer heap assignment. In [the example](../Examples/SourceDoubleCall.lean), the first returns `n` and the second returns `-n`. Reloading recomputes the displacement. [The execution theorem](../Examples/NativeDoubleCall.lean) proves the resulting cell and temporary contain the low 16 bits of `n`, with an empty trace, at most 31 transitions, eight extra live bytes and no retained bytes. Coverage starts at expression entry. The arguments and callee bodies are pure. For a callee that writes to caller memory, see [the pointer case](#a-callee-that-writes-through-a-pointer).

#### A callee that writes through a pointer

Consider a function with two parameters, a pointer to a nonvolatile scalar and a value of that scalar type. The function assigns the value through the pointer, dereferences the pointer again and returns the result. The caller can then read through the original pointer. For any `ScalarDecl`, the library proves that both observations yield the supplied representation. For floating values this includes the stored bits. The destination can be uninitialized on entry.

1. [Source admission](../LeanC/CallStore.lean#L453) fixes the typed writer, its [two arguments](../LeanC/CallStore.lean#L311), live generation, in-bounds index, known contents and scalar range for every input. The [callee operations](../LeanC/CallStore.lean#L280) use two positional parameters. [The context](complexity_extensibility.md#charging-a-call-that-writes-through-a-pointer) must admit the invocation and cover the actual body. A caller reload requires a combined sequence proof.
2. [The function body](../LeanC/Native/HeapCallStore.lean#L402) loads the address and value from distinct parameter blocks. [The store proof](../LeanC/Native/HeapCallStore.lean#L467) initializes the cell, preserves the local copy of the pointer and reads through it in the changed memory. [Return](../LeanC/Native/ParameterReturn.lean#L266) frees the actual modified frame. Entry and release preserve the caller’s blocks. [Every disjoint byte](../LeanC/Native/HeapCallStore.lean#L373) is protected, including bytes absent from the partial description.
3. [The caller](../LeanC/Native/HeapCallStore.lean#L757) passes the exact pointer and scalar through the usual `Scall`. [Coverage](../LeanC/Native/HeapCallStore.lean#L786) builds a linked environment and a matching state for each input. [The execution theorem](../LeanC/Native/HeapCallStore.lean#L830) applies to every matching state. With two variable arguments the call takes at most seven transitions. With the caller reload and its sequencing the bound is ten. Peak additional storage is eight pointer bytes plus the scalar width. The trace is empty and the callee retains zero bytes.
4. [Ordered arguments](../LeanC/Native/HeapCallStore.lean#L870) use the same call and reload statements. [`executeArgs`](../LeanC/Native/HeapCallStore.lean#L916) supplies the consumer with the updated memory and an exact evaluation of both saved values. The second read cannot overwrite the first result.
5. [The enclosing invocation](../LeanC/CallStore.lean#L782) requires a distinct typed slot for a checked scalar body with two parameters of the written type. Its result type can differ. The source proof matches the consumer’s input to the two values and checks the nested costs. [The linker](../LeanC/Native/HeapCallStore.lean#L1219) installs the writer and that body in one environment. [The call](../LeanC/Native/HeapCallStore.lean#L1311) reuses the ordinary parameter compiler and the actual argument list. [The theorem](../LeanC/Native/HeapCallStore.lean#L1433) preserves the updated heap, both saved operands and all original caller slots through the consumer’s return.

[The U16 example](../Examples/NativeCallStore.lean#L166) proves both results and a ten-byte peak for every admitted array length. [The consumer](../Examples/SourceCallStore.lean#L366) converts both U16 inputs to binary32 and adds them. [One application of the lowering theorem](../Examples/NativeCallStore.lean#L184) delivers the statement. [The result theorem](../Examples/NativeCallStore.lean#L209) recovers the stored binary32 sum and the initialized U16. The two-call statement takes at most 16 Clight transitions with an empty trace and zero retained bytes. The writer releases its frame before the consumer needs its four bytes, so the peak remains ten bytes.

#### Computed arguments to the pointer writer

The writer also accepts an existing `Heap.Pointer` derivation and a `CheckedScalarExpr` in the same integer environment. [Construction](../LeanC/CallStore.lean#L500) requires a proof that the selected address ends inside a live object, valid known contents, a checked scalar of the declared type and admission of the full invocation. The result is fixed by the scalar’s stored representation. Forming a one-past pointer is legal at an intermediate step. A final one-past destination cannot supply the required `Fin` index.

[The caller](../LeanC/Native/HeapCallStore.lean#L699) saves the address selected by `Pointer.addressCode` into a fresh pointer temporary. It passes that temporary and the ordinary scalar lowering into [the shared dispatch proof](../LeanC/Native/HeapCallStore.lean#L673). [The reload](../LeanC/Native/HeapCallStore.lean#L801) uses the original pointer expression in the updated memory. The [call-site theorem](../LeanC/Native/HeapCallStore.lean#L1321) checks the actual syntax, including untaken branches, against the original typed slots. The caller contains one call to the writer followed by one call to the consumer. Neither callee contains another call.

[The example](../Examples/SourceCallStore.lean#L419) chooses the first element of a singleton array or the penultimate element of a longer one. It converts the signed 64-bit length to U16. [The source theorem](../Examples/SourceCallStore.lean#L473) distinguishes the two path costs. [The execution theorem](../Examples/NativeCallStore.lean#L251) proves the stored U16, surviving root bindings and binary32 result for every admitted length. With `t` the upper bound on the number of pointer tests per evaluation, [the computed call and consumer](../LeanC/Native/HeapCallStore.lean#L1365) take at most `2t + 19` transitions. Here `t = 1`, giving 21 transitions, ten peak additional bytes, zero retained bytes and an empty trace.

**Source API change.** An explicit proof type formerly written as `Prepared ctx fn p v out cell contents z` now takes `(.locals p v)` in place of `p v`. The `prepare` and `prepareConstant` constructors still take both variables. The computed form uses `compute` or `computeConstant`. Consumers use the same `consume` and `deliver` operations in both cases. The generic postcondition carries `Pointer.Ready` for the original expression and a heap effect for the exact block map.

**Scope.** The image provides definitions and initial memory for expression execution. It supplies no proof of a C entry point. The Clight statement explicitly saves the writer result before reloading. A printer must preserve this sequence. Writing both operands directly as arguments in C would leave their evaluation order unspecified. Registry integration remains open. [Nested integer writes](#nested-writes-in-both-arguments) have a separate ordering proof. A [separate construction](#a-packed-field-reached-through-a-pointer-parameter) accepts the address of a caller’s aggregate.

**Low-level API change.** [`Parameters.Binding`](../LeanC/Native/Parameters.lean#L21) now distinguishes scalar and pointer arguments. Scalar initialization still uses `Binding.input` or `.mk`. Code projecting the former scalar-only fields must first match the binding. This is a target frame representation. Source code continues to use `CVarScope`, `CVarRef` and `CExpr`.

#### Two calls to the same pointer writer

[The source constructor](../LeanC/CallStore.lean#L556) takes a prepared call, a second checked address and scalar expression, and evidence that the combined charges fit. Both calls use the same typed function slot, scalar declaration and caller bindings. They can select different live allocations, lengths and indices. A shared root slot must denote the same generation and starting position. The [second call](../LeanC/CallStore.lean#L581) uses the exact partial heap left by the first. Neither destination needs a previous value.

[The linked entry proof](../LeanC/Native/HeapCallStore.lean#L1036) realizes both pointer paths simultaneously. [The first return](../LeanC/Native/HeapCallStore.lean#L1041) establishes the second entry condition. Both calls use [the same assignment compiler](../LeanC/Native/HeapCallStore.lean#L699) with separate result temporaries. They can reuse the scratch slot holding the computed address. [The emitted sequence](../LeanC/Native/HeapCallStore.lean#L1105) contains exactly two calls to the single writer and no calls in its body.

[Execution](../LeanC/Native/HeapCallStore.lean#L1119) preserves the caller bindings and both return values. It records both memory changes, including the intermediate state, and proves an empty trace. If the paths end at the same generation and index, the second value replaces the first. Otherwise each destination holds its own value. For pointer test bounds `t₁` and `t₂`, the statement uses at most `t₁ + t₂ + 22` transitions, `8 + stride d` additional live bytes and zero retained bytes.

[The U16 example](../Examples/NativeCallStore.lean#L300) first writes the converted length at the selected index. It then subtracts one from the original length, converts the difference to U16 and writes it at index zero. At length two both calls write index zero. The first result is 2, the second is 1 and memory holds 1. At length three the results are 3 and 2, and both remain in memory. Lean proves the general result for all positive signed 64-bit lengths, with a bound of 23 transitions and ten additional bytes. [Source charges](complexity_extensibility.md#two-calls-to-one-writer) use a different model.

#### A consumer of two saved writer results

[The same source rule](../LeanC/CallStore.lean#L782) accepts either a reload or another invocation as the second operand. The default remains a reload. For successive writes, `pair.consumeConstant` uses the proof of the ordered pair and [derives both scalar inputs](../LeanC/CallStore.lean#L758) from the returns. The consumer must accept exactly those values on every admitted input. At length two, [Lean rules out](../Examples/SourceCallStore.lean#L559) passing the second value twice.

[One linker](../LeanC/Native/HeapCallStore.lean#L1219) installs the writer and consumer. [The argument proof](../LeanC/Native/HeapCallStore.lean#L1278) establishes which values and memory reach the consumer. [The shared call rule](../LeanC/Native/HeapCallStore.lean#L1311) then runs its checked body. [The syntax theorem](../LeanC/Native/HeapCallStore.lean#L1321) moves the parent call after the operands while preserving their order. The delivered statement dispatches to the writer twice, then to the consumer once. Both callee bodies are call-free.

[Delivery](../LeanC/Native/HeapCallStore.lean#L1463) supplies an entry for every input. From every matching entry the statement terminates, preserves all caller bindings and both argument registers, and returns the consumer’s stored result. The [memory theorem](../LeanC/Native/HeapCallStore.lean#L1017) recovers both cells after the consumer releases its frame. [The target bound](../LeanC/Native/HeapCallStore.lean#L1365) for computed writer arguments is `t₁ + t₂ + 28` transitions with the same peak of `8 + stride d` additional bytes and zero retained bytes. The [binary32 sum](../Examples/NativeCallStore.lean#L352) uses at most 29 transitions and ten extra bytes. Its [LeanC bound](complexity_extensibility.md#two-calls-to-one-writer) counts the work of all three source invocations.

**Scope.** This rule uses the same nonvolatile scalar writer twice, pure address and value computations, and a separate checked two-parameter scalar consumer. Composing two packed writers, passing nested writes to this consumer and execution from a stored caller’s program entry remain open. A printer must sequence the writes and save the two returns before invoking the consumer.

#### Nested writes in both arguments

[This example](../Examples/SourceCallStore.lean#L668) uses a three-element U16 array. The selector `s` is zero or one and the payload `x` is any U16. The caller initially knows only that `p[1+s]` contains `x`. Each writer stores its second argument through its first and returns the stored value. The table shows **LeanC evaluation order**.

| Stage | Operation | Result available to the next stage |
|---|---|---|
| Compute the address | Write `s` to `p[0]`, then add the returned offset to `p`. | The caller saves `p+s`. Now `p[0]` can be read. |
| Compute the value | Read `p[0]`, read `p[1+p[0]]`, then write that payload to `p[0]`. | The second writer returns `x`. The old selector in memory is gone. |
| Invoke the outer writer | Store `x` through the saved address. | The caller receives `x`. Cells `0`, `s` and `1+s` all contain `x`, including when the first two coincide. |

[The source proof](../Examples/SourceCallStore.lean#L694) excludes reading the selector before the first write and shows why a later reload cannot generally recover it. For `s = 0` and `x = 3`, reloading it after the second write would select one past the array. [Construction](../LeanC/CallStore.lean#L1087) indexes the original expression by incoming and outgoing contents and its result. A displacement may reach one past the allocation. Reads and writes require an interior index. The [resource proof](complexity_extensibility.md#nested-writers) covers the entire tree before delivery.

[`emit`](../LeanC/Native/HeapCallStore.lean#L1517) saves the pointer and evaluates the second operand one level deeper. [The slot theorem](../LeanC/Native/HeapCallStore.lean#L1502) separates pointer and integer temporaries at all depths and keeps them distinct from the writer symbol. [`Outcome.advance`](../LeanC/Native/HeapCallStore.lean#L1655) supplies the next entry from the preceding result. [`Effects.outside`](../LeanC/Native/HeapCallStore.lean#L1586) establishes `Mem.unchanged_on` for regions in initially valid blocks disjoint from every written cell, including bytes with no known source value. [The linked image](../LeanC/Native/HeapCallStore.lean#L1840) supplies an entry for each input. [`implements`](../LeanC/Native/HeapCallStore.lean#L1904) covers the actual delivered statement from every matching entry, including its saved result, heap, earlier slots, empty trace and execution budget. [The example](../Examples/NativeCallStore.lean#L415) has three calls to one symbol, at most 61 Clight transitions and at most ten newly accessible bytes, with zero retained.

[The same execution](../LeanC/Native/HeapCallStore.lean#L1888) also determines the ordered list of written cells. [`Stores`](../LeanC/Native/HeapCallStore.lean#L427) uses the evaluated lvalue, byte offset and actual successor memory at every assignment. The [replacement test](../Tests/TestPointerInvocationHistory.lean) distinguishes three stores from four, including redundant writes. Both return the payload and initialize the saved destination.

**Scope.** Any finite nesting of this one nonvolatile writer, checked integer leaves, pointer additions and reads is covered for one fixed-width integer kind and one typed pointer into one live allocation. The rule fixes the writer for the whole tree. Even a call-free leaf delivered independently by this route needs that definition and the source price justification. The [local case has two schedules](program_as_proof_audit.md#can-one-writer-call-have-two-lowerings). Neither route establishes a stored caller, general callee, C entry point or correct C text. A printer must sequence the effects explicitly.

#### A packed field reached through a pointer parameter

The [source construction](../LeanC/PackedCall.lean#L193) takes the address of a caller’s aggregate and an integer from a typed slot. The linked function assigns the integer to a nonvolatile bit-field, reads that field again and returns its declared read type. The caller must supply an initialized, writable storage unit because the assignment preserves the bits outside the selected window.

[One path traversal](../LeanC/Native/NestedFields.lean#L23) starts with a local object or a dereferenced parameter. The [location theorem](../LeanC/Native/PackedCall.lean#L504) identifies the same byte and bit positions as LeanC. The scalar and packed writers use [the same store and return](../LeanC/Native/ParameterReturn.lean#L66). The [callee proof](../LeanC/Native/PackedCall.lean#L556) applies the existing packed assignment rule, reloads the pointer after the store and recovers the full updated carrier and write permission after frame release.

[Coverage](../LeanC/Native/PackedCall.lean#L706) links the function, allocates the caller’s object and initializes the selected carrier for every admitted input. [Correctness](../LeanC/Native/PackedCall.lean#L718) covers every matching state of the delivered call. It gives an empty trace, the converted result, preservation of earlier caller temporaries and [the exact store between the two frame transitions](../LeanC/Native/PackedCall.lean#L539). The target bound is seven transitions, eight bytes for the pointer plus the integer parameter’s size, and zero retained bytes.

[The example](../Examples/NativePackedCall.lean#L307) follows members `[1, 0, 2]` through a struct, a union and a struct. A U64 input replaces the low five bits of a U16 carrier at byte ten. The S16 result is the input modulo 32. The other eleven bits retain their initial values. The [source limits](complexity_extensibility.md#the-cost-of-a-packed-writer) hold independently of this target proof.

**Scope.** The pointer designates the start of an existing aggregate. Effectful arguments, a second packed call consuming the updated object and execution from a stored caller’s entry point remain open.

#### Passing an updated value to a call

The library composes a store with a unary integer call whose argument reads the new memory. Both operations refer to the original typed expressions. [The common operand proof](../LeanC/Native/IntegerCall.lean#L540) identifies the actual argument value after conversion and preserves other temporaries. [The common call proof](../LeanC/Native/IntegerCall.lean#L643) supplies parameter binding and result preservation. The read is silent and preserves memory. Each producing or consuming function may allocate and release a parameter frame and must preserve the caller’s old blocks. The caller performs the store.

- [Packed fields](../LeanC/PackedCall.lean#L94) allow a direct integer write or a checked call result. A second declaration can read an overlapping slice of the same unit. For an initial word of zero and input 1, negating the low byte writes 31 to the unsigned five-bit view. Reading the signed three-bit view gives −1. Conversion to U8 gives 255, so a second call to the same function returns −255. [The delivery proof](../LeanC/Native/PackedCall.lean#L345) includes the actual store, permission to read and write the updated word and the consumer’s return register. [The example](../Examples/NativePackedCall.lean#L142) proves a bound of 19 transitions and one additional live byte.
- [Separate packed words](#packed-fields-in-separate-storage-units) can belong to the same local object. The source constructor needs the prior contents of the second unit and proof of byte separation. [Argument uniqueness](../LeanC/Native/PackedCall.lean#L279) proves that fixing the initial memory, paths and stored value fixes the argument even across different consumer contracts.
- [Computed heap addresses](../LeanC/CallStore.lean#L129) may follow two independent paths of the same fixed-width integer type. They can start at different positions or generations in one heap. Each path must end at a live interior element. The [original single-path constructor](../LeanC/CallStore.lean#L183) specializes this rule. In [the example](../Examples/SourceCallStore.lean#L172), the path reaches one past the end, then selects the first element for a singleton and the penultimate element otherwise. The first call computes `-n`. The assignment narrows it to U16. For `n = 65536`, the second call receives zero. [The example](../Examples/NativeCallStore.lean#L104) proves a bound of 21 transitions and eight additional live bytes.

[The two-path example](../Examples/SourceCallStore.lean#L245) performs the same store and passes the first element to an identity function. Initially only that element is known, with value 123. For lengths 1 and 2, the write reaches it and the function returns 65535 and 65534 respectively. For every length of at least 3, it returns 123. [The Clight execution](../Examples/NativeCallStore.lean#L130) preserves both values, with at most 20 transitions and eight additional live bytes.

[The source condition](../LeanC/PointerConstruction.lean#L265) concerns the input slots selected on each branch. A shared slot must denote the same generation and starting position for both paths. [The equivalence proof](../LeanC/Native/PointerConstruction.lean#L63) constructs one matching set of temporaries and rules out inconsistent bindings in any realizing heap. The final cells can differ even when the base is shared. [The delivery proof](../LeanC/Native/HeapCallStore.lean#L272) preserves the known contents of the updated heap and both pointer inputs across the consumer. Its transition bound adds the producer’s argument tests, each path’s own test bound and 19.

These examples have an empty trace and retain zero additional bytes. The caller's object is live on entry. These are expression statements with constructed entry states for every input. Proofs of the enclosing caller’s linkage and program entry remain separate. [LeanC costs](complexity_extensibility.md#charging-a-load-inside-a-call) · [Lowering comparison](program_as_proof_audit.md#does-a-load-used-as-an-argument-need-a-new-call-compiler)

#### Writing a packed field

[The source update](../LeanC/PackedStore.lean) replaces exactly the declared bit window. For every bit outside that window, the new bit equals the previous bit. [`Written.exactStore`](../LeanC/Native/PackedStore.lean) identifies the word stored in CompCert memory. [`initialized_after`](../LeanC/Native/PackedReload.lean) uses the actual store and load to establish the following read. This proof works for an ordinary integer right operand and [a checked integer call](../LeanC/Native/PackedCall.lean). Both use [`bitAssignment`](../LeanC/Native/CertifiedUpdate.lean#L39) for the same registered destination. The call proof uses preservation of the initialized carrier and write permission through the temporary parameter frame.

In [the source example](../Examples/SourcePackedCall.lean) a U64 argument is converted to a byte and negated in a signed I32 callee. Writing the result into a five-bit field and reading it back requires 16 source work units and one scratch cell. The [execution theorem](../Examples/NativePackedCall.lean) starts from a linked expression entry state for every input. It proves the exact two-byte store at byte offset ten, the resulting load, the returned temporary, an empty trace, at most 13 Clight transitions, one extra live byte and zero retained bytes. The original aggregate is already live at entry.

A later access may change the field selector. [`SameCarrier`](../LeanC/PackedStore.lean#L273) requires a common declared root, layout, byte offset and storage width. The two slices may overlap. [`Updates`](../LeanC/Native/PackedReload.lean#L428) proves that the exact word is writable after the first assignment. The second access uses its own declared position, width and signedness. A [read or direct write](../Examples/NativePackedCall.lean#L67) and [two call assignments](../Examples/NativePackedCall.lean#L108) exercise these rules.

In the two-call case, [the source constructor](../LeanC/PackedCall.lean#L71) requires compatible function definitions and a proof for the combined charges. [The library](../LeanC/Native/PackedCall.lean#L191) supplies an entry state for each input, then proves the result from every matching entry. The first call writes its result through the unsigned five-bit view. The second produces the value for a signed three-bit assignment. Both callees preserve caller memory. Each store acts on the word present when that call returns. The concrete example has an empty trace, at most 22 Clight transitions, at most eight additional live bytes and zero retained bytes. [LeanC charges](complexity_extensibility.md#consecutive-packed-assignments) are computed before this proof.

[`certifyBitUpdateIn`](../LeanC/Native/CertifiedUpdate.lean) takes the original field path and a `CheckedInteger` expression. The frame must contain the correct initialized carrier and permit writing it. `initialize_writable_field` proves these conditions after allocation and initialization. The right operand must have matching input temporaries. The certificate derives the Clight value and cast from those conditions. [Conversion proof](../LeanC/Native/BitConversion.lean)

For a source value `x` and width `w`, the result consists of the low `w` bits of `x`, interpreted with the declared signedness. The [assignment proof](../LeanC/Native/BitAssign.lean) establishes a unique successor with unchanged temporaries and no events. [Reload](../LeanC/Native/BitReload.lean) accounts for truncation to the carrier width. [`Written.neighbor`](../LeanC/Native/FieldUpdate.lean) preserves a previously evaluated disjoint slice of the same carrier on either side of the write. Overlapping slices can change.

The [nested example](../Examples/NativeUpdates.lean) sequences the exact statements delivered by the two prepared constructions. It assigns any U64 input to the five-bit unsigned field at byte 10, then executes a second statement to read it. For every initial 16-bit carrier the destination receives the U64 input modulo 32. The assignment alone takes one Clight transition. The full sequence has a bound of four transitions including sequencing, zero additional live bytes and zero events. This is a theorem about these two expressions and the Clight statements consuming them. General assignment syntax, volatile storage and effectful right operands need further work.

#### Packed fields in separate storage units

[`CarrierAfter`](../LeanC/PackedStore.lean#L363) uses the existing typed paths with one common root and layout. [Its domain](../LeanC/PackedStore.lean#L384) has three cases.

| Byte ranges of the two units | What the caller establishes in LeanC | Word used by the second access |
|---|---|---|
| Equal offset and size | [`SameCarrier`](../LeanC/PackedStore.lean#L273) | The result of the first bit insertion, even when the two bit windows overlap |
| Disjoint in either order | [`Separate`](../LeanC/PackedStore.lean#L315) and an in-range initial word for every input | That initial word, preserved through the first store |
| Intersecting ranges of different extents | [`Overlap`](../LeanC/PackedStore.lean#L335) and initial bytes outside the first unit | [`merge`](../LeanC/PackedStore.lean#L342) uses the stored bytes inside the intersection and preserves the others |

At a call site, pass [`.same shared`](../Examples/SourcePackedCall.lean#L251) where the read previously took a bare `SameCarrier` proof. For [the separate case](../Examples/SourcePackedCall.lean#L388), pass `.separate apart init` and index the second operation by its independent input word. For [unequal intersecting ranges](../Examples/SourcePackedCall.lean#L543), use `.overlap wider outside` where `outside` supplies the unchanged bytes by position in the second unit. All three use the same assignment and call builders.

The position and width of the bit window determine the bits replaced within a word. The **byte range of the whole word** determines what another load observes. The source relation fixes every byte in the intersection. The [initial memory](../LeanC/Native/PackedReload.lean#L187) must give writable access to the second unit and supply its bytes outside that intersection. When the first store covers the second unit, the second view requires no independent initial value.

[`CarrierAfter.initialize`](../LeanC/Native/PackedReload.lean#L235) establishes simultaneous access to both units in one allocated frame. [`Separate.preserved`](../LeanC/Native/PackedReload.lean#L167) relates source byte sizes to CompCert memory chunks and applies preservation of a load across a disjoint store. [`Updates`](../LeanC/Native/PackedReload.lean#L428) requires a matching initial state for each admitted next access. The additional condition on the initial memory changes no code or charge. Every matching state must support the second operation.

[The example](../Examples/SourcePackedCall.lean#L355) uses the same five-bit field of a record twice. The record occurs directly in the outer struct and inside its union. The two 16-bit words start at bytes 2 and 10 of the same block. A unary call supplies a value to store at byte 10. The word at byte 2 is an independent input.

| Next operation | Clight result | Transition bound | Peak additional live bytes |
|---|---|---:|---:|
| [Call on the earlier field](../Examples/NativePackedCall.lean#L231) | Negate the low five bits of the word at byte 2 after conversion to U8. Preserve both words as they were after the first store. | 19 | 1 |
| [Store a second call result](../Examples/NativePackedCall.lean#L258) | Replace only the low five bits at byte 2. Preserve the result at byte 10 and all other bits of both words. | 22 | 1 |

Both examples have an empty trace and zero additional live bytes on exit. The [source limits](complexity_extensibility.md#charging-a-load-inside-a-call) apply before requesting either statement. The calls preserve the caller’s blocks. The two assignments belong to the caller.

#### Overlapping storage units of different sizes

[The union example](../Examples/SourcePackedCall.lean#L472) reuses [the signed record](../Examples/SourceFields.lean#L106). The three-bit signed member begins at bit four of byte one. A second union member covers the whole 16-bit word starting at byte zero. Each source construction requires constant work and storage for the combined operations, including both calls.

| Order | What LeanC establishes before lowering |
|---|---|
| [Write the signed member, pass the full word to a call](../Examples/SourcePackedCall.lean#L548) | For every input the word is the original low byte plus 256 times the updated high byte. For an initial word of 37 and a call returning −1 the new high byte is 112. The argument is [28709](../Examples/SourcePackedCall.lean#L594). Lean [excludes reusing the old word](../Examples/SourcePackedCall.lean#L600). |
| [Write the word, pass the signed member to a call](../Examples/SourcePackedCall.lean#L563) | The second carrier is the upper byte of the stored word. [The argument](../Examples/SourcePackedCall.lean#L583) is the signed three-bit window starting at bit 12, before conversion to the parameter type. |

On x86-64, [the encoded bytes](../LeanC/Native/PackedStore.lean#L193) follow little-endian order. [The first store](../LeanC/Native/PackedStore.lean#L213) fixes its own bytes. [The remaining bytes](../LeanC/Native/PackedReload.lean#L211) survive the store. [The reload theorem](../LeanC/Native/PackedReload.lean#L355) recovers the actual typed load and permission for another write. [Uniqueness](../LeanC/Native/PackedReload.lean#L323) rules out choosing another word for the same entry memory and first store.

[Both clients](../Examples/NativePackedCall.lean#L169) request the existing delivery theorem. [The first corollary](../Examples/NativePackedCall.lean#L174) recovers both final loads and the exact U64 return for every input. The trace is empty. The Clight execution takes at most 19 transitions, with a peak of eight additional live bytes and zero on exit. [The sequence equality](../Clight/CompCert4LeanProbe.lean#L2495) shows why the mathematical byte merge adds no instructions. It explains which value the existing load retrieves.

## Array fields and computed subscripts

The [member encoding](../LeanC/Clight/CompositeDeclarations.lean) derives a Clight array from an existing `CGlobalStaticMemoryBlock α n` member of a struct or union. The positive length and scalar type determine its size and alignment. The enclosing object determines lifetime. [Element layout](../LeanC/Native/ArrayField.lean) proves containment in the selected array and in its parent, even at a nonzero offset. [Array decay and loads](../LeanC/Native/ArrayElement.lean) use the actual Clight field expression, cast the checked index to U64 and scale by the size of the element. Both inherited and explicit volatility exclude a plain read.

[Array construction](../LeanC/ArrayConstruction.lean) shares the scalar field path and layout checks. Every known cell must fit the element type. The source proof requires a known cell at the chosen index on each input. [Coverage](../LeanC/Native/ArrayConstruction.lean) derives a single matching frame for all known cells on that input and proves it can be released. The witness may fill unspecified cells with zero. The read proof assumes only the selected cell and does not require these zeros. [An example](../Examples/SourceArrayField.lean) proves the negative branch cannot be admitted if element zero is missing.

[Initialization](../LeanC/Native/ArrayContents.lean) stores the elements in order and proves that stores to distinct elements preserve earlier values. [Fixed and computed reads](../LeanC/Native/CertifiedArrayField.lean) only require the selected element to be initialized. A runtime index must be nonnegative and strictly below the array length before the U64 conversion. In [the nested example](../Examples/NativeArrayField.lean), three U16 elements occupy bytes 6 through 11. Byte 12 is outside the array even though another member starts there. The enclosing block’s permissions alone would allow crossing this boundary.

[Effectful subscripts](../LeanC/Native/EffectfulIndex.lean) run once. For every possible result, the proof must establish the bound and the load in the resulting memory. The selected member or global value may depend on the call’s effects. The default global observation still requires the selected value to agree with its initializer. [The linked example](../Examples/NativeArrayAfter.lean) uses a local array and a function with a real I32 parameter. Lean derives the value, trace and budget, proves frame release remains possible, and rules out all element reads after release. The proof covers the expression in an initialized frame. It does not claim program startup, a generated initializer or a machine-code cost bound.

### Reading a table modified by the index

[`Static.Initialized`](../LeanC/Native/StaticStorage.lean) distinguishes a global’s declaration and permissions from its current contents. Its default is the initializer. [`Initialized.store`](../LeanC/Native/StaticConstruction.lean) derives a successful write to a writable table and preserves the typed loads at all other positions. Strings are excluded. [`computed_current`](../LeanC/Native/ComputedIndex.lean) proves the type, address, absence of wraparound and load for the actual contents.

[The source proof](../LeanC/StaticConstruction.lean) describes the updated vector, the signed return and its use as a valid index. [`Copy.returns`](../LeanC/Native/StaticConstruction.lean) uses [`Returns.afterStatement`](../LeanC/Native/CallResources.lean) for any ordered sequence of copies. [The caller](../LeanC/Native/CallIndex.lean) combines the typed empty-argument call and `certifyStaticAfterIn` for that same global. The library constructs matching memory for every valid table and proves the exact stores, final cells, result temporary, silent trace and bounds from every matching state. An input different from the declared initializer can require prior writes.

For the [registered entry](../Examples/SourceObjects.lean), the initializer alone supplies the initial contents. [`deliverSteps`](../LeanC/Native/StaticConstruction.lean) checks that the function list is the singleton definition and the pool contains its entry. The body determines the actual initializer. The program proof forces entry slot zero. `Copy.correct` proves existence of a Clight initial state and total correctness from every initial state under `step1`. The final state records the signed result and exact memory update. The [two-write client](../Examples/NativeArrayAfter.lean) uses the same construction as a call in a subscript and as the complete program. It obtains code from the library without supplying a Clight instruction or proving its execution.

## Static strings and integer tables

A string occupies its UTF-8 byte length plus one. The initializer preserves every encoded byte, including embedded zeros, and appends the final zero. For example, `"é"` has bytes 195, 169 and 0, and the empty string has one byte. The expression type and literal storage cost use the same extent. An integer table contains exactly the declared vector of in-range elements. The selected 64-bit target bounds the static byte extent. [Lean literal representation](../LeanC/Literals.lean) · [Checked storage and indexing](../LeanC/Clight/StaticLiterals.lean)

### Direct Lean proof on x86-64

[`Static.fromExpr`](../LeanC/StaticSource.lean) takes an existing `CExpr.lit` and retains its accepted string or integer vector. The remaining size check requires a nonempty object whose extent fits the target. `Static.Selects` also checks that the original `CExpr.index` uses this base, element type, length and index. [The example](../Examples/NativeStatic.lean) certifies an I16 table containing −32768 and a string with multibyte UTF-8, an embedded zero and a final zero.

[Pool installation](../LeanC/Native/StaticPool.lean) assigns global symbols in declaration order after the input slots and the expression result. `realized` derives a shared initialized memory for the whole list, unshadowed symbols and preservation through entry to and exit from a scalar frame. Distinct entries have distinct blocks even if their contents agree. `poolBytes` accounts for the bytes in every initializer. The storage fragment has no executable entry point. Integrating general globals and functions still needs a linker proof.

At the lower level, install [`Static.global`](../LeanC/Native/StaticLayout.lean) under the identifier supplied to the certificate. [`global_initialized`](../LeanC/Native/StaticStorage.lean) derives validity, permissions and all element loads from CompCert's definition map and initial memory. Strings start read-only and integer tables start writable. The [load proof](../LeanC/Native/StaticLoads.lean) relates signed byte and halfword loads to CompCert's unsigned initializer facts. `init_exists` proves existence of initial memory for programs in which every variable definition is such a literal. Functions are unrestricted. For other programs the theorem needs successful initialization of the surrounding program. [Frame entry and release](../LeanC/Native/StaticLifetime.lean) preserve contents and permissions. A later write to a table requires a proof reflecting its current contents.

[The index theorem](../LeanC/Native/StaticIndex.lean) uses the actual Clight array-to-pointer conversion, pointer addition and dereference. It covers a U64 Clight index with a proved value. Lean proves a one-past address is representable and cannot be read. `CExpr.index` holds a `Fin` constant. [`static_index_in_frame`](../LeanC/Native/CertifiedStatic.lean) starts at global initialization, allocates any duplicate-free frame whose names leave the global visible and proves the result for all Clight executions of the assignment. The assignment leaves memory unchanged, takes one transition and adds zero live bytes. The theorem also proves the global survives frame release. `globalBytes_exact` separately identifies the initializer's byte extent.

#### Computed indexing

`CExpr.indexAt` retains both the original static array expression and a fixed-width integer subexpression. [`boundedIndex?`](../LeanC/Allocation.lean) implements the signed check shared with dynamic allocation. [`Static.reads_domain`](../LeanC/StaticConstruction.lean) characterizes when the source read has a result. The selected path must evaluate to a mathematical integer `x` satisfying `0 ≤ x < count`. Negative indices, one-past indices and larger values are excluded. The certified constructor requires this proof for every admitted input. It emits no runtime bounds check.

[Prepared reads](../LeanC/Native/StaticConstruction.lean) derive the destination and the block from the declared scope and pool position. The input type is the source domain. The library supplies every state witness required for delivery. `PreparedRead.implements` gives the resulting statement's behavior for every matching temporary environment. [The source proof](../Examples/SourceObjects.lean) can be checked without CompCert or Rocq.

[`certifyIntegerIndexIn` and `certifyComputedIndexIn`](../LeanC/Native/CertifiedComputedIndex.lean) accept a checked integer and a proved `Control` computation respectively. Both consume the chosen operand directly inside the final assignment. Lean proves that conversion to U64 preserves the in-bounds value, that the scaled offset fits the pointer, and that the dereference selects the original global and the expected element. The symbol must remain visible, the global must still have its initialized contents, and the destination must be fresh for the input bindings. The execution preserves those bindings and memory, emits no events, and satisfies the context's resource rules. A plain arithmetic index costs one Clight transition. A control index additionally charges for every test on the executed path.

[The example](../Examples/NativeIndex.lean) uses the signed I16 table `[-32768, 0, 32767]`. Its six bytes exist before expression evaluation. For every U64 input `n`, `table[n && (n / n)]` returns −32768 in two transitions when `n = 0` and zero in three transitions otherwise. It adds zero live bytes. The proof covers global initialization, the exact evaluation and preservation through frame release. Indices containing certified calls use the separate [effectful subscript rules](../LeanC/Native/EffectfulIndex.lean).

## Dynamic storage and pointer access

[`Heap.Realizes`](../LeanC/Native/HeapRelation.lean) associates each generation in `CHeap` with a distinct CompCert block. A live generation has its payload and eight-byte size header. A retired block keeps its identity and has no permissions. [`Heap.Agrees`](../LeanC/Native/HeapContents.lean) relates known source elements to loads in that same memory. It lets a client know a subset of the contents. Introducing a fresh generation clears any claims about its values.

[`Heap.ValidContents`](../LeanC/HeapSource.lean) checks that each known in-bounds element of each live allocation fits its scalar representation. [`Heap.contents_iff`](../LeanC/Native/HeapCoverage.lean) proves that this condition is necessary and sufficient for a matching memory under the library's block numbering. It builds a single memory for all known cells, starting from any initial memory. For example, [`invalidOther_rejected`](../Examples/SourcePointers.lean) rules out a U16 array claiming 65536 in the second element even though the first element reads correctly.

[Pointer delivery](../LeanC/Native/PointerConstruction.lean) derives the input temporaries, destination and witness memory for every input of the prepared construction. The execution proofs apply to every state satisfying the entry conditions. The witnesses show those conditions are satisfiable. Executing the actual allocation and release is a separate theorem. [`delivered_body`](../Examples/NativeOffset.lean) identifies the delivered store and read with the exact statements in that program.

The [pointer read](../LeanC/Native/CertifiedPointer.lean) starts with `CExpr.deref (.var r)`. The source index is signed. The input must identify a live generation of the exact scalar declaration, a successful bounded lookup and a known value. The Clight temporary must contain the corresponding pointer. Lean proves the unsigned offset without wraparound and the unique result of `Ederef`. Integers use their declared signedness. Binary32 and binary64 reads preserve the exact bit pattern. [Exclusion proofs](../LeanC/Native/PointerRead.lean) rule out evaluation at null, at the one-past address, with insufficient alignment or through a retired generation. A fresh payload may load as `Vundef` in Clight. It cannot supply an initialized scalar.

[`certifyHeapStoreIn`](../LeanC/Native/HeapAssignment.lean) accepts an integer pointer slot and a checked integer expression. The actual `Sassign` converts to the destination type and updates source contents and CompCert memory together. The proof establishes the next read's precondition, including for fresh storage. Other elements in the block and elements of distinct generations retain their known values. A read or store through a variable costs one transition and adds zero live bytes.

[`Heap.Pointer`](../LeanC/PointerConstruction.lean) covers typed pointer variables, nested `CExpr.ptrAdd` expressions and pointer-valued `CExpr.tern`. Each displacement can use checked integer operations, casts and conditional control. The source judgment adds the signed mathematical value in elements. The starting position and every intermediate result must be in the same allocation at an index between zero and the count, inclusive. An invalid intermediate address cannot be repaired by a later addition. The Clight entry state supplies the selected base pointer and integer bindings alongside the heap correspondence. [The actual `Oadd`](../LeanC/Native/PointerOffset.lean) scales by the pointee's CompCert size. Lean proves that the modular calculation, including the U64 conversion of negative displacements, yields the intended unsigned byte offset.

[Address validity](../LeanC/Native/PointerValidity.lean) includes an alias theorem for live arrays of the same scalar declaration. Target addresses coincide exactly when the generation and element position agree. The one-past pointer is weakly valid. Its scalar load and every store fail. [`certifyPointerIn`, `certifyPointerReadIn` and `certifyPointerStoreIn`](../LeanC/Native/CertifiedOffset.lean) expose formation, initialized scalar reads and integer assignments. Each charges at most the sum of the displacement test bounds plus one transition and adds zero live bytes. [Scalar stores through computed pointers](../LeanC/Native/PointerConstruction.lean) also accept checked binary32 and binary64 operands. They prove the updated partial heap and subsequent [reload](#ordinary-scalar-stores-and-reloads). Effectful displacements, general pointer subtraction and type-punning require further proofs.

### Choosing a pointer before an access

Consider the [source construction](../Examples/SourcePointers.lean#L90) for an array of `n` elements, where `n` is a positive signed I64. It forms the pointer for the following read.

```c
*((n - 1) ? p + (n - 2) : p + 0)
```

For `n = 1`, only `p + 0` needs to be defined. On the other inputs the first arm receives evidence that `n ≥ 2`. [Changing the guard's meaning by swapping the arms](../Examples/SourcePointers.lean#L186) makes the singleton case impossible. The [standard source bound](../Examples/SourcePointers.lean#L178) is eight work units and zero temporary cells. The guard costs two, the decision one, the more expensive pointer arm four and the load one. The array already exists. Allocation and release have separate charges.

The two arms can use [different typed slots](../Examples/SourcePointers.lean#L232) of the same pointee declaration. [`Pointer.atRoot`](../LeanC/PointerConstruction.lean#L25) expresses a requirement on the selected slot. It replaces the old unconditional `Pointer.root` projection. A defined input determines the slot uniquely. The live generation, extent and starting position refer to that slot. The proof of [covered delivery](../LeanC/Native/PointerConstruction.lean#L154) constructs a matching state for every input and proves the type, exact address, silent steps and destination update for every matching state.

[Direct and computed accesses](program_as_proof_audit.md#do-direct-and-computed-pointers-duplicate-lowering) share the same Clight statement builders. The emitter places the consumer in each arm and uses the existing guard lowering. Only one arm executes. An effectful guard or arm needs a further rule carrying its resulting state into the access.

### External allocation calls

[`Executes.externalCall`](../LeanC/Native/ExternalCall.lean) requires a visible symbol resolving to the right function, the exact converted argument list and a proof of the silent external outcome. It accounts for the call, external transition and return. [The malloc and free proofs](../LeanC/Native/HeapCalls.lean) instantiate this rule with CompCert's semantics. A granted request supplies the bounds for converting the evaluated count to U64 and multiplying by the scalar stride. [The memory proof](../LeanC/Native/HeapBudget.lean) counts the header and payload exactly. This model measures transitions and accessible bytes at Clight states. Physical allocation latency and host allocator overhead need a separate model.

| Lean theorem | Input and guarantee |
| --- | --- |
| [`Examples.NativeHeap.run`](../Examples/NativeHeap.lean) | The same four statements for every positive signed 64-bit input in a temporary. In a linked environment, allocate `n` U16 elements, store `n` into the first element, read back the converted value and free the block. At most 14 transitions including sequencing. |
| [`Examples.NativeHeap.all_starts`](../Examples/NativeHeapMain.lean) | A closed `main` for each such input. It sets the temporary from a literal. Every initial state reaches a final state returning `n % 65536` in at most 21 transitions. `initialized` and `execution` also exhibit initialization and a run without relying on any host provider. |
| [`Examples.NativeHeap.runAt`](../Examples/NativeHeap.lean) | For arbitrary certified write and read paths reaching the same live element, charge 14 transitions plus both paths' test bounds. |
| [`Examples.NativeOffset.complete`](../Examples/NativeOffset.lean) | A second closed program sets the same input, writes through `(p + n) + (n - 1 ? -2 : -1)` and reads through `p + (n - 1 ? n - 2 : 0)`. Both select the penultimate element or the only element. The program returns `n % 65536` within 23 transitions. |

These theorems prove an empty trace, a peak of at most `2n + 8` newly accessible bytes and zero retained bytes. The example context adds a zero-event limit. These programs take the granted path. The [historical allocation contract](rocq_lessons.md#the-combined-claim-to-recover-in-lean) also required separate volatile-input and refusal paths. [Resize and remaining obligations](allocation_contract.md#compcert-memory-and-execution)

### Source contracts for allocator calls

[LeanC construction](allocation_contract.md#resource-proofs-before-lowering) proves the guard, growth requirements and changes in live cells. [The lowering](../LeanC/Native/AllocationConstruction.lean) restricts the integer environment to declared slots, chooses fresh result and copy temporaries and proves the resulting statement correct for every matching memory. The coverage proof installs malloc and free before constructing heap blocks. The allocation and resize examples use the delivered statements with an extra event limit. For the standard context, `fresh.deliver .nil` and `resize.deliver .nil` need no client proof about Clight. The external symbols are fixed by this harness. General linking and temporary reservation across an enclosing function remain open.

### Guarded resize

[`Resize.request`](../LeanC/Native/ResizeBranch.lean) proves the outcome for an existing live allocation and a guard whose decision agrees with the allocator reply. A denied, invalid or empty request skips the operation. A grant requires linked allocation and release functions, a pointer to the original block, checked old and new counts and distinct temporary slots. The [statement](../LeanC/Native/ResizeStatement.lean) allocates a fresh block, [selects the smaller byte extent](../LeanC/Native/CopyLength.lean), [copies one byte per iteration](../LeanC/Native/CopyLoop.lean) and frees the original block. The [memory proof](../LeanC/Native/ResizeMemory.lean) gives typed readback for initialized elements of the same scalar kind in the common prefix, an uninitialized tail, permission revocation for old aliases and preservation of unrelated blocks.

The [U16 example](../Examples/NativeResize.lean) starts with one element. A signed 64-bit count and signed 32-bit admission input decide the outcome. For a requested payload of `b` bytes, the guarded sequence has a Clight bound of `6b + 20` transitions, at most `b + 8` newly accessible bytes including the header, and zero events. The copy itself takes `6 * min(oldBytes, b) + 7` transitions including length selection. A zero-size request leaves the original live. These are [target measurements](ideas.md#computational-complexity-belongs-to-leanc).

### Conditional allocation

[`Heap.request_statement`](../LeanC/Native/AllocationBranch.lean) requires a proof that the guard is nonzero exactly when the existing `CAllocationResult` supplies a block. Only that path requires the linked allocator and a valid byte calculation. The other path reaches `Sskip` with every temporary, memory permission and source generation intact. CompCert's built-in malloc models successful allocation. The program makes the admission decision before calling it.

The [U16 example](../Examples/NativeAdmission.lean) starts with a signed 64-bit count `n` and a signed 32-bit admission input. Lean proves the guard `n > 0 && reply` agrees with the result of `CHeap.allocate` for every such pair. Even the maximum positive count fits in U64 after multiplication by two. The example proves the following bounds through the end of the allocation statement. All paths have an empty trace.

| Path | Clight transitions | Peak and retained new bytes |
| --- | ---: | ---: |
| Nonpositive count | 2 | 0 |
| Positive count, zero reply | 3 | 0 |
| Positive count, nonzero reply | At most 6 | At most `2n + 8` each |

`nonpositive` needs only the count temporary. `rejected` needs no allocator binding. The granted path leaves the new block live for the caller. The closed examples above prove separate store, read and release sequences. The next step for this example is to combine input events, admission and the complete allocation lifecycle in one program.

### Volatile scalar globals

[The source interface](../LeanC/Native/CertifiedVolatile.lean) uses a scoped `CVarRef` with the existing volatile qualification. A read converts the variable to its unqualified scalar type in `CExpr`. A store supplies the destination reference and a checked right operand. The integer store includes conversion to the destination width. The general scalar store takes an operand already converted to that declaration. The certificates contain the actual `Sbuiltin` statements for `EF_vload` and `EF_vstore`.

[Initialization](../LeanC/Native/VolatileGlobal.lean) establishes the symbol, extent and `Nonempty` permissions of the global. Ordinary memory loads and stores cannot access that block. [The transition proofs](../LeanC/Native/VolatileStep.lean) require an unshadowed symbol for the global constructor. They also apply to a proved aligned, addressable volatile place at an offset. Each operation takes one step, preserves CompCert memory and produces one event. The store event contains the converted value. A read records the entire reply, including bits discarded by narrowing. Binary32 and binary64 preserve the incoming payload.

**64-bit integer input condition.** On this target, CompCert's `Mint64` volatile load accepts a pointer to a public symbol as well as a numeric reply. [`load_iff`](../LeanC/Native/VolatileEvent.lean) covers both. `numeric_required` proves the exact condition under which all replies have the promised numeric form. For signed or unsigned 64-bit loads this requires no public symbols. An empty public list suffices. Other integer widths, floating reads and numeric stores need no such restriction.

[The conditional example](../Examples/NativeVolatile.lean) reads `flag ? data : -1` using signed 32-bit inputs and writes the result converted to U8. With a zero flag it emits just the flag input and the output byte 255. Otherwise it emits the flag, the data input and the low byte of the data. The [fixed program](../Examples/NativeVolatileMain.lean) returns the signed result. Its three globals already exist at entry. Every initial state has total correctness, every prefix can finish, every final path has the specified trace and value, and the run takes at most 12 Clight transitions with unchanged memory and at most three events. [`every_input` and `observations_iff`](../Examples/NativeVolatileRuns.lean) construct a 12-step run for every allowed input sequence and establish equality of the two sets of observable outcomes. The theorems are parametric in CompCert's external provider. These builtins need no user-supplied replies from a provider.

[Effectful logical operators](../LeanC/Native/ShortCircuit.lean) reuse the original `CExpr.binop` and its integer signatures. In [the volatile example](../Examples/NativeShortCircuit.lean), `flag && data` reads the second input only for nonzero flags. `flag || data` reads it only for zero flags. The proof relates the selected trace to the normalized signed I32 result and checks both operators against a nine-step, two-event bound with no new live bytes. The skipped global in `-1 || data` needs no lookup or storage evidence.

Volatile aggregate fields, bit-field access strategies and general source calls still require proofs.

### Calls inside expressions

[`certifyNullaryIn`](../LeanC/Native/CertifiedCall.lean) takes an existing `CFunctionType` with an empty parameter scope, no variadic arguments and a fixed-width integer result. It constructs the corresponding `CExpr.invoke` with an empty argument list and the declared costs of its LeanC `CFunc`. `nullary_costs` charges one dispatch plus the callee's declared work. The separate Clight theorem counts the actual dispatch and resumption transitions. The lower-level interface requires `MapsSlot` to relate the typed reference’s position uniquely to a Clight identifier. The unary and paired integer constructors build that map and prove the relation. [Resolution](../LeanC/Native/ExternalCall.lean) checks the actual Clight symbol, absence of shadowing, definition, parameter types, return type and calling convention.

For an integer result, [the empty-list comparison](program_as_proof_audit.md#which-files-duplicate-lowering) proves that the typed argument rule with no arguments gives the same caller contract as the nullary rule. The proof covers the source invocation, resource context, bounds, Clight statement, entry condition, trace, result temporary and final memory. The empty-argument adapter now invokes `certifyCallIn` directly. It restricts the precondition to the empty argument list and reuses the code and execution proof.

[The general call rule](../LeanC/Native/CallResources.lean) requires exact argument evaluation and a total execution proof from the callee's `Callstate` to the corresponding `Returnstate`. It allows arbitrary intermediate effects. Every possible result must satisfy the callee's postcondition. Dispatch and resumption add two transitions. [The sum adapter](../LeanC/Native/WideSum.lean) uses [the general binary compiler](../LeanC/Native/CertifiedBinary.lean) with two signed I64 casts. The second operand must preserve the first result. [The source proof](../LeanC/BinaryInteger.lean#L85) shows that the exact mathematical sum fits for every signed I32 pair.

In [the linked example](../Examples/NativeCall.lean), the volatile program body above serves as `sample(void)`. `Caller.initialized` establishes a program with three volatile globals, the callee and a separate `main`. `Caller.resolved` proves the binding and `Caller.signature_iff` excludes every other definition, argument list and result type for that identifier. `Caller.all_starts` includes both calls, the addition and the final conversion to signed I32. If the sum exceeds that range, the proven target conversion applies. The two calls may observe different inputs. The result and bounds are proved for the same histories.

In [LeanC's source model](ideas.md#computational-complexity-belongs-to-leanc), the `sample` contract charges five units for the conditional, three for the assignment and two for the return. A call adds one. The widening sum costs at most 25 units including two casts and one addition. The separate Clight bounds follow below.

| Computation | Maximum Clight steps | Maximum events | Additional peak and retained bytes |
|---|---:|---:|---:|
| Callee from entry to return state | 12 | 3 | 0 |
| One call including dispatch and resumption | 14 | 3 | 0 |
| Sum including both calls and sequencing | 33 | 6 | 0 |
| Complete caller including its own entry and return | 37 | 6 | 0 |

#### Additional resource requirements on calls

[Typed calls](../LeanC/Native/TypedCall.lean#L97) consume source admission and [`CFunc.Accounted`](../LeanC/Func.lean#L866). The latter compares each selected model’s call price with the internal body. A leaf still assumes its contract. [A refused operation](../LeanC/Native/Coverage.lean#L30) cannot receive a certificate by changing the target estimates. The [two-sample argument example](../Examples/NativeArguments.lean#L55) excludes any certificate under five events. [The Clight execution proof](../Examples/NativeArguments.lean#L173) bounds the actual trace for the admitted call. [The source rule](complexity_extensibility.md#requesting-an-additional-source-bound) alone bounds modeled charges.

For the table-writing family below, [`Applied.same_code`](../LeanC/Native/CallIndex.lean#L593) proves that any two admitting contexts and supported history rules yield the same statement and linked definitions for the same source inputs, bodies, slots, order and size measure. Both contexts must satisfy their own requirements first.

#### Ordered writes inside a table subscript

For a registered table writer used in `table[f()]`, [`VerifiedTableRead.implements`](../LeanC/Native/Contract/TableRead.lean) proves the loaded value, final contents and ordered destinations on the same Clight execution. [The history proof](../LeanC/Native/Contract/WriteHistory.lean) observes actual stores even when the external trace is empty and the values stay unchanged. [The call frame](../LeanC/Native/Contract/Nested.lean) separates these writes from any subsequent caller steps. The [two-call test](../Tests/TestNestedHistory.lean) checks the boundary on a shared block.

#### Arguments that change the next input

[The source contract](../LeanC/StaticConstruction.lean#L456) selects a typed producer for each fixed-width integer parameter of a pure scalar consumer. Each producer runs a sequence of copies on one shared writable table and returns a signed I32. Each position converts the return to its own parameter type. The consumer’s proof uses the **actual tuple** resulting from these updates and conversions. Admission requires unique slots, valid contents, and resource proofs for every producer and invocation, the consumer return and the whole call.

[The Clight construction](../LeanC/Native/CallIndex.lean#L375) uses the existing `Arguments` and `scalarCall` rules. [The linker](../LeanC/Native/CallIndex.lean#L407) installs the table, the consumer and each producer once. Earlier results stay in fresh temporaries. [`delivers`](../LeanC/Native/CallIndex.lean#L536) constructs a matching state for each input and proves execution of the very statement delivered, starting from any matching table in the constructed environment. For other input tables the library supplies memory witnesses by filling the writable table. This does not generate a runtime input routine. [`from_initializer`](../LeanC/Native/CallIndex.lean#L557) starts in the actual initial memory when the input matches its contents. [`implements`](../LeanC/Native/CallIndex.lean#L513) also works with other matching environments. It preserves earlier caller slots, witnesses the ordered writes and proves the consumer preserves the blocks live after the last argument.

For argument positions `j`, let `wⱼ` count the copies performed by the producer selected at that position. The [assignment bound](../LeanC/Native/CallIndex.lean#L484) is `Σⱼ (3wⱼ + 6) + 4` Clight transitions. The peak additional bytes are the sum of the parameter widths, with zero retained bytes and an empty trace. [Source complexity](complexity_extensibility.md#resources-at-expression-construction) counts work inside the expressions separately.

| Argument calls from `[2, 0, 1]` | Signed result and final table | Target bounds |
|---|---|---|
| [Two copies twice](../Examples/NativeArrayAfter.lean#L165) | 2 and `[2, 2, 2]` | 28 transitions and 3 bytes |
| [Two copies, then one](../Examples/NativeArrayAfter.lean#L197) | 2 and `[2, 2, 2]` | 25 transitions and 3 bytes |
| [One copy, then two](../Examples/NativeArrayAfter.lean#L220) | 0 and `[2, 2, 0]` | 25 transitions and 3 bytes |

[The two distinct producers](../Examples/SourceCall.lean#L466) occupy slots 2 and 0. Reversing their use changes the observation at the same cost. [The printer audit](program_as_proof_audit.md#which-order-does-the-printer-preserve) also checks what happens if their argument positions stay fixed but the order of execution changes.

[The image](../LeanC/Native/CallIndex.lean#L414) provides one table and two internal definitions. The result concerns a delivered statement in a matching caller, with no assertion about an enclosing `main`. LeanC chooses left-to-right evaluation here and emits sequenced statements. A C printer would have to preserve this order explicitly.

[The nested call experiment](../Tests/TestNestedArgumentHistory.lean) checks why the first return suffices only for straight-line producers without nested calls. On the linked chain 4 → 3 → 0, that cut leaves work inside slot 3. Following the saved caller frame leaves exactly the final return in slot 4. For a direct call in `Arguments.Segments`, the depth criterion requires every recorded successor before the last to remain deeper than the caller.

[Nested write recovery](../Tests/TestNestedWriteSegments.lean) applies the first-resumption criterion to `Arguments.executeObserved`. Each supported direct-call producer proves its ordinary postcondition, stores and frame depth on one execution. The induction consumes this observation at the argument boundary. No equality between elapsed steps and the cap is needed. `execute` retains the consumer result, context requirements and the actual segment partition. `Trial.nested` installs a table, a writer and its caller. The inner assignment to cell 2 remains visible in the thirteen-step direct call. The trial allows any cap of at least thirteen, chosen before applying the call rule. It checks one Clight call. A full argument list with variable-duration producers and automatic derivation of their joint postconditions remains open.

#### Scalar returns over integer parameters

A [checked scalar expression](../LeanC/Func.lean#L425) can be the return expression of a function with any finite list of fixed-width integer parameters. The result can be an integer, a character byte or either floating format. The declaration fixes the parameter positions. The input family supplies the converted parameter values and their ranges. The term specifies a result for each tuple. No proof about Clight instructions is required from the author.

1. [`ScopedDraft.forReturn`](../LeanC/Func.lean#L145) retains every original requirement on the expression and applies the same requirement to the complete activation. This includes one work unit for return and one live cell per parameter. [`scalar_fits_iff`](../LeanC/IntegerCall.lean#L201) gives the exact thresholds for flat caps. [`prepareScalarConstant`](../LeanC/IntegerCall.lean#L195) establishes both constant bounds for an arbitrary fixed tree.
2. [`lowerScalarExprWith`](../LeanC/Native/ScalarExpr.lean#L64) uses one translation with two slot conventions. [`scalar_expr_exact_with`](../LeanC/Native/ScalarExpr.lean#L129) requires that each slot have its declared type and read its specified value. The [reverse theorem](../LeanC/Native/ScalarDomain.lean#L101) assumes defined leaves. With those assumptions an invalid strict conversion has no Clight result, even when nested. The floating-point builders share the same node constructors and value laws as this structural proof. [`ScalarRun`](../LeanC/Native/FloatUnary.lean#L176) specializes `ScalarRunIn` to input temporaries. When using its evaluation proof directly, write `run init`. Lean infers the environment and memory arguments.
3. [`deliverScalar`](../LeanC/Native/IntegerCall.lean#L304) returns the Clight function with its [implementation proof](../LeanC/Native/IntegerCall.lean#L283). A one-function image initializes and resolves the exact body and prototype. For any matching tuple the rule allocates, binds and frees the parameter frame. The result matches the requested scalar observation, including the floating-point bits. The callee preserves previously valid memory and is silent. This is a call contract. Starting a complete program at `main` has additional requirements.
4. [`scalarCall`](../LeanC/Native/IntegerCall.lean#L465) and `callFor` both use the typed argument list and its ordered evaluation. Every argument outcome must meet the callee’s input relation, including after effects. [`scalar_covered`](../LeanC/Native/IntegerCall.lean#L817) supplies matching states automatically for one pure integer argument, including conditionals. [`scalar_implements`](../LeanC/Native/IntegerCall.lean#L844) uses the same function as `deliverScalar` and proves the saved result in every matching caller state.

**Storing a return.** All [`CFunc.Body`](../LeanC/Func.lean#L187) constructors, including integer and floating control, require preparation under `ctx.forReturn`. The signed I32 adapter takes `DefinedI32` in that same context. [`constantReturn`](../LeanC/Func.lean#L172) derives the standard constant bounds from an existing expression proof. Exact caps and further predicates still require proof for the original expression and complete return. The [registry result](../LeanC/Native/Coverage.lean#L491) preserves both checks and gives a covered assignment. A callable Clight function also needs the parameter and return rules above.

The [source example](../Examples/SourceScalar.lean#L161) and [call proof](../Examples/NativeScalar.lean#L89) reuse the same mixed U64/F32/F64 computation as a standalone expression, a function body and a call. Even inputs return the binary64 bits for 0.5 and odd inputs those for 1.0. The [audit](program_as_proof_audit.md#does-a-mixed-scalar-return-need-another-compiler) gives the charges for each use. This example uses the integer interface. [Mixed prototypes](#registered-calls-with-mixed-scalar-arguments) use the same argument traversal. Aggregate results, arbitrary caller linkage and general effectful bodies remain open.

#### Mixed scalar parameters

A function can return a pure scalar expression over any finite list of fixed-width integers, character bytes, binary32 and binary64 parameters. [`ScalarDecl.Arguments`](../LeanC/Clight/ScalarExpr.lean#L47) assigns each position its own input type. An integer comes with a range proof. A floating input is a bit vector of the declared width. [`CheckedScalarExpr.parameter`](../LeanC/IntegerCall.lean#L13) derives a read from that position in the existing typed scope. [`ScalarDecl.Body`](../LeanC/Func.lean#L395) abbreviates the checked expression with these inputs and no other initialized slots. Its type fixes the result function over the chosen input family.

1. Construct the expression using the ordinary scalar operators. For a checked integer or float independent of these parameters, use [`inFrame`](../LeanC/Clight/ScalarExpr.lean#L383). [`EvaluatesIn.unique`](../LeanC/Clight/ScalarExpr.lean#L283) proves uniqueness for a fixed input and environment.
2. Supply `b.Prepared context.forReturn`. [`return_iff`](../LeanC/IntegerCall.lean#L33) retains domain, expression and activation obligations, including any extra source resources. [`return_fits_iff`](../LeanC/IntegerCall.lean#L42) computes the exact thresholds for flat caps. [`prepareReturnConstant`](../LeanC/IntegerCall.lean#L27) proves constant work and space for a fixed tree and inhabited input domain. This stage has no CompCert dependency.
3. [`deliverParameters`](../LeanC/Native/IntegerCall.lean#L231) consumes that proof. Its [result](../LeanC/Native/IntegerCall.lean#L210) fixes the function, prototype, image initialization and symbol resolution. [`parameter_delivery_iff`](../LeanC/Native/IntegerCall.lean#L260) characterizes unique certified delivery in that context. Uniqueness refers to the library’s specified Clight function. Other functions could compute the same result.
4. For every input tuple in the family, the [shared frame theorem](../LeanC/Native/ParameterReturn.lean#L303) binds the actual values, evaluates the lowered expression, returns silently and releases the frame. All blocks valid on entry are preserved. The result includes both the source observation and the stored Clight value. Optional target claims need rules proved for this frame history.

The [source example](../Examples/SourceScalar.lean#L217) computes `x + (double)n < limit` from a binary32 value, a U8 and a binary64 bound. A fourth U16 parameter is unused. Lean derives 11 work units and four live cells. The [function proof](../Examples/NativeScalar.lean#L108) covers every tuple, including NaNs. It bounds this Clight call from `Callstate` by two transitions and 15 fresh bytes with zero retained bytes. The [identity proof](../Clight/CompCert4LeanProbe.lean#L3190) separately establishes exact bit preservation when returning any floating input unchanged.

**Scope.** This proves the callee given already converted arguments. [Registered callers](#registered-calls-with-mixed-scalar-arguments) derive those inputs from their own operand computations.

**API change.** The low-level term now takes a list of explicit scalar parameters. Write `ScalarTerm Γ [] d` for the former `ScalarTerm Γ d`. Existing `CheckedScalarExpr` clients default to the empty list and keep their integer environment. The legacy `tree` and `word` projections and the standalone temporary-based domain theorem apply to that case. The mixed-parameter proof goes directly to the native Clight AST.

#### Registered calls with mixed scalar arguments

A caller can supply any finite list of computed scalar arguments to a registered pure scalar return, including the empty list. The prototype determines the type at every position. The author can use integer and floating conversions, arithmetic and calls inside argument expressions. A required conversion is a checked source operation. The call does not infer a conversion from a mismatched operand.

1. Register the [prepared return](#mixed-scalar-parameters) with [`appendParameters`](../LeanC/Program.lean#L918). [`withParameters`](../LeanC/Func.lean#L754) retains the existing checked body, its input family and the admission proof in `CFunc`. [`parametersAdmission`](../LeanC/Program.lean#L926) also requires the resulting program to satisfy its budget. [`appendParameters_eq`](../LeanC/Native/StaticConstruction.lean#L2088) preserves the old entry and every earlier function and appends the very function returned by `deliverParameters`.
2. Supply [typed operands](../Examples/SourceCall.lean#L1273). [`applyTupleAt`](../LeanC/Program.lean#L666) derives the input when the function accepts all tuples. For a restricted input family, [`applyParametersAt`](../LeanC/Program.lean#L653) requires that the converted arguments give a member of that family on every admitted input. The slot must contain this exact definition. [`asInput`](../LeanC/Clight/ScalarExpr.lean#L43) uses the scalar store representation, including results rounded from integers. [Binding a previously represented input](../Clight/CompCert4LeanProbe.lean#L3276) preserves it exactly.
3. Prepare the caller under its own resource requirements. [`charges_eq`](../LeanC/Program.lean#L525) proves that the derived charge agrees with the source expression priced by the linked definitions for any resource model. The argument computations, activation and dispatch are all charged. The enclosing return also counts. [Source limits for the example](complexity_extensibility.md#charging-a-mixed-call)
4. The same [argument proof](../LeanC/Native/StaticConstruction.lean#L1277) serves the integer and mixed interfaces. It threads memory, preserves earlier temporaries and establishes the exact Clight argument list used by `Scall`. [`resolveReturn`](../LeanC/Native/StaticConstruction.lean#L1875) supplies the linked function and signature. [`frame`](../LeanC/Native/StaticConstruction.lean#L1184) supplies the result and memory after release. [The call-site theorem](../Clight/CompCert4LeanProbe.lean#L3298) identifies every emitted direct call, including sites inside guarded operands. Only the selected paths execute.

The [five-function example](../Examples/SourceCall.lean#L1252) adds the four-parameter comparison at slot 3, then installs the caller at slot 4. Its first argument calls slot 2, which calls slots 0 and 1. Each of the other three arguments calls slot 0. The U16 argument still executes although the comparison ignores its value.

| What is established | Evidence |
|---|---|
| The inputs are binary32 −1, U8 37, binary64 37 and U16 37. The comparison gives 1. | [LeanC input tuple and value](../Examples/SourceCall.lean#L1284) |
| The entry contains direct calls to slots 2, 0, 0, 0 and 3 in that order. | [Actual Clight body](../Examples/NativeScalar.lean#L419) |
| From startup, the program exits silently with 1 within 44 transitions and 15 fresh bytes, with no new bytes retained. | [Progress and bounds](../Examples/NativeScalar.lean#L423) and [exact observable result](../Examples/NativeScalar.lean#L428) |
| Certified delivery exists exactly when the chosen limits cover 42 work units, four live cells and 15 dispatches and returns combined. | [Delivery equivalence](../Examples/NativeScalar.lean#L434) |

**API change.** The low-level `ComputesScalar.apply` takes a [`PreparedReturn`](../LeanC/Func.lean#L442) that retains either form of checked parameter binding. `parameterTerms` now takes the declaration mapping. Existing `applyAt` and `applyArgsAt` clients keep their integer interfaces. A match over `CFunc` must account for `withParameters`.

#### Registering scalar functions with parameters

A parameter list must survive storage as a `CFunc`, even when the expression ignores some arguments. [The source example](../Examples/SourceCall.lean#L794) puts four functions into one registry. The last two have the same type. A caller requiring the sum cannot use the function that returns only its first argument.

| Slot | Parameter types | Result | LeanC work including return | Live parameter cells |
|---|---|---|---:|---:|
| 0 | None | I32 constant 37 | 1 | 0 |
| 1 | U64 | Binary64, 0.5 if even and 1.0 if odd | 12 | 1 |
| 2 | U8, U16 | I32 sum | 6 | 2 |
| 3 | U8, U16 | First argument promoted to I32 | 3 | 2 |

**Source construction.** [`appendScalar`](../LeanC/Program.lean#L940) takes the original checked scalar expression and its `Prepared limits.forReturn` proof. [`ParameterBody`](../LeanC/Program.lean#L432) requires equality with the actual definition made from the typed parameters and their values. A nonempty parameter list alone cannot satisfy this requirement. The [source theorem](../LeanC/Program.lean#L949) characterizes admission by an inhabited domain, expression requirements, activation requirements and the enlarged program budget. [The registry example](../Examples/SourceCall.lean#L811) requires at least 12 work units and two cells.

**Prototype and code.** [`declared_parameters`](../LeanC/IntegerCall.lean#L100) proves that reading the existing `CVarScope` recovers every parameter in order. [`scalar_eq`](../LeanC/Native/StaticConstruction.lean#L1787) proves equality of the entire registered function with the existing scalar compiler for every finite list of fixed-width integer parameters, including the empty list. [`appendScalar_eq`](../LeanC/Native/StaticConstruction.lean#L2077) preserves the old entry and every previous definition. [`scalarDelivery_iff`](../LeanC/Native/StaticConstruction.lean#L1952) proves that the same source conditions suffice for an initialized image with a unique function resolved at the new slot.

**Execution.** [`scalarAt`](../LeanC/Native/StaticConstruction.lean#L1902) proves resolution and execution in that image from the Clight call state for every declared input. The result has its specified scalar representation, the trace is empty, previous valid blocks are preserved and the callee releases its frame. Even the unused U16 in [slot 3](../Examples/NativeScalar.lean#L170) contributes to the three-byte parameter frame.

For one integer argument computed by a prepared control expression, [`deliverScalarCall`](../LeanC/Native/StaticConstruction.lean#L1918) supplies the call statement, a matching initialized state for each input and execution from all matching caller states. The [mixed example](../Examples/NativeScalar.lean#L154) uses the actual U64 parameter and returns the specified binary64 bits. Its Clight bounds are seven transitions, eight peak bytes and zero retained bytes. [The LeanC call bound](complexity_extensibility.md#pricing-a-registered-scalar-helper) is derived independently.

**Scope.** The [original entry still returns 37](../Examples/NativeScalar.lean#L181). The statement calling slot 1 in that example returns a binary64 result to its caller. The [stored integer entry](#computed-arguments-in-stored-entries) below actually executes calls with parameters from startup. The [registered mixed example](#registered-calls-with-mixed-scalar-arguments) uses that same U64-to-binary64 function inside a computed argument and runs from startup through exit.

#### Deriving an integer callee from its source body

[LeanC](../LeanC/IntegerCall.lean) constructs the existing `CVarScope` for any list of fixed-width integer declarations. `ParamValues` indexes each converted value and range proof by its position in that list. `argument` derives a checked read from the position. `BodyFor` abbreviates the existing `CheckedInteger` in that scope. The integer constructor [`definition`](../LeanC/IntegerCall.lean#L215) specializes the [scalar return rule](#scalar-returns-over-integer-parameters). Both `definition` and `callFor` require `b.scalar.Prepared limits.forReturn`. An expression proof under `limits` alone omits the return work and the live parameter cells. [The sum example](../Examples/SourceCall.lean#L124) needs six units and two cells even though its expression costs five units. The library derives constant bounds with `prepareScalarConstant`.

[`functionFor`](../LeanC/Native/IntegerCall.lean) passes the slot convention for local parameters to the shared integer compiler. `returnsFor` proves the result for all supported widths, arities and admitted tuples. It uses the sum of the formal sizes as the frame byte bound. `callFor` consumes the invocation’s resource proof, requires agreement with the actual argument sources, and specializes `certifyCallIn` with that function and theorem. Its entry relation requires a linked function and argument evaluations whose converted values lie in the specified input relation. The callee is silent. Observable operands retain their own traces.

[`definition_correct`](../LeanC/Native/IntegerCall.lean#L871) combines the source and target results for any number of integer parameters, including zero. It proves `functionFor b = (deliverScalar b.scalar ready).val`. The prepared body supplies an inhabited input domain, the expression proof and an executable definition with exact activation costs accepted by the original context. The raw `functionFor` helper constructs syntax without checking the budget. A one-function image has an initial memory and resolves the slot to that definition with the required signature. From the callee’s `Callstate` with any admitted tuple and any initial memory, execution reaches a `Returnstate` with the specified in-range result, an empty trace and the previously valid memory preserved. The parameter frame is released. This proves the definition is callable. [Closed expression registries](#closed-expression-registries) additionally support resolution and startup for parameterless functions. Larger registries containing functions with parameters still need these proofs.

For a single pure integer argument the library also builds the caller’s operand and a matching entry state for each input. The caller reads temporaries and the callee reads a parameter stored in its frame. Both use `integer_exact_with`. The statement theorem applies whenever the symbol resolves to that function and preserves the caller’s bindings.

[The subscript rule](../LeanC/CallIndex.lean) requires the result to select a known cell on each input. [The lowering](../LeanC/Native/CallIndex.lean) proves that the load still sees that cell after the call. For any signed I32 `x < 3`, the [example](../Examples/SourceCall.lean) passes `max(x, 0)` to a U8 parameter, subtracts it from 2 in I64 and reads the resulting index in a three-element U16 array. [Delivery](../Examples/NativeCallIndex.lean) requires no client proof of the callee or load. Recursion, effectful bodies and arbitrary signatures remain outside this constructor.

#### Typed arguments and parameter storage

The [registry theorem](../LeanC/Native/StaticConstruction.lean) distinguishes a [covered assignment](../LeanC/Native/Coverage.lean) for a prepared pure expression from the complete image of a returning sequence. The closed registry rule below also installs multiple pure definitions in the same image. Calls between these definitions remain outside its scope. A unary integer call can refer to a measurement while constructing its syntax. `Prepared.implementation_exact` proves that the executable definition produces that same invocation under the original resource obligation. The table sequence uses its admitted executable definition directly. A measurement alone cannot be registered as an executable body.

[`certifyCallIn`](../LeanC/Native/TypedCall.lean) accepts a nonvariadic `CFunctionType`, a list of certified scalar operands indexed by its `CVarScope`, a scalar result declaration, a LeanC `CFunc` and a proof of the Clight callee contract. The function must resolve in the actual caller environment with the exact Clight prototype. [Arguments](../LeanC/Native/Argument.lean) support all fixed-width integer conversions and operands already at the parameter type, including both floating formats. Other checked scalar conversions can be performed in the operand itself.

[The execution proof](../LeanC/Native/Arguments.lean) sequences the operand statements from left to right. Each operand receives the preceding memory and temporaries. Its entry conditions must hold and later statements must preserve the saved result until dispatch. `Arguments.Eval.exact` proves the Clight argument list has precisely the converted values in that order. The callee proof applies to those values and that memory. `Arguments.nested` proves that the existing call traversal sees every call in every argument, including under conversions.

[Parameter binding](../LeanC/Native/Parameters.lean) allocates distinct blocks for distinct parameter identifiers, initializes each block and proves the values can be read back. [Frame accounting](../LeanC/Native/FrameBudget.lean) uses the sum of Clight object sizes. [`Frame.returns`](../LeanC/Native/ParameterReturn.lean) handles a body consisting of a single expression return. It proves release, preservation of the caller’s existing memory and zero additional live bytes on exit. Clight can advance its next block identifier even after release.

[The second linked program](../Examples/NativeArguments.lean) evaluates `combine(sample(), sample())`. For ordered observations `x` and `y`, the result is the sum of the low 8 bits of `x` and low 16 bits of `y`, promoted to signed I32. `initialized` constructs a valid start and `all_starts` covers every initial state. [LeanC derives](../Examples/SourceCall.lean) 31 work units, two live parameter cells and a bound of six events. `fits_iff` characterizes the permitted budgets before lowering. `charges_preserved` and `run` relate any such proof to the delivered call. Each converted sample costs 12, the callee costs six including its return, and the outer dispatch costs one. In Clight the two samples cost at most 28 steps, the two operand sequences add four, and dispatch, binding, return and resumption add four. With the outer entry and return sequence the bound is 40. The two parameters raise peak additional live storage to three bytes. Both the expression and program retain zero bytes and produce at most six events.

These proofs fix evaluation order in the returned Clight statements. A future printer must preserve this order for effectful arguments. Variadic calls, nonscalar parameters and general program export remain outside this interface.

#### Binary operators with calls

[`certifyBinaryIn`](../LeanC/Native/CertifiedBinary.lean) uses the same saved operands, conversions and sequencing as typed calls. [`BinaryInteger.agrees`](../LeanC/Native/BinaryInteger.lean) relates the rules to the existing `IntegerTerm` source constructors on pure operands. The result must be defined for every pair of values allowed by the two ordered operand contracts. This includes the signed overflow, division and shift premises. The operator rules cover the three arithmetic operations, quotient and remainder, three bitwise operators, six comparisons and both shifts. Logical operators have a separate short-circuit lowering.

[The nested calculation](../Examples/NativeBinary.lean) evaluates one sample, then `combine(sample(), sample())`, and converts both results to U32. [`binary_fits_iff`](../Examples/SourceCall.lean#L322) proves that the original source budget must allow at least 45 units of work, two cells and nine events. The [Clight constructor](../Examples/NativeBinary.lean#L46) consumes that proof. For any admitted limits, `same_code` identifies the statement and `run` covers its execution. For each of addition, subtraction and multiplication Lean proves the ordered observations, the arithmetic result modulo 2³², preservation of old memory and the complete cost. [The limit proof](../Examples/NativeLimits.lean) covers the exact statement in this linked environment. The theorem for the calculation starts at the expression, with a supplied caller and continuation. The two earlier programs also have proofs starting from `initial_state`.

### From source evaluation to assignment or return

For a stored pure expression, [`CFunc.Body.Evaluates`](../LeanC/Func.lean#L263) uses the source judgment of the chosen integer, floating control or scalar construction. [`activation`](../LeanC/CallUsage.lean#L65) gives the unique result on each admitted input and the selected path's work for every size. Returning adds one unit. The parameters occupy one cell each. The declared bounds cover the path even when another arm costs more.

[`consume`](../LeanC/Native/Coverage.lean#L390) passes the selected scalar expression to the statement that uses it. [`Evaluates.selected`](../LeanC/Native/Coverage.lean#L413) proves that the tests lead to that statement with the correct type and value, unchanged temporaries and memory, and an empty trace. This proof is shared by the assignment and return rules.

For an assignment, [`Implements.behavior`](../LeanC/Native/Coverage.lean#L456) supplies matching temporaries for each source input. For every matching state, the delivered statement updates exactly the result temporary, keeps memory unchanged and satisfies the supported history rules. [The guarded example](../Examples/NativeControl.lean#L48) obtains this execution from the certificate. Its [source proof](../Examples/AllocationOperands.lean#L122) already covers the full activation.

### Closed expression registries

A source program can contain one or more parameterless pure expression functions across modules. Its signed-I32 entry can occupy any valid position. The [source client](../Examples/AllocationOperands.lean#L303) constructs `(bundle 2 3).prepareExpressions entryBody`. Lean checks the registry and the numeric bound by reduction. The [target client](../Examples/NativeControl.lean#L134) requests `admitted.deliver` and receives the whole Clight program with a proof about that exact image.

1. [`prepareExpressions`](../LeanC/Program.lean#L1048) requires empty program and module pools, an exact lookup of the entry body, its signed-I32 result declaration and a program budget covering all definitions. Each function already carries its prepared expression and the proof for the complete return. [`ClosedExpression.facts`](../LeanC/Func.lean#L995) rules out calls even inside unselected operands. A typed callee would require a slot in the empty scope.
2. [`closedFunction`](../LeanC/Native/StaticConstruction.lean#L542) returns the selected expression directly in all three cases. [`closedScalar`](../LeanC/Native/StaticConstruction.lean#L547) proves equality with scalar function delivery. The slot conventions agree because an empty scope has no typed references. [`closedReturns`](../LeanC/Native/StaticConstruction.lean#L565) proves the scalar observation for any continuation and memory, including exact floating-point representations under the existing model.
3. [`definitions`](../LeanC/Native/StaticConstruction.lean#L1805) follows the flattened module order. Each slot gets a distinct identifier. [`resolves`](../LeanC/Native/StaticConstruction.lean#L2134) connects the source lookup to that definition in the CompCert global environment. [`initialized`](../LeanC/Native/StaticConstruction.lean#L2142) constructs an initial state at the chosen slot.
4. [`Implements`](../LeanC/Native/StaticConstruction.lean#L2252) supplies execution from every initial state for any external provider. Every step preserves memory. The trace is empty and additional live bytes are zero. For a path with `k` tests, the function takes exactly `k + 2` transitions, including entry and return. Supported pure history rules hold for the full run. [`returns_iff`](../LeanC/Native/StaticConstruction.lean#L2303) characterizes the observable trace and final I32 word in the actual Clight step relation, including existence.

[The example](../Examples/AllocationOperands.lean#L292) has two modules and three slots. [The linked definitions are identical](../Examples/NativeControl.lean#L136) when the entry changes. [The exit theorem](../Examples/NativeControl.lean#L166) distinguishes the results for all executions.

| Slot | Stored body | LeanC work including return | Observable result |
|---|---|---:|---|
| 0 | Short-circuited `0 && (1 / 0)` | 3 | Entry returns 0 |
| 1 | Convert 37 to binary64 | 2 | [Resolves as a binary64 function](../Examples/NativeControl.lean#L158) |
| 2 | Signed-I32 literal 37 | 1 | Entry returns 37 |

[The program cap](../Examples/AllocationOperands.lean#L296) still needs three units of work at slot 2. The program requirement covers the maximum across registered functions. [The execution at slot 2](../Examples/NativeControl.lean#L175) has a separate bound of two Clight transitions.

### Calling a registered expression

[The caller](../Examples/AllocationOperands.lean#L327) constructs `admitted.prepareCall (caller 4) 0 safeBody`. The source proof fixes the definition at slot 0 and derives the invocation using its typed declaration. [`PreparedCall.costs`](../LeanC/Program.lean#L1130) includes return and dispatch, with no parameter cells. [`selectedPath`](../LeanC/Program.lean#L1150) proves that the work on the chosen path, plus these two units, fits the declaration. [`prices`](../LeanC/Program.lean#L1124) derives additional resource charges from the registered bodies. [`limiting_iff`](../LeanC/Program.lean#L1173) shows precisely when an extra cap preserves an already admitted call.

[The existing typed call compiler](../LeanC/Native/TypedCall.lean#L97) receives the return proof and signature of the resolved function. [`PreparedCall.execution`](../LeanC/Native/StaticConstruction.lean#L2392) covers the delivered statement in the same global environment. It proves the scalar result in temporary zero, preservation of every other temporary and memory, an empty trace and the applicable history bounds. The two extra Clight steps are dispatch and resumption. The bounds below include them.

| Slot | LeanC work for the call | Clight transition bound | Result |
|---|---:|---:|---|
| 0 | 4 | 6 | [Signed 0](../Examples/NativeControl.lean#L192) |
| 1 | 3 | 4 | [The binary64 observation](../Examples/NativeControl.lean#L209) |
| 2 | 2 | 4 | [Signed 37](../Examples/NativeControl.lean#L192) |

The first row includes a possible test to normalize the right operand. This guard skips that operand. [The selected source path](../Examples/AllocationOperands.lean#L357) costs three units including return and dispatch, while the caller must admit four. Slot 1 uses the floating control constructor on a scalar leaf. Slot 2 uses the direct scalar constructor. For the same scalar leaf, Lean proves equality of the functions produced by the two routes for [floating results](../Clight/CompCert4LeanProbe.lean#L2303) and [integer results](../Clight/CompCert4LeanProbe.lean#L2320). [The audit](program_as_proof_audit.md#does-linking-the-registry-compile-the-expressions-again) identifies the exact embeddings covered.

### A stored caller as the program entry

A parameterless function can return a call to any checked scalar body in a [closed expression registry](#closed-expression-registries). The caller has access to the global declaration slots. It has zero parameter cells. For instance, [the source client](../Examples/AllocationOperands.lean#L371) uses two modules containing three functions. The following two proofs suffice for a new entry that calls the first function.

```lean
theorem guardCall : registry.PreparedCall (caller 5) 0 safeBody :=
  registry.prepareCall (caller 5) 0 safeBody

theorem guardEntry : guardCall.Entry := guardCall.enter
```

1. [`PreparedCall`](../LeanC/Program.lean#L1104) fixes the callee by typed lookup, derives its result and checks the invocation's resource requirements. The [stored function](../LeanC/Func.lean#L757) uses the same declaration and requires the complete activation to fit. [`stored_price`](../LeanC/Program.lean#L1200) derives the body price even under a model that assigns zero to calls by default.
2. [`Entry`](../LeanC/Program.lean#L1248) also requires a signed-I32 result and the original program budget after appending the caller. The [extended source registry](../LeanC/Program.lean#L1221) keeps every original slot. Its main is the new slot 3. [`linkedIn`](../LeanC/Program.lean#L248) requires the exact definition. A replacement that returns 42 in place of 37 [matches the signature and both costs](../Examples/AllocationOperands.lean#L427) but [cannot supply a program proof](../Examples/AllocationOperands.lean#L434).
3. [`guardEntry.deliver`](../Examples/NativeControl.lean#L220) supplies the program and its implementation proof. The [caller function](../LeanC/Native/StaticConstruction.lean#L2432) contains the standalone call statement followed by a return of its fresh temporary. [Each previous definition](../LeanC/Native/StaticConstruction.lean#L2446) still resolves to its original function in the enlarged image. [Changing admitted resource requirements](../LeanC/Native/StaticConstruction.lean#L2479) preserves the entire image.

| Callee | Source work bound for caller including return | Live parameter cells | Bound on Clight transitions from startup | Exit result |
|---|---:|---:|---:|---:|
| Slot 0, guarded division | 5 | 0 | 10 | 0 |
| Slot 2, literal | 3 | 0 | 8 | 37 |

[The execution theorem](../LeanC/Native/StaticConstruction.lean#L2457) covers every initial state and external provider. Progress, termination, an empty trace, unchanged memory throughout, zero additional live bytes and every supported pure history resource follow. [The observable result theorem](../Examples/NativeControl.lean#L225) characterizes all terminating Clight executions, including existence. There are eight framing and call transitions in addition to the callee's selected guard tests. The source work bound uses the [LeanC cost model](complexity_extensibility.md#resources-at-expression-construction).

[A floating result](../Examples/NativeControl.lean#L243) has a checked function return in the original registry environment. [The entry condition](../Examples/AllocationOperands.lean#L410) excludes that result type from main. Several such callers can be linked in succession.

### Finite chains of direct returns

[The source constructor](../LeanC/Program.lean#L752) takes a checked predecessor, its registry, the new context and the selected slot. The proof of lookup fixes the reference. Source admission checks the activation, the price of the selected callee under each required model and the program budget on extension. The caller may select an earlier caller. No client supplies a Clight identifier, a list of instructions or a count of operations.

[In the example](../Examples/AllocationOperands.lean#L442), slot 3 already calls slot 0. Two declarations and a proof extend the registry.

```lean
def outer := middle.call four (outerContext 7) 3
def five := four.addEntry outer.definition
theorem fiveReady : five.ScalarRegistry := fourReady.append outer
```

The client requests [`fiveReady.deliver outer`](../Examples/NativeControl.lean#L262). The [same registry builder](../LeanC/Native/StaticConstruction.lean#L1805) handles all depths. [`append_eq`](../LeanC/Native/StaticConstruction.lean#L2108) proves that the list of definitions is the old list followed by the new function. Its [complete body](../Examples/NativeControl.lean#L270) calls slot 3 and returns the temporary. The [proof of resolution](../LeanC/Native/StaticConstruction.lean#L1842) follows both links to the original guard in slot 0.

| Quantity | Any fixed depth `d` | Example at depth 2 |
|---|---|---|
| [LeanC work](../LeanC/Func.lean#L926) | Leaf expression bound plus `1 + 2*d` | 7 units, with 6 on the selected path |
| LeanC scratch and parameter cells | Leaf expression bound, with no additional parameters | 0 |
| [Dispatches and returns](../Examples/SourceCall.lean#L657) under the counting model | One final return, plus two per link | 5 |
| [Clight transitions](../LeanC/Native/StaticConstruction.lean#L677) | Selected guard tests plus `2 + 6*d` | At most 16 |
| [Observable result](../LeanC/Native/StaticConstruction.lean#L2532) for signed I32 | Leaf value and empty trace | Exit 0 and empty trace |

Each Clight caller enters, starts its sequence, dispatches, receives the result, resumes the sequence and returns. [The execution theorem](../LeanC/Native/StaticConstruction.lean#L2220) also preserves memory throughout and supplies the pure history guarantees. These facts concern the implementation. [The source obligations](complexity_extensibility.md#pricing-a-chain-of-direct-returns) are checked before requesting that implementation.

This covers finite direct returns with empty argument lists and a pure scalar leaf. An integer caller can also use such results in arithmetic.

### Stored integer operations over registered calls

The [source derivation](../LeanC/Func.lean#L500) is indexed by a context, result kind, mathematical value on every input and the original `CExpr`. Use an existing `CheckedInteger` with empty data bindings, [a direct chain](../LeanC/Program.lean#L592) or [a previously admitted integer return](../LeanC/Program.lean#L708) as a leaf. A [registered scalar function with integer parameters and a scalar result](#computed-arguments-in-stored-entries) can take recursively constructed arguments. The constructors compose explicit integer conversions, the promoted unary operations and all [binary integer rules](../LeanC/BinaryInteger.lean). They require the actual operator premises on the computed operands. For example, the [quotient](../Examples/AllocationOperands.lean#L550) cannot be formed with a call known to return zero.

[Preparation](../LeanC/Func.lean#L729) requires an inhabited input domain and source admission of both the computation and its return. [Registration](../LeanC/Program.lean#L991) checks the exact definition at every occurrence and the enlarged program budget. [Both resource calculations agree](complexity_extensibility.md#charging-repeated-calls-inside-operators) under registry pricing. These steps only use LeanC. The [function builder](../LeanC/Native/StaticConstruction.lean#L897) requires `Prepared`. The recursive operand compiler is private.

In the [worked example](../Examples/AllocationOperands.lean#L486), the mathematical expression is `f() - (g() + (-f()))`. Each call returns signed I32. The source converts each result to signed I64 before the operators and converts the final value back to signed I32.

| Evaluation order | Registry lookup | Saved value |
|---|---|---|
| Left operand | Slot 2 returns 37 | Temporary 0 holds 37 |
| First operand of the inner sum | Slot 3 calls slot 0, which skips a division by zero | Temporary 1 holds 0 |
| Operand of the negation | Slot 2 returns 37 again | Temporary 2 holds 37 |

The [compiler](../LeanC/Native/StaticConstruction.lean#L752) sequences the three calls, then returns the arithmetic expression over these temporaries. [`slots_calls`](../LeanC/Native/StaticConstruction.lean#L865) proves the number of temporaries equals the number of call occurrences when there are no decisions in this frame. [`evaluate`](../LeanC/Native/StaticConstruction.lean#L1447) proves that later calls preserve the earlier operand, including its Clight type and exact value. Each call uses the same [dispatch and resume proof](../LeanC/Native/StaticConstruction.lean#L609) as a direct return. [`direct`](../LeanC/Native/StaticConstruction.lean#L1074) proves equality of the entire function for a lone call. For an integer tree without calls or decisions, [`Prepared.noCalls`](../LeanC/Native/StaticConstruction.lean#L1729) recovers a checked term for the same expression and proves exact equality with an ordinary integer return. [Where the traversals overlap](program_as_proof_audit.md#does-arithmetic-over-calls-need-another-integer-compiler)

The signed-I32 [delivery rule](../LeanC/Native/StaticConstruction.lean#L2559) takes the program and body proofs. The client requests [`checked.deliverInteger ready`](../Examples/NativeControl.lean#L279). The library constructs a startup state, proves termination from every initial state, and [characterizes the observable result](../LeanC/Native/StaticConstruction.lean#L2608). In this example [all executions](../Examples/NativeControl.lean#L281) return 74 with an empty trace. [Memory stays unchanged](../Examples/NativeControl.lean#L287) at every step, with at most 28 Clight transitions and zero additional live bytes. The caller executes two framing transitions. Each direct call to slot 2 takes six transitions including its callee. Slot 3 takes at most fourteen including its nested call and guard tests. This count is separate from the LeanC work bound of 18.

### Calling a stored integer computation

A stored return can itself supply an operand. In [the example](../Examples/AllocationOperands.lean#L566), slot 4 holds the preceding expression with three calls and result 74. Slot 5 returns the sum of two calls to slot 4. The caller refers to one definition twice. The two invocations each evaluate its entire body.

1. [`Prepared.invoke`](../LeanC/Program.lean#L708) takes the existing admitted body and looks up the corresponding typed slot. The caller may have a different context and input domain. Its input map selects a member of the callee’s domain. The call has no runtime arguments. [Source admission](../LeanC/Program.lean#L1005) requires an inhabited domain, the full activation’s resources, coverage of each callee price, exact links to preceding definitions and the whole registry's bound. [Underpricing the callee](../Examples/SourceCall.lean#L712) or [keeping the old program cap](../Examples/AllocationOperands.lean#L584) prevents admission.
2. [`computedAt`](../LeanC/Native/StaticConstruction.lean#L2018) obtains the actual linked function, resolves every nested use and proves its return for every continuation and memory. The linked result carries its original scalar declaration. This includes all eight integer kinds and the [floating cases](#floating-results-in-stored-computations). [`invokeThen`](../LeanC/Native/StaticConstruction.lean#L588) emits the call and passes its temporary to the next instruction. Only two temporaries are needed in slot 5. The three inside slot 4 belong to its own frame. Each invocation preserves the earlier results of its caller.
3. For a signed I32 entry, [`integerDelivery_iff`](../LeanC/Native/StaticConstruction.lean#L2576) proves that a unique implementing Clight image for this admitted construction exists exactly under the source conditions above. The starting registry is already checked and the expression’s scope must fit in its existing slots. The theorem fixes the source derivation and the library lowering. It makes no claim that there is only one C program with that behavior.

[The work threshold for delivery](../Examples/NativeControl.lean#L308) is 40. [Every initial state](../Examples/NativeControl.lean#L325) terminates with result 148, no events and unchanged memory throughout. There are at most 66 Clight transitions. Each call executes at most 28 transitions inside slot 4 and four in the caller. Entering and returning from slot 5 takes two more. [LeanC accounting](complexity_extensibility.md#nested-computed-returns) remains independent of this count.

### Calls in guards and branches

[The source constructors](../LeanC/Func.lean#L583) extend the integer fragment of `ComputesScalar`. A proof of the true arm of `?:` receives an input and a proof that the guard is nonzero. The false arm receives a proof that it is zero. [`select`](../LeanC/Func.lean#L623) inserts conversions to the common promoted kind in the arms. The right operand of `&&` or `||` receives only the inputs on which it must run. These logical rules take operands of the same integer kind and return signed I32 zero or one. Use explicit conversions for mixed logical operands.

[The example](../Examples/SourceCall.lean#L745) uses slot 0 for a zero result, slot 2 for 37 and slot 4 for the previous computation of 74. Written with local abbreviations for the three typed references, its computation is

```text
((zero() && positive() / zero()) || positive()
  ? (U8)positive() : previous()) + positive()
```

The first call rules out the quotient. Its proof uses an empty input subtype. [Lean rules out preparing that operand by itself](../Examples/SourceCall.lean#L739). The next call makes the guard true. The selected 37 passes through U8 and back to I32. The last call adds another 37. Both omitted operands still need valid declarations, linkage and prices. [The source proof](complexity_extensibility.md#calls-inside-guarded-operands) derives the full activation bound before lowering.

[The shared builders](../LeanC/Native/Control.lean#L23) place the right operand on its required path. The stored compiler reserves [one temporary per call occurrence and one per decision](../LeanC/Native/StaticConstruction.lean#L834) in this frame. Each arm writes the same decision slot. The [single continuation](../LeanC/Native/StaticConstruction.lean#L715) uses that value after the branch. [Lean checks](program_as_proof_audit.md#does-a-branch-copy-the-calls-that-follow-it) that the actual function body has exactly the direct call occurrences in dispatch order, including both arms. This example has seven calls in the syntax, three decisions and ten caller temporaries. These are Clight temporaries. No register allocation or physical stack bound follows.

The client requests [`controlChecked.deliverInteger controlReady`](../Examples/NativeControl.lean#L339). [All terminating observations](../Examples/NativeControl.lean#L341) are exactly the empty trace and result 74. [Every initial state terminates](../Examples/NativeControl.lean#L355) with unchanged memory throughout and a conservative upper bound of 82 Clight transitions. That bound describes the implementation. LeanC derives its own work and space bounds.

### Computed arguments in stored entries

[`ComputesScalar.apply`](../LeanC/Func.lean#L527) accepts a finite list of fixed-width integer parameters and a scalar result. Each position in the existing prototype fixes its argument type. [`asArgument`](../LeanC/Program.lean#L635) inserts the conversion in the source derivation. [`applyArgsAt`](../LeanC/Program.lean#L676) requires the callee’s input to agree with all converted values. [`applyAt`](../LeanC/Program.lean#L691) specializes the same rule to one position. The source constructors recover the typed reference and activation costs from the registered function. Any operand may contain calls or decisions.

In [the example](../Examples/SourceCall.lean#L891), slot 0 returns 37. Slots 1 and 2 return their argument at U8 and signed I64 respectively. Using names here only for readability, the new signed-I32 entry computes

```text
(byte(293) ? (I32)wide(byte(seed())) : 0) + (I32)byte(293)
```

Both occurrences of 293 convert to 37. The first one selects the true arm. The nested calls finish in the order `seed`, `byte`, `wide`. [Lean proves](../Examples/NativeScalar.lean#L199) that the Clight function contains slots `[1, 0, 1, 2, 1]` in this order and has six temporary declarations. The [source inventory](../Examples/SourceCall.lean#L932) lists each parent before its argument. [The general theorem](../LeanC/Native/StaticConstruction.lean#L1067) relates the two orders and preserves multiplicities.

[Source admission](../Examples/SourceCall.lean#L908) and [unique program delivery](../Examples/NativeScalar.lean#L215) both hold exactly when the context allows 23 units of work, one reusable cell and 11 dispatches and returns combined. [The client](../Examples/NativeScalar.lean#L191) only requests `checked.deliverInteger ready`. From every initial state [the execution](../Examples/NativeScalar.lean#L204) terminates with 74, emits no events, preserves every previously valid block and uses at most 36 Clight transitions and eight newly accessible bytes. No new byte remains accessible at exit.

**Two computed arguments.** The [second example](../Examples/SourceCall.lean#L987) uses two registered functions with the same prototype, `(U8, U16) → I32`. Slot 2 adds the parameters. Slot 3 returns only the first. Slot 0 returns 37. The entry computes `sum(sum(seed(), 300), first(300, seed()))`, with both literals constructed as U64.

1. The left call receives 37 and 300 and returns 337. Its result must survive the calls on the right.
2. The right call receives 44 and 37. It returns 44. Even though the body ignores the second parameter, the second occurrence of `seed()` executes.
3. The outer sum receives 81 and 44 after conversion. [The whole program](../Examples/NativeScalar.lean#L245) returns 125 with an empty trace.

[The call statements](../Examples/NativeScalar.lean#L251) occur in order `[0, 2, 0, 3, 2]` with five temporary declarations. [The execution proof](../Examples/NativeScalar.lean#L256) bounds the run by 32 transitions, three peak fresh bytes and zero retained bytes. [Source admission](../Examples/SourceCall.lean#L1014) and [delivery](../Examples/NativeScalar.lean#L265) agree exactly at 29 work units, two cells and 11 dispatches and returns or looser limits. [The calculation](complexity_extensibility.md#several-computed-arguments-in-a-stored-entry) uses the source model.

**Why the memory changes.** The [scalar frame proof](../LeanC/Native/IntegerCall.lean#L321) fixes the returned memory. Releasing the parameter block can leave a higher block frontier. [Operand evaluation](../LeanC/Native/StaticConstruction.lean#L1447) passes that memory into the next operation and proves that earlier scalar values survive. [Composition](../LeanC/Native/StaticConstruction.lean#L1137) takes the maximum byte bound because every activation releases its storage before the next one. [Zero-peak programs](../LeanC/Native/StaticConstruction.lean#L2156) retain the stronger equality of memory at every step.

[A further entry](../Examples/SourceCall.lean#L943) uses this entire stored computation as the right operand of logical AND. [Lean proves both results](../Examples/NativeScalar.lean#L231) for a family of programs indexed by the constant guard. The [selected source cost](../Examples/SourceCall.lean#L957) is two units and zero cells when skipped, or 26 units and one cell when taken.

**Scope.** These are finite, acyclic computations over registered definitions. The recursive argument rule covers finite lists of [scalar parameters](#registered-calls-with-mixed-scalar-arguments) and scalar results. Caller-visible writes and volatile events within this family remain open. The order is the one implemented by the generated Clight statements. Preservation through C printing remains open. The [separate argument rule](#arguments-that-change-the-next-input) covers some of these cases under its own contracts.

### Floating results in stored computations

[`CExpr.ComputesScalar`](../LeanC/Func.lean#L500) uses the existing `ScalarDecl` to determine the source type and the type of its mathematical result. An integer has an `Int` value. A floating value has a `FloatObservation` at its declared format. The [integer specialization](../LeanC/Func.lean#L601) supplies the operands for integer arithmetic and the fixed-width parameters of a scalar helper. Any [scalar argument](../LeanC/Program.lean#L643) can use the more general derivation.

**Updating integer clients.** `CExpr.ComputesInt` remains a type abbreviation. Qualify its constructors and lemmas with `CExpr.ComputesScalar`. Use `CFunc.withComputed` in place of `CFunc.withInteger`. The corresponding registry names changed from `appendInteger`, `integerAdmission`, `integerLinks` and `integerAt` to `appendComputed`, `computedAdmission`, `computedLinks` and `computedAt`. The signed I32 entry point remains `deliverInteger`.

A stored result may be returned unchanged, negated, tested with logical negation, converted between binary32 and binary64, or converted to an integer. [`toInteger`](../LeanC/Program.lean#L610) requires the target conversion to be defined on every selected input. It computes the result with the same register and narrowing semantics as [ordinary scalar casts](#floating-to-integer-casts). [`toIntegerExact`](../LeanC/Program.lean#L619) requires the truncated mathematical value to fit the destination itself. This stronger condition is useful for a specification stated in terms of that integer.

[The source example](../Examples/SourceCall.lean#L1049) builds the following registry. The names below describe typed positions.

| Slot | Return | Computation |
|---|---|---|
| 0 | I32 | Return 37. |
| 1 | F64 | Compute the [checked parity expression](../Examples/SourceScalar.lean#L147) over one U64. An odd argument gives 1.0. |
| 2 | F32 | Call slot 0, convert its result to U64, call slot 1, negate and narrow. [The result bits](../Examples/NativeScalar.lean#L283) are `0xbf800000` in every caller memory. |
| 3 | I32 | Call slot 2 twice. The exact signed cast gives −1 and logical negation gives 0. Return their sum. |

[`keepEntry`](../LeanC/Program.lean#L891) installs slot 2 without changing the original entry. [`appendComputed_eq`](../LeanC/Native/StaticConstruction.lean#L2099) proves the registry appends exactly the function certified by the constructor. The program selects slot 3 for startup. [Lean proves](../Examples/NativeScalar.lean#L299) that it returns −1 with an empty trace. [Every initial execution](../Examples/NativeScalar.lean#L305) preserves previously valid memory, uses at most 38 transitions and eight fresh bytes, and leaves no new byte accessible. [Unique delivery](../Examples/NativeScalar.lean#L314) has exactly the [source limits](complexity_extensibility.md#charging-a-stored-floating-result). The client supplies no Clight execution argument.

**An unreachable cast.** A [parameterless function](../Examples/SourceCall.lean#L1090) returns positive infinity. [No integer conversion](../Examples/SourceCall.lean#L1106) can supply the required result on the inhabited domain, at any integer width. Under a constant true guard, the false arm's domain is empty. The [source constructor](../Examples/SourceCall.lean#L1115) can use the cast there, and [the delivered program](../Examples/NativeScalar.lean#L328) returns 7 with no events. No executed conversion of infinity is certified.

### Binary operations over returned floats

[`floatArithmetic`](../LeanC/Func.lean#L639), [`floatDivide`](../LeanC/Func.lean#L643) and [`floatCompare`](../LeanC/Func.lean#L646) combine binary32 and binary64 operands. [Both conversions](../LeanC/Func.lean#L635) are present in the LeanC term, even for equal formats. Two binary32 operands use binary32. Every other pair uses binary64. Arithmetic returns that format and each comparison returns signed I32. The [source proof](../LeanC/Clight/ScalarExpr.lean#L363) identifies the expression and result of the selected operation with the pure scalar rule.

The [shared Clight builder](../LeanC/Native/ScalarExpr.lean#L22) and [value proof](../LeanC/Native/ScalarExpr.lean#L32) cover addition, subtraction, multiplication, division and all six comparisons. The [sequencing theorem](../LeanC/Native/StaticConstruction.lean#L1419) proves that the second operand starts in the memory left by the first and preserves the first result. It applies to strict integer operations too. The [source budget](complexity_extensibility.md#charging-both-floating-operands) counts both computations before lowering.

| Stored computation | Result proved in LeanC | Linked Clight execution |
|---|---|---|
| [Add binary32 −1 to binary64 2²⁵, then compare the sum with a second call returning 2²⁵](../Examples/SourceCall.lean#L1146) | [The sum is 33,554,431](../Examples/SourceCall.lean#L1153), with bits `0x417ffffff0000000`. The strict comparison is true. Rounding the sum to binary32 would lose the decrement. | [From every initial state](../Examples/NativeScalar.lean#L346) the program returns 1 with an empty trace, preserves old blocks and releases the eight fresh bytes. The bound is 32 transitions. |
| [Compare two evaluations of positive infinity divided by positive infinity using `!=`](../Examples/SourceCall.lean#L1174) | [The x86-64 result](../Examples/SourceCall.lean#L1182) is a quiet NaN with bits `0xfff8000000000000`. The comparison is true. [Conversion to any supported integer](../Examples/SourceCall.lean#L1185) is undefined. | [Every initial state](../Examples/NativeScalar.lean#L351) leads to result 1 with an empty trace, unchanged memory throughout and at most 26 transitions. The [call list](../Examples/NativeScalar.lean#L339) contains all four occurrences. |

### Direct scalar operands in stored expressions

[`ComputesScalar.scalar`](../LeanC/Func.lean#L503) accepts a checked x86-64 scalar term whose input bindings contain no data. Its scope can still contain typed global function slots. [`literal`](../LeanC/Func.lean#L616) reuses the checked binary32 or binary64 bit pattern. [`toFloat`](../LeanC/Func.lean#L547) accepts a computed integer, including a character byte. It uses the existing source cast and [Clight conversion builder](../LeanC/Native/StaticConstruction.lean#L771). The integer constructor spelling `pure` remains available as an abbreviation. Pattern matches on the derivation now use `scalar`.

[Source admission](../LeanC/Func.lean#L741) for a single checked leaf is equivalent to preparing the original scalar term under `ctx.forActivation 0`. [The whole function](../LeanC/Native/StaticConstruction.lean#L1635) returns the expression produced by the original certificate. [The comparison proofs](program_as_proof_audit.md#can-the-same-scalar-be-lowered-two-ways) also cover building a float operation or integer-to-float cast around separate checked operands.

For **every** prepared stored computation without calls or decisions, [`inlineReturn`](../LeanC/Native/StaticConstruction.lean#L1605) gives a single expression of the declared type, the exact return function and execution from arbitrary starting memory. There are no parameters or temporaries. The execution is silent, preserves memory throughout and takes at most two transitions. The stronger reconstruction as a pure integer tree also needs [the grammar check](../LeanC/Native/StaticConstruction.lean#L1643) `integerTree = true`. A floating comparison has an integer result but uses a different grammar.

[One example](../Examples/SourceCall.lean#L1210) computes `(0.5f < 1.0) + (int)(0.5f * (double)x)`. The comparison gives 1 and converting the product 18.5 to signed I32 gives 18. Both [delivered entries](../Examples/NativeScalar.lean#L372) return 19 from every initial state, emit no events and preserve memory throughout.

| Source of x | Minimum LeanC work | Minimum dispatches and returns | Clight transition bound |
|---|---:|---:|---:|
| [Literal 37](../Examples/SourceCall.lean#L1237) | 10 | 1 | [2](../Examples/NativeScalar.lean#L386) |
| [Return of slot 0](../Examples/SourceCall.lean#L1229) | 12 | 3 | [8](../Examples/NativeScalar.lean#L381) |

Both contexts require zero live parameter cells. [Unique delivery for the caller](../Examples/NativeScalar.lean#L391) is equivalent to meeting both numeric thresholds in that context. The [source costs](complexity_extensibility.md#replacing-a-literal-with-a-call) are derived before requesting Clight.

**Remaining scope.** Calls with caller-visible writes or events and nonscalar parameters remain open in this stored family. Startup still requires a signed I32 return.

## Build the proofs

From the repository root use the version in [lean-toolchain](../lean-toolchain).

```sh
lake build
.lake/build/bin/test
lake env lean Clight/CompCert4LeanProbe.lean
```

The [probe](../Clight/CompCert4LeanProbe.lean) inspects theorem assumptions. The test executable checks LeanC source properties. The [printer theorem](#output-after-clight) remains open.
