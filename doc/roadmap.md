# lean_c roadmap

**The current milestone is expression verification.** LeanC constructs typed syntax in Lean and targets CompCert Clight. Each certified constructor should establish the properties promised for that construct. For a chosen target and an environment satisfying the hypotheses, a certified expression must evaluate with its declared type and defined behavior. Emission must preserve its value and observable effects. A resource guarantee additionally names the machine model, input size, units and bound. A successful Lean build checks the propositions actually encoded.

This is the current implementation plan for all stages. One input-dependent Clight program meets the target for its supported fragment. Functional correctness is stated over CompCert evaluation and execution. Resource bounds must count transitions or storage on those same runs. The earlier C99 experiment uses a separate interpreter. The P0–P2 documents record how the prototype was built. Later stages below describe goals and acceptance criteria. [Clight implementation](clight.md) · [C99 experiment](scoped_allocation.md)

## Dependencies and present priority

1. Fix a small source fragment, its typing rules, target assumptions and observations. Keep the per-type Lean representation and instance-based rules. For user extensions, require evidence connecting a new rule to the same semantics.
2. Declare typed scopes, object layout and the allocation contract independently of expression syntax. Develop the finite resource algebra alongside them. Static blocks and pure integer expressions give the first test cases.
3. Extend the scoped I32 and byte-allocation implementation to additional target layouts and expression families. Add state-indexed access, followed by calls and other effects with explicit sequencing. The constructor inventory gives individual acceptance cases. [Expression hardening](expression_hardening.md) · [Allocation contract](allocation_contract.md)
4. Use those results in statements, functions, modules and programs. Each stage needs a machine-checked theorem connecting its implementation to the specified behavior. Lean checks the source obligations. Rocq constructors pair the upstream Clight AST with a theorem about its behavior before export. Integration tests exercise the installed compiler and runtime.
5. Carry a constructive algorithm from a publication through the supported fragment to reproducible code. Grow the mathematical library in parallel, including theorems whose deliverable is a proof. [Complexity and publication plan](complexity_extensibility.md)

## 1. Types

**Present.** Individual Lean types encode integer widths/signs, floats, pointers, qualifiers, aggregates and function types. Instances govern admissibility, including the special treatment of `void` as a pointer target. Size sketches exist for selected primitives. Layout, integer promotions and the C spelling of types depend on the target. [Types](../LeanC/Types.lean) · [Type classes](../LeanC/TypeClasses.lean)

**Deliver and check.** Give each supported type a checked description for the target, including object/return/field eligibility, size, alignment, qualifiers and aggregate field membership. Preserve the open Lean type families by deriving descriptions or requiring a representation proof per extension. Check bit-field widths, illegal qualifiers and incomplete objects. Compare primitive sizes, alignments, field offsets and padding with an independently compiled probe. Add decidable equality for supported descriptors and a reversible mapping between them and represented C types. Generate a minimal Lean-authored probe and a checked `lean_c_target.h` covering primitive widths and alignments, pointer width and endianness. Prove the probe uses its allowed syntax and check that the header and compiler agree. Run the probe for the target, or use a validated cross-target manifest.

## 2. Literals

**Present.** A scalar integer literal in `CExpr.lit` carries a range proof. Integer table literals check the length and each element’s range and emit C99 compound literals. String extents still use Lean character counts. [Literals](../LeanC/Literals.lean)

**Deliver and check.** Tie the represented value, C type, serialized token and storage footprint together. Check boundary values and exact token types on the selected ABI, escaped characters, encoded bytes plus the terminating zero, and typed table elements. Compile and observe round trips under the documented encoding and floating-point policy.

## 3. Expressions

**Present.** Typed operators distinguish arithmetic and comparisons, `ValidCast` restricts type pairs, and a constant index into a static block requires a bounds proof. `CExpr.var` requires exact scope membership. Fields and calls still have provisional constructors. `I32EvaluatesIn` certifies an in-range, unique value for signed 32-bit arithmetic over initialized bindings. All eight forms of the signed-I32 arithmetic fragment have checked Lean constructors. For any tree and every defined input, Lean proves that its encoding preserves the source value, and Rocq proves that the exact lowered Clight expression has that unique result. [Signed-I32 theorem](clight.md) The certified scalar interface also covers U8 literals and temporaries, U8/I32 addition and both directions of conversion. The allocation store uses the proved byte conversion. The checked integer interface proves literal and temporary representation, explicit integer casts, promotions and usual arithmetic conversions at all four widths. Addition, subtraction, multiplication, division and remainder have all-width Clight proofs, as do unary negation and complement, logical negation, binary bitwise operations, comparisons and shifts with independently promoted counts. Floating literals preserve all binary32 and binary64 bit patterns. Integer-to-floating casts have a nearest-even rounding proof for both formats. Floating-to-integer casts have an exact domain and narrowing proof in the other direction. Binary32 and binary64 format changes preserve the exact target result bits. Floating negation and logical negation have proofs for every binary32 and binary64 operand. Floating binary arithmetic, comparisons and static table indexing remain open. [Integer conversion proofs](clight.md#integer-conversions-at-all-four-widths) · [Expression syntax](../LeanC/Expr.lean) · [Verification](../LeanC/Verification.lean)

**Deliver and check.** Establish scope and field membership, defined operations under path hypotheses, and evaluation and emission in the chosen fragment. The proposed baseline uses C promotions for ordinary operators and explicit conversions for wrapping or narrowing. Use CompCert’s Clight expression and lvalue evaluation relations as the semantic target. Source-level calls require a lowering rule that preserves effects and the chosen evaluation order. The next proof covers floating-point semantics. Object layout and lvalues come next, followed by pointer reads and indexing, conditional sequencing, and effectful calls. Close with one theorem covering every certified construction path. The expression plan gives dependencies and a proof obligation for each milestone. [Expression proof order](expression_hardening.md#implementation-order-and-completion-criteria) · [Clight definition](https://compcert.org/doc/html/compcert.cfrontend.Clight.html)

## 4. Statements

**Present.** The experimental C99 interpreter executes guards, byte allocation, a store, a load, release and return. In the general statement API, assignment, declaration and return are markers and string sketches. Abstract sequences, branches, counted loops and fuel-indexed cost lemmas exercise composition. [Certified fragment](../LeanC/C99.lean) [Statements](../LeanC/Stmt.lean) · [Processes](../LeanC/Processes.lean) · [Loop costs](../LeanC/Loop.lean)

**Deliver and check.** Store typed operands and derive effects on environments, live storage and resources. Implement sequencing, scope entry/exit, guarded branches, assignment and return first. Add loops with invariants and, for total-correctness claims, termination evidence. Check initialization on both branch paths, scope exit, short-circuiting, legal control transfers, and stack/heap accounting across a loop. Demonstrate a guarded array read using the guard's actual index value.

## 5. Functions

**Present.** `CFunc.withBody` stores an expression and proof that its modeled cost fits its declaration. `leaf` represents an external assumption. Calls resolve by name and declared cost. The emitter prints a body as a `void(void)` function. [Functions](../LeanC/Func.lean) · [Emitter](../LeanC/Emit.lean)

**Deliver and check.** Use a signature shared by declarations, call sites and the target prototype. Validate parameters, result, frame, external effects and resource contracts. Discharge external contracts against an implementation or identify them as assumptions. Compile an internal call whose return value is observed and a correctly prototyped external call. Reject a wrong arity/result and unresolved references. Recursive cost and termination claims require a decreasing measure or another justified semantics.

## 6. Modules

**Present.** A module groups functions and a literal pool. Lookup and maxima of declared costs are available. [Modules](../LeanC/Modules.lean)

**Deliver and check.** Define symbol identity, internal/external linkage, type-compatible imports/exports, unique definitions and ownership of static storage. Generate two units and link a cross-unit call against the Clight interfaces. Check duplicate definitions, conflicting prototypes, unresolved imports and private symbols. Prove that linking preserves each satisfied interface.

## 7. Programs and emission

**Present.** `emitProgram` requires `ProgramMeetsSpec`. The certificate covers entry-name existence, modeled body bounds, represented call sites and the declared-cost envelope. Raw call argument text escapes traversal. `programFitsDevice` accepts a bare program and caller-supplied stack usage. The arithmetic demo compiles and exits zero with its arithmetic result discarded. The Clight allocation constructor packages the AST and its all-input contract together. The proof library builds independently of export. The earlier `emitCertifiedMain` interface validates a local C99 interpreter. [Program obligations](../LeanC/Program.lean) · [Integration test](../Tests/TestEmit.lean)

**Deliver and check.** Validate the entry point, derive all call sites and static data from typed syntax, join linked contracts and derive reachable peak resource use. Distinguish an arithmetic budget query from a proof that a certified execution fits a device. Emit target types, prototypes, declarations and initialization. Compile and run a program whose output depends on its input, and relate that observable result to the Lean specification.

## 8. Allocation and memory semantics

**Present.** Static indexing uses `Fin n`. Dynamic allocation checks target layout, signed count and representable byte extent, and tracks success, failure, resize and free in the heap. Two certified arithmetic expressions can select the element type and count from scoped bindings. The Clight proof allocates the computed size in CompCert memory and proves the extent and release of the payload. [Arrays](../LeanC/Arrays.lean) · [Memory](../LeanC/Memory.lean)

**Deliver and check.** Generalize the single-byte-element malloc/free proof to other element layouts, allocator calls and pointer operations. Implement contents, load/store, initialization, bounded pointer arithmetic, prefix preservation across resize and lifetime-sensitive peak memory. The current regression suite covers different extents, failure and stale generations. Treat stack capacity, static image layout and external allocator behavior as distinct contracts. [Implemented contract and backend obligations](allocation_contract.md)

## 9. Verification, resources and publication

**Present.** Finite resource functions have machine-checked composition and growth proofs. A counted loop with a uniformly bounded body has a linear time upper bound. For the Clight byte example, every compatible run takes at most 26 CompCert transitions and acquires at most `n` payload bytes for input count `n`. A general target execution theorem, compiler cost simulation, and language-level complexity classes remain open. [Resource bridge](../LeanC/Complexity/Bridge.lean) · [Counted loops](../LeanC/Loop.lean)

**Deliver and check.** First prove expression evaluation and emission agree on the restricted fragment, then lift the theorem through statements, linking and startup. State compiler, ABI, library and device assumptions at each boundary. For finite costs, connect observed runs to the abstract measure and distinguish modeled steps, cycles, live bytes, static image and stack. Benchmark generated C against native Lean on the same inputs and report code size, target, compiler options and measurements separately from proved bounds. The research goal is a paper whose executable construction, proof and reproducible production artifact are released together. [Complexity coverage and publication acceptance](complexity_extensibility.md)

## Plan history

The branch ancestry is `types_clarifications → complexity_types → expressions`, matching the order of the type/allocation declarations, finite-cost work and current expression milestone. The local `master` has a separate license and governance commit. Its tree also contains an earlier `LeanC/Bootstrap.lean` scaffold that can inform stage 1. The `origin/project_page` snapshot contains the website under `docs/`. This plan describes the implementation on `expressions`. Earlier scope decisions, substitutions and pilot tests remain available in the [complexity implementation record](implementation_plan.md), [literal/expression implementation record](implementation_plan_literals_expr.md), [P0/P1 record](next_task.md), [P2 record](next_step.md) and [friction log](stdlib_friction.md). The [module guide](modules.md) maps the present code to these stages.
