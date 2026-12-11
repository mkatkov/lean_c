# lean_c roadmap

**The current milestone is expression verification.** LeanC defines a restricted C language in Lean. Each certified constructor should establish the properties promised for that construct. For a chosen target and an environment satisfying the hypotheses, a certified expression must evaluate with its declared type and defined behavior. Emission must preserve its value and observable effects. A resource guarantee additionally names the machine model, input size, units and bound. A successful Lean build checks the propositions actually encoded.

This is the current implementation plan for all stages. Status includes the allocation and arithmetic hardening on `expressions`. The P0–P2 documents record how the prototype was built. Later stages below describe goals and acceptance criteria.

## Dependencies and present priority

1. Fix a small source fragment, its typing rules, target assumptions and observations. Keep the per-type Lean representation and instance-based rules. For user extensions, require evidence connecting a new rule to the same semantics.
2. Declare typed scopes, object layout and the allocation contract independently of expression syntax. Develop the finite resource algebra alongside them. Static blocks and pure integer expressions give the first test cases.
3. Extend the checked arithmetic and allocation bridge to scoped variables and target layouts. Add state-indexed access, followed by calls and other effects with explicit sequencing. The constructor inventory gives individual acceptance cases. [Expression hardening](expression_hardening.md) · [Allocation contract](allocation_contract.md)
4. Use those results in statements, functions, modules and programs. An end-to-end smoke test can exercise these stages early. Stage completion requires the corresponding theorem and observable test.
5. Carry a constructive algorithm from a publication through the supported fragment to reproducible code. Grow the mathematical library in parallel, including theorems whose deliverable is a proof. [Complexity and publication plan](complexity_extensibility.md)

## 1. Types

**Present.** Individual Lean types encode integer widths/signs, floats, pointers, qualifiers, aggregates and function types. Instances govern admissibility, including the special treatment of `void` as a pointer target. Size sketches exist for selected primitives. Layout, integer promotions and the C spelling of types depend on the target. [Types](../LeanC/Types.lean) · [Type classes](../LeanC/TypeClasses.lean)

**Deliver and check.** Give each supported type a checked description for the target, including object/return/field eligibility, size, alignment, qualifiers and aggregate field membership. Preserve the open Lean type families by deriving descriptions or requiring a representation proof per extension. Check bit-field widths, illegal qualifiers and incomplete objects. Compare primitive sizes, alignments, field offsets and padding with an independently compiled probe. Add decidable equality for supported descriptors and a reversible mapping between them and represented C types. Generate a minimal Lean-authored probe and a checked `lean_c_target.h` covering primitive widths and alignments, pointer width and endianness. Prove the probe uses its allowed syntax and check that the header and compiler agree. Run the probe for the target, or use a validated cross-target manifest.

## 2. Literals

**Present.** A scalar integer literal in `CExpr.lit` carries a range proof. Integer table literals check the length and each element’s range and emit C99 compound literals. String extents still use Lean character counts. [Literals](../LeanC/Literals.lean)

**Deliver and check.** Tie the represented value, C type, serialized token and storage footprint together. Check boundary values and exact token types on the selected ABI, escaped characters, encoded bytes plus the terminating zero, and typed table elements. Compile and observe round trips under the documented encoding and floating-point policy.

## 3. Expressions

**Present.** Typed operators distinguish arithmetic and comparisons, `ValidCast` restricts type pairs, and a constant index into a static block requires a bounds proof. `CExpr` also exposes provisional constructors for variables, fields and calls. `I32Evaluates` certifies an in-range, unique value for closed signed 32-bit arithmetic and agrees with the executable arithmetic evaluator. Casts and immediate static table indexing have observable strict-C99 tests. [Expression syntax](../LeanC/Expr.lean) · [Verification](../LeanC/Verification.lean)

**Deliver and check.** Establish scope and field membership, defined operations under path hypotheses, and evaluation and emission in the chosen fragment. The proposed baseline uses C promotions for ordinary operators and explicit conversions for wrapping or narrowing. Clight can serve as a semantic target for pure expressions. Source-level calls require a lowering rule that preserves effects and the chosen evaluation order. Start with integer arithmetic and an observable result, then add casts, static indexing, fields and effectful expressions. [Constructor inventory and tests](expression_hardening.md) · [Clight definition](https://compcert.org/doc/html/compcert.cfrontend.Clight.html)

## 4. Statements

**Present.** Assignment, declaration and return are markers and string sketches. Abstract sequences, branches, counted loops and fuel-indexed cost lemmas exercise composition. [Statements](../LeanC/Stmt.lean) · [Processes](../LeanC/Processes.lean) · [Loop costs](../LeanC/Loop.lean)

**Deliver and check.** Store typed operands and derive effects on environments, live storage and resources. Implement sequencing, scope entry/exit, guarded branches, assignment and return first. Add loops with invariants and, for total-correctness claims, termination evidence. Check initialization on both branch paths, scope exit, short-circuiting, legal control transfers, and stack/heap accounting across a loop. Demonstrate a guarded array read using the guard's actual index value.

## 5. Functions

**Present.** `CFunc.withBody` stores an expression and proof that its modeled cost fits its declaration. `leaf` represents an external assumption. Calls resolve by name and declared cost. The emitter prints a body as a `void(void)` function. [Functions](../LeanC/Func.lean) · [Emitter](../LeanC/Emit.lean)

**Deliver and check.** Use a signature shared by declarations, call sites and the target prototype. Validate parameters, result, frame, external effects and resource contracts. Discharge external contracts against an implementation or identify them as assumptions. Compile an internal call whose return value is observed and a correctly prototyped external call. Reject a wrong arity/result and unresolved references. Recursive cost and termination claims require a decreasing measure or another justified semantics.

## 6. Modules

**Present.** A module groups functions and a literal pool. Lookup and maxima of declared costs are available. [Modules](../LeanC/Modules.lean)

**Deliver and check.** Define symbol identity, internal/external linkage, type-compatible imports/exports, unique definitions and ownership of static storage. Generate two translation units and link a cross-unit call. Check duplicate definitions, conflicting prototypes, unresolved imports and private symbols. Prove that linking preserves each satisfied interface.

## 7. Programs and emission

**Present.** `emitProgram` requires `ProgramMeetsSpec`. The certificate covers entry-name existence, modeled body bounds, represented call sites and the declared-cost envelope. Raw call argument text escapes traversal. `programFitsDevice` accepts a bare program and caller-supplied stack usage. The arithmetic demo compiles and exits zero with its arithmetic result discarded. [Program obligations](../LeanC/Program.lean) · [Integration test](../Tests/TestEmit.lean)

**Deliver and check.** Validate the entry point, derive all call sites and static data from typed syntax, join linked contracts and derive reachable peak resource use. Distinguish an arithmetic budget query from a proof that a certified execution fits a device. Emit target types, prototypes, declarations and initialization. Compile and run a program whose output depends on its input, and relate that observable result to the Lean specification.

## 8. Allocation and memory semantics

**Present.** Static indexing uses `Fin n`. Dynamic allocation checks target layout, signed count and representable byte extent, and tracks success, failure, resize and free in the heap. Two certified arithmetic expressions can select the element type and count. [Arrays](../LeanC/Arrays.lean) · [Memory](../LeanC/Memory.lean)

**Deliver and check.** Connect the metadata transitions to native allocator calls and variable-dependent expression evaluation. Implement contents, load/store, initialization, bounded pointer arithmetic, prefix preservation across resize and lifetime-sensitive peak memory. The current regression suite covers different extents, failure and stale generations. Treat stack capacity, static image layout and external allocator behavior as distinct contracts. [Implemented contract and backend obligations](allocation_contract.md)

## 9. Verification, resources and publication

**Present.** Finite resource functions have machine-checked composition and growth proofs. A counted loop with a uniformly bounded body has a linear time upper bound. A target execution theorem, a compiler cost simulation, and general language-level complexity classes are future work. [Resource bridge](../LeanC/Complexity/Bridge.lean) · [Counted loops](../LeanC/Loop.lean)

**Deliver and check.** First prove expression evaluation and emission agree on the restricted fragment, then lift the theorem through statements, linking and startup. State compiler, ABI, library and device assumptions at each boundary. For finite costs, connect observed runs to the abstract measure and distinguish modeled steps, cycles, live bytes, static image and stack. Benchmark generated C against native Lean on the same inputs and report code size, target, compiler options and measurements separately from proved bounds. The research goal is a paper whose executable construction, proof and reproducible production artifact are released together. [Complexity coverage and publication acceptance](complexity_extensibility.md)

## Plan history

The branch ancestry is `types_clarifications → complexity_types → expressions`, matching the order of the type/allocation declarations, finite-cost work and current expression milestone. The local `master` has a separate license and governance commit. Its tree also contains an earlier `LeanC/Bootstrap.lean` scaffold that can inform stage 1. The `origin/project_page` snapshot contains the website under `docs/`. This plan describes the implementation on `expressions`. Earlier scope decisions, substitutions and pilot tests remain available in the [complexity implementation record](implementation_plan.md), [literal/expression implementation record](implementation_plan_literals_expr.md), [P0/P1 record](next_task.md), [P2 record](next_step.md) and [friction log](stdlib_friction.md). The [module guide](modules.md) maps the present code to these stages.
