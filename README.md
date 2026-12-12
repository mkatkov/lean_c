# lean_c

LeanC uses Lean 4 to construct typed programs. The verification target is **CompCert Clight**. The current milestone on `expressions` is to prove what the generated Clight expressions evaluate to under CompCert’s own rules. A publication artifact should eventually include the algorithm, its proofs and its implementation.

Lean and Rocq check source and target theorems separately. Applying them together to a general Lean expression assumes the two interpretations of its encoded word agree. The published allocation program has an independent Rocq proof for its exact Clight AST. [Proof boundary](doc/clight.md#how-the-two-kernels-interact)

For every defined signed-I32 expression over variables, literals, negation, addition, subtraction, multiplication, division and remainder, the lowered Clight expression has the same unique value. The U8/I32 extension proves that adding two bytes produces their exact signed-int sum and that explicit narrowing reduces it modulo 256. The checked integer interface covers signed and unsigned 8-, 16-, 32- and 64-bit conversions, and pure integer operators. It proves the common type for mixed arithmetic and comparisons, the promoted result type for shifts, and the value of every admitted operation. Lean and Rocq check these theorems for arbitrary admitted trees and inputs before export. [Integer theorems](doc/clight.md#integer-conversions-at-all-four-widths)

Binary32 and binary64 literals now carry a proof that their Clight value preserves every bit, including signed zero and NaN payloads. Checked integer and floating expressions support nested casts in both directions. The proofs cover nearest-even rounding, truncation, the exact failure domain and narrowing, including conversion between the two floating formats. Floating negation, logical negation, all six comparisons, addition, subtraction, multiplication and division are certified on arbitrary checked operands. [Floating literals and casts](doc/clight.md#floating-point-literals) · [Unary operators](doc/clight.md#floating-unary-operators) · [Comparisons](doc/clight.md#floating-comparisons) · [Arithmetic](doc/clight.md#floating-addition-subtraction-and-multiplication) · [Division](doc/clight.md#floating-division)

A checked local address identifies the fresh block allocated by Clight and the extent released at scope exit. For structs and unions with ordinary scalar members, Lean field selection checks the declared member and Rocq certifies the resulting Clight declaration, qualified type, offset and live storage range. [Local addresses](doc/clight.md#addressable-locals) · [Member projections](doc/clight.md#struct-and-union-member-locations)

The allocation constructor returns a CompCert Clight program paired with a proof of its behavior for every admissible input. The example reads a count, handles a denied request, and on success writes and reads `n % 127` in a freshly allocated block before freeing it. [Clight program and contract](doc/clight.md)

```bash
lake build Examples.ClightAllocation
sh Clight/check.sh
```

To export the checked module, run `lake -q exe emitClightAllocation`.

The previous hosted C99 experiment has Lean proofs about a local interpreter. Its instruction counts and allocator replies belong to that model. [C99 experiment](doc/scoped_allocation.md)

## Project guide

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
