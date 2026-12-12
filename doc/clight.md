# Machine-checked Clight arithmetic and allocation

The verification target is CompCert’s own `Clight.program`. The Rocq constructor `checked_allocation` returns a dependent pair of type `{ p : Clight.program | AllocationCorrect output p }`. Its first projection is the AST. Its second projection proves the execution, memory lifetime, return value and transition-count contract for that same AST. The constructor accepts any certified count expression that computes the input and any certified payload whose specified value lies in 0 through 126 on the admissible inputs. [Constructor and contract](../Clight/AllocationProof.v)

## How the two kernels interact

Lean and Rocq exchange data. Each kernel checks its own theorem. For example, Lean's `CheckedInteger.word_correct` proves that an encoded integer expression evaluates to the client's value for each admitted input in Lean. Rocq's `intWord_correct` proves that, whenever Rocq's evaluator assigns a value to the word, the actual lowered Clight expression has the specified type and evaluates to exactly that value in every matching environment. The premises mention two separately elaborated evaluators. [Lean statement](../LeanC/Clight/Integer.lean) · [Rocq statement](../Clight/IntegerConversions.v)

To compose these theorems, one needs a preservation theorem. For every admitted word and corresponding environments, success of the Lean evaluator with a given result must imply success of the Rocq evaluator with the corresponding result. Failure-domain claims additionally need the reverse implication where advertised. Expressions with effects also need corresponding memories and observations. The bridge extracts selected Gallina definition bodies and elaborates them as Lean terms using Lean's primitives. Sharing this text and checking exported bytes detects edits and stale artifacts. The general semantic preservation theorem across the two interpretations is open. [Bridge implementation](../LeanC/Clight/Shared.lean) · [Export checks](../Clight/check.sh)

There is an independent guarantee for the published allocation program. Rocq proves the count and payload contracts in `input_count` and `input_byte`, then proves `published_correct : AllocationCorrect byte_value AllocationProgram.prog`. Its statement names the exact upstream Clight AST and the expected output function in Rocq. This proof stands entirely in Rocq under the imported assumptions. Lean separately proves that the operand words occur in the published module. A claim about the original Lean contract still requires an identification of its meaning with the contract checked in Rocq. [Program proof](../Clight/AllocationProof.v) · [Lean artifact theorem](../Examples/ClightAllocation.lean)

The two proofs have different jobs. Lean proves properties of the client’s original expression. Rocq proves a reusable theorem about CompCert operations and executions. Today `Examples.ClightAllocation.payload` and Rocq’s `input_byte` both establish the application fact that the admitted payload is the input modulo 127. A checked transfer of that source fact would let `checked_allocation` reuse it for its premises. The target proof of the byte store, read and release is still necessary. [Lean payload](../Examples/ClightAllocation.lean) · [Rocq payload and heap](../Clight/AllocationProof.v)

One primitive illustrates the semantic obligation. On mathematical integers, Lean’s default remainder of 3 by −2 is 1, while Rocq’s `Z.modulo` gives −1. The shared model now binds `Z.div` and `Z.modulo` to Lean’s `Int.fdiv` and `Int.fmod`. The common predicate `floorPair` characterizes the result using multiplication, addition, order and equality. Each kernel proves `floorPair_exact` for all four integers, including a zero divisor, under its own interpretation of those basic operations. Uses such as a right shift or a byte conversion have positive divisors. The C operators `/` and `%` on signed integers use their separate truncating semantics and require a defined quotient. [Shared arithmetic predicate](../Clight/IntegerModel.v) · [Lean characterization](../LeanC/Clight/IntegerModel.lean) · [Rocq characterization](../Clight/IntegerValues.v)

### A route to a checked interface

For the signed-I32 fragment, retain the existing Lean source relation and the actual Rocq `Clight.eval_expr` theorem. Give the Lean fragment used in the claim a faithful interpretation in Rocq, including the original expression, mathematical integers and slot bindings. Prove that the interpreted Lean evaluation implies the premise of the existing Clight theorem. Compose them in Rocq and inspect the resulting theorem's assumptions. Its statement must still identify the exact Lean source claim through a verified translation or a mutually checked representation with an explicit interpretation. An unchecked importer that changes the proposition could produce a valid proof about a different expression.

There are precedents for both parts. The `lf-lean` project imports exported Lean definitions into Rocq and supplies proofs relating them to the original Rocq definitions for its Logical Foundations material. The community Lean importer describes itself as experimental. Its support for LeanC's dependencies and the faithfulness of the statement translation require verification. Rideau and Leroy proved a compiler translation validator sound in Coq. That technique can certify each accepted code artifact for every input once the source specification has been identified in the checking kernel. [Logical Foundations translation and equivalence proofs](https://github.com/theorem-labs/lf-lean) · [Lean importer](https://github.com/rocq-community/rocq-lean-import) · [Rideau and Leroy, *Validating Register Allocation and Spilling*](https://xavierleroy.org/publi/validation-regalloc.pdf)

With Lean 4.23.0 the matching `lean4export` exports the actual `I32.encode` and `I32.encode_exact` declarations, including `CExpr` and `I32EvaluatesIn`. This checks that the source side can be handed off. A checked Rocq import and statement correspondence remain open. In particular, the export depends on `Acc`. The importer's documentation describes a difference between the systems' elimination rules for accessibility, and the v0.0.2 implementation disables universe checking on one import path. Any claimed transfer needs evidence about the checks and assumptions used for these specific declarations. [Lean exporter for 4.23.0](https://github.com/leanprover/lean4export/tree/v4.23.0) · [Importer implementation](https://github.com/rocq-community/rocq-lean-import/blob/v0.0.2/src/lean.ml)

## The signed-I32 theorem

Every expression built from initialized signed-I32 variables, in-range literals, negation, addition, subtraction, multiplication, division and remainder has a certified lowering on its defined inputs. Every intermediate must fit in signed I32. Division and remainder require a nonzero divisor and a representable quotient, and use truncation toward zero. These are obligations on the input domain. A client using `CheckedI32` supplies the obligations when constructing the expression. [Lean constructors and source theorem](../LeanC/Clight.lean)

The two kernels check the following statements about the same ASCII word.

| Kernel | Statement |
|---|---|
| Lean | `i32Word_correct` identifies the exact tree encoded by a source `CExpr` with an `I32EvaluatesIn` derivation. `I32.encode` takes the original expression and structural membership in the fragment. Its proof identifies the value and the entire definedness domain in every environment, even for an expression with no defined input. The earlier `certifiedI32Word` constructor uses the same encoding. `decode_word` proves structural round-trip, including operand order, slot numbers and signs. [Source proof](../LeanC/Clight.lean) · [Encoding proof](../LeanC/Clight/Model.lean) |
| Rocq | `compileWord_correct` proves that the decoded tree lowers to an expression of Clight type `tint`. For every matching temporary environment and every memory, if the shared evaluator gives `z`, the Clight expression evaluates to `Vint (Int.repr z)` and every evaluation gives that value. `certifyWord` packages the AST and this theorem before export. [Target proof](../Clight/I32Lowering.v) |

The decoder and partial integer evaluator have one source. Lean reads and elaborates their Gallina function bodies, and Rocq compiles those same bodies. Each kernel supplies its native integers, options, lists and characters. The interchange uses ASCII bytes, zero-based slots, mathematical integers and truncating quotient and remainder. A matching Clight temporary environment represents source slot `i` at positive identifier `i + 1`. Using the two results together assumes that the native primitives and input representations agree on this domain. [Shared definitions](../Clight/I32Model.v) · [Lean elaborator](../LeanC/Clight/Shared.lean)

In the checked toolchain, Lean reports `propext` and `Quot.sound` for the source result. Rocq reports the upstream assumptions `Classical_Prop.classic`, dependent functional extensionality, and the two `ClassicalDedekindReals` decision principles (`sig_not_dec` and `sig_forall_dec`) for `compileWord_correct`. The arithmetic modules introduce no project axioms. Use `#print axioms LeanC.Clight.i32Word_correct` in Lean and `Print Assumptions compileWord_correct.` in Rocq to inspect these dependencies.

For example, the word `v1v-` denotes slot zero minus slot one. A Rocq client can construct its AST and conditional proof directly.

```coq
From Stdlib Require Import String.
From LeanCProof Require Import I32Lowering.
Definition difference := certifyWord "v1v-"%string.
```

An application claiming a result for *every* input in its own domain must also establish definedness throughout that domain. `CheckedI32.word_correct` supplies that fact on the Lean side. `checkedWord` accepts the corresponding binding and value contract for clients stating it in Rocq. The allocation program uses this constructor for its count and payload. Lean checks their exact words in the standalone module, and Rocq checks that the published AST is definitionally equal to the certified program. The U8/I32 extension below uses the same decoder and gives the root its declared byte or signed-int type. [Lean allocation operands](../Examples/ClightAllocation.lean) · [Published program](../Clight/AllocationProgram.v) · [Allocation proof](../Clight/AllocationProof.v)

## Byte promotion and narrowing

`CheckedScalar` builds scoped `CExpr` terms for U8 and I32. A byte temporary carries initialization evidence and a bound of 0 through 255. A byte literal checks the supplied natural number before construction. Adding two bytes gives I32, with a sum between 0 and 510. Adding an I32 and a byte in either order requests a range proof for the sum on the input domain. Explicit narrowing returns U8 with value `z mod 256`, including for negative signed operands. The constructors compose, so a narrowed result can be read as a byte operand in a larger expression. [Lean constructors and source judgment](../LeanC/Clight/Scalar.lean)

`CheckedScalar.word_correct` identifies the tree and its root type and proves its value for every admissible input. In Rocq, `certifyScalarWord` returns the decoded root kind, the actual Clight expression and its `ScalarWordCorrect` proof. For any matching environment and memory, `scalarWord_correct` proves the declared target type, the result range and the unique `Clight.eval_expr` result whenever the shared evaluation is defined. `certifyScalarWord_exact` identifies both data projections of that public constructor with the decoded tree’s kind and lowered AST. The earlier `certifyWord` API requests an I32 result. [Shared syntax and evaluation](../Clight/I32Model.v) · [Target constructor and theorem](../Clight/I32Lowering.v)

| Expression | Clight type | Proved value |
|---|---|---|
| `x + y` for any two byte operands | `tint` | `x + y` |
| `(uint8_t)(x + y)` | `tuchar` | `(x + y) mod 256` |
| Allocation payload converted at the byte store | `tuchar` destination | `n % 127`, since the payload lies in 0 through 126 |

For 250 and 10 the promoted sum is 260 and the narrowed value is 4. Rocq’s `byte_add_and_narrow` covers arbitrary computed operands. Its corollary `all_byte_sums` quantifies directly over all pairs of byte values. The allocation’s assignment conversion and store/load proof use the same byte law. The source and target byte theorems have the same respective kernel assumptions listed for signed I32 above. [Arithmetic proof](../Clight/I32Lowering.v) · [Allocation proof](../Clight/AllocationProof.v) · [Remaining proof order](expression_hardening.md#implementation-order-and-completion-criteria)

## Integer conversions at all four widths

`CheckedInteger` admits signed and unsigned 8-, 16-, 32- and 64-bit literals and initialized temporaries, the DSL’s unsigned character byte, and arbitrary nesting of integer casts. A typed temporary requires evidence for its slot, declaration, initialization and range on each input. `promote` preserves its mathematical value. `common` converts a pair to the type Clight uses for arithmetic. For example, signed I64 with U32 selects signed I64. Signed I32 with U32 selects U32. [Lean constructors](../LeanC/Clight/Integer.lean)

For destination lower bound `lo` and width `w`, the selected CompCert target gives `lo + ((z − lo) mod 2ʷ)`. This specifies signed out-of-range conversions too. Converting 255 to signed I8 gives −1, while widening the resulting signed I8 to signed I64 preserves −1. Character literals denote their stored byte on this Clight path. [Shared mathematical model](../Clight/IntegerModel.v)

Lean’s `CheckedInteger.word_correct` proves the exact ASCII encoding, root type and domain-wide value. Rocq’s `certifyIntegerWord_exact` identifies the type and AST carried by the certificate. `intWord_correct` proves existence and uniqueness of its Clight evaluation, and `observe_repr` recovers the source integer from the target value at its declared signedness. `usual_conversion_values` proves both casts using CompCert’s own arithmetic classifier. A Rocq client can use `checkedInteger` to package the AST with its guarantee on every input satisfying its own binding contract. The integer encoding checks each temporary’s declared kind. [Lean encoding proof](../LeanC/Clight/IntegerModel.lean) · [Conversion laws](../Clight/IntegerValues.v) · [Rocq certificate](../Clight/IntegerConversions.v)

## Addition, subtraction and multiplication at the common width

`CheckedInteger.ring` accepts two checked integer operands. It inserts their usual arithmetic conversions and requires each signed result to fit on the admitted inputs. Unsigned results reduce modulo the common type’s span. For example, U32 zero minus signed I8 one produces U32 4,294,967,295. Subtracting the same two values as U8 operands produces signed I32 −1. Both results follow from one theorem over arbitrary operands, all type pairs and all matching environments. [Source constructor](../LeanC/Clight/Integer.lean) · [Clight operator theorem](../Clight/IntegerArithmetic.v)

The proof of `ring_expression_correct` uses the actual Clight binary operation. It composes with casts, temporaries and nested arithmetic through `lowerInteger_correct` and the same word certificate. Lean reports `propext` and `Quot.sound` for `CheckedInteger.word_correct`. Rocq reports the same upstream assumptions listed above for `intWord_correct`. [Lowering and word certificate](../Clight/IntegerConversions.v)

## Integer division and remainder

`CheckedInteger.division` covers every pair of source integer types. The input contract requires a nonzero converted divisor and excludes the signed minimum divided by −1. The same exception applies to remainder. Lean proves that every other quotient and remainder fits the common type. Division truncates toward zero. For signed I64 −7 and U32 3 the quotient is −2 and the remainder is −1. A U32 operand paired with signed I32 instead uses unsigned arithmetic. [Lean constructor](../LeanC/Clight/Integer.lean) · [Source bounds](../LeanC/Clight/IntegerDivision.lean)

Rocq’s `division_expression_exact` covers every Clight result once both operands evaluate. A defined input has the unique represented answer, and an exceptional input has no evaluation of the binary expression. This theorem uses CompCert’s own `sem_div`, `sem_mod` and expression rules. The word certificate composes division and remainder with scoped inputs, casts and nested arithmetic. [Clight theorem](../Clight/IntegerDivision.v) · [Word certificate](../Clight/IntegerConversions.v)

## Unary operators, bitwise operations and comparisons

Integer negation and complement act at the promoted operand width. For example, complementing U8 255 produces signed I32 −256. Signed negation requires its result to fit, unsigned negation wraps, and logical negation produces I32 1 exactly when its operand is zero. For `&`, `|` and `^`, the model combines the two finite bit patterns at the common width and reads the result with that type’s signedness. [Clight unary and bitwise proofs](../Clight/IntegerBitwise.v)

All six comparisons compute an I32 zero or one after the usual conversions. Thus signed I32 −1 compares greater than U32 1, whereas signed I64 −1 compares less than U32 1. The type and unique value theorems apply to nested checked expressions and open inputs. [Clight comparison proof](../Clight/IntegerComparison.v) · [Lean constructors](../LeanC/Clight/Integer.lean)

## Integer shifts

`CheckedInteger.shift` promotes each operand independently. The promoted left operand determines the result type and the allowed count. For example, shifting U8 1 left by U64 8 gives signed I32 256. A U64 count of 4,294,967,297 on a U32 left operand exceeds its 32-bit width, even though narrowing the count to U32 would give 1. [Source constructor and domain](../LeanC/Clight/Integer.lean)

Both shifts require a nonnegative count below the promoted left width. Unsigned left shift wraps. The checked signed left shift requires a nonnegative input and a representable product. Right shift divides by the power of two and rounds down, so signed I64 −3 shifted right by one gives −2. Rocq proves these results for the target’s actual signed and unsigned shifts, including mixed 32- and 64-bit register widths. The word certificate gives unique Clight evaluation on the admitted domain. [Clight shift proof](../Clight/IntegerShift.v) · [Expression certificate](../Clight/IntegerConversions.v)

## Floating-point literals

`FloatLiteral` takes a 32- or 64-bit vector. Lean proves that its typed `CExpr` and its encoded word carry the same format and payload. Rocq’s `certifyFloatLiteral` decodes the word and returns a Clight constant together with its type and evaluation proof. For every environment and memory, the constant evaluates and its unique result has exactly the input bits. This observation distinguishes signed zeros and retains every NaN sign and payload, including signaling NaNs. The certificate also covers subnormals, finite extrema and infinities. F16 has no literal in this certified interface. [Lean constructor](../LeanC/Clight/Float.lean) · [Shared decoder](../Clight/FloatModel.v) · [Clight literal theorem](../Clight/FloatLiteral.v)

The earlier `CLiteral.floatLit` accepts a host `Float` at any declared width. The exact-bit certificate applies to `CLiteral.floatBits`. [Expression roadmap](expression_hardening.md#implementation-order-and-completion-criteria)

## Integer-to-floating casts

`CheckedInteger.toFloat` converts any admitted integer expression or character byte to binary32 or binary64. The shared evaluator computes the mathematical integer that the floating result represents. It rounds to the nearest representable value and chooses the even significand at a tie. For example, binary32 represents 16,777,217 as 16,777,216 and 16,777,219 as 16,777,220. Converting the largest U64 to binary64 gives exactly 2⁶⁴. Every conversion in this direction produces a finite result, and integer zero gives positive zero. [Lean constructors](../LeanC/Clight/FloatExpr.lean) · [Shared rounding rule](../Clight/FloatModel.v)

Lean proves that the word identifies the expression tree and its value on every admitted input. Rocq proves the integer rule agrees with Flocq’s round-to-nearest-even and CompCert’s actual `Ecast` for each of the eight integer types and both destination formats. The `checkedFloat` constructor packages the AST with a proof of its type and its unique evaluation in matching environments. For literals its observation is the complete bit pattern. For converted integers the exact numerical value, finiteness and sign determine one IEEE value. [Rounding and cast theorems](../Clight/FloatInteger.v) · [Expression certificate](../Clight/FloatExpr.v)

Lean reports `propext` and `Quot.sound` for `CheckedFloat.word_correct`. Rocq reports its standard library’s `sig_not_dec`, `sig_forall_dec`, dependent functional extensionality and classical excluded middle for `checkedFloat`. They enter through the imported real-number and target libraries. [Source theorem](../LeanC/Clight/FloatExpr.lean) · [Target theorem](../Clight/FloatExpr.v)

## Floating-to-integer casts

`a.scalar.toInteger k` requires evidence that the cast is defined on every admitted input. For a finite operand, CompCert first truncates toward zero and checks the conversion register for the destination signedness. I8 and I16 use a 32-bit register, as do U8 and U16. A successful cast then narrows the register value to the destination width. For example, binary32 300.75 casts to U8 44, and −0.5 casts to U32 zero. A NaN, an infinity, or a truncated value outside the register range gives no Clight evaluation. When an application requires the exact truncated integer, `toIntegerExact` accepts a destination-range proof and returns that integer directly. [Source constructors](../LeanC/Clight/ScalarExpr.lean) · [Exact target domain](../Clight/FloatToInteger.v)

The shared evaluator decodes every IEEE bit pattern into signed zero, a finite dyadic, signed infinity, or a NaN with sign and payload. Rocq proves that this decomposition agrees with CompCert’s representation, and that the integer result and failure cases agree with its actual `Ecast`. A single word can describe an arbitrary chain of the checked integer and floating casts over initialized integer expressions and floating literals. For any admitted input, `checkedScalarExpr` returns the exact Clight AST with its type and evaluation proof. In the converse direction, `scalarWord_domain_exact` proves that once the embedded operands have values, Clight evaluates a decoded chain exactly on the domain of the shared evaluator. A failure at an inner cast therefore rules out evaluation of the entire chain. [Shared semantics](../Clight/FloatModel.v) · [Lean word theorem](../LeanC/Clight/ScalarExpr.lean) · [Rocq certificate](../Clight/ScalarExpr.v)

## Binary32 and binary64 format changes

`CheckedScalarExpr.floatCast` accepts every source value. A same-format cast preserves all bits. Widening preserves every finite value exactly, including signed zero and subnormals. Narrowing rounds to nearest with ties to even. Exactly halfway between zero and the least binary32 subnormal, a negative input gives negative zero. At the overflow threshold the result is the signed infinity. On this AArch64 target, a change of format preserves a NaN’s sign, sets the quiet bit and shifts the payload to the destination width. [Clight format-conversion proofs](../Clight/FloatFormat.v)

The shared evaluator computes the destination bits using integer arithmetic. Rocq proves that its significand alignment, rounding and carry agree with Flocq normalization, and that its bits equal the result of CompCert’s actual cast. The same theorem covers inputs from earlier integer conversions as well as bit-pattern literals. Format changes can appear anywhere in a checked cast chain. [Shared model](../Clight/FloatModel.v) · [Lean constructor](../LeanC/Clight/ScalarExpr.lean) · [Clight certificate](../Clight/ScalarExpr.v)

## Floating unary operators

`CheckedScalarExpr.floatNeg` returns the same floating type. For every binary32 and binary64 operand, the sign flips, including the sign of zero, infinity and a NaN. A NaN keeps its payload and signaling bit. `CheckedScalarExpr.floatNot` returns signed I32. Its value is one for either signed zero and zero for every other bit pattern. The same rules apply to computed operands. Both constructors compose with casts. [Lean constructors](../LeanC/Clight/ScalarExpr.lean) · [CompCert unary and truth-value proofs](../Clight/FloatUnary.v)

The decoder checks that each floating unary operator has a floating operand. Once the leaves evaluate, the shared evaluator and Clight agree on whether the entire decoded expression evaluates and on its unique result. This includes an undefined cast inside either unary operator. [Clight expression theorem](../Clight/ScalarExpr.v)

## Floating comparisons

`float_comparison_formats` proves all six CompCert comparisons on two observed operands, for all four pairs of binary32 and binary64 formats. Either signed zero compares equal to the other. If either operand is a NaN, only inequality returns one. Mixed formats compare in binary64 after widening the binary32 operand. Finite values compare by sign and magnitude, including adjacent subnormals. The signed I32 result is always zero or one. `CheckedScalarExpr.floatCompare` takes two checked expressions over the same input environment and inserts their conversions to the common type. Its result can feed another cast or comparison. The Lean word theorem and Rocq expression theorem cover arbitrary nesting. An undefined cast in either operand prevents the comparison from evaluating. [Shared comparison model](../Clight/FloatModel.v) · [Clight comparison theorem](../Clight/FloatComparison.v) · [Checked constructor](../LeanC/Clight/ScalarExpr.lean) · [Expression theorem](../Clight/ScalarExpr.v)

## Floating addition, subtraction and multiplication

`CheckedScalarExpr.floatArithmetic` takes two computed expressions and returns their sum, difference or product in the common floating format. The shared model adds signed significands at a common exponent or multiplies significands and adds their exponents. Rocq proves that rounding to nearest with ties to even, underflow and overflow produce the same bits as Clight. Exact finite cancellation yields positive zero. Multiplying positive zero by infinity yields the target’s default NaN. When operands contain NaNs, AArch64 quiets the first signaling payload if present, otherwise it uses the first NaN. Subtraction examines both original payloads before applying its sign change. [Floating arithmetic proofs](../Clight/FloatArithmetic.v)

The constructor needs only the checked operands. Its scalar certificate gives the target type, existence and unique result for every admitted input. A comparison can consume an arithmetic result directly. [Lean constructor](../LeanC/Clight/ScalarExpr.lean) · [Clight expression theorem](../Clight/ScalarExpr.v)

## Floating division

`CheckedScalarExpr.floatDivide` accepts any two checked floating operands. Binary32 operands produce a binary32 quotient. If either operand is binary64 the common format is binary64. Clight defines division by signed zero. A nonzero finite numerator produces a signed infinity, and zero divided by zero produces a NaN. [Clight division proof](../Clight/FloatDivision.v) · [Checked constructor](../LeanC/Clight/ScalarExpr.lean)

For finite nonzero operands, the evaluator divides the scaled integer significands and retains the quotient and remainder. A nonzero remainder can turn an apparent halfway case into a value strictly above halfway. Rocq proves that this calculation agrees with CompCert at every exponent, including subnormal underflow and overflow. `scalarWord_domain_exact` extends the result to nested expressions over initialized leaves. The current floating leaves are exact literals and conversions of checked integer expressions. Typed object reads and pointer-derived loads belong to the lvalue and memory milestones. [Shared model](../Clight/FloatModel.v) · [Rounding and boundary proofs](../Clight/FloatDivision.v) · [Expression domain](../Clight/ScalarExpr.v)

## Addressable locals

`ObjectFrame` assigns each declared source slot to automatic storage or to a Clight temporary. `LocalObjectRef` requires evidence that the slot is an automatic object of the requested type. It supplies both the variable lvalue and its address. Lean proves the encoded frame and reference decode to that declaration. The current source constructor covers the eight fixed-width integers, byte characters and both floating formats. [Lean declarations and reference](../LeanC/Clight/Objects.lean)

`certifyLocalAddress` returns the exact `Evar` and `Eaddrof` with their certificate. The frame generates separate, duplicate-free `fn_vars` and `fn_temps` lists with disjoint identifiers. Only entries in `fn_vars` consume blocks. For example, source slot three after two temporaries and one automatic object gets the second fresh block. Rocq proves its actual Clight size and alignment, that its lvalue uniquely designates the full object at offset zero, and that its address evaluates to the pointer to that block. [Frame and address certificate](../Clight/ObjectExpr.v)

The allocation proof works for any list of Clight local types with distinct names. It derives freshness and the exact byte extent from `alloc_variables`. Initially each byte in the extent has freeable permission. A freshly allocated frame can be released by Clight’s `free_list`, and any successful release of that frame removes every permission within each local’s extent. Taking an address requires no initial value in the object. [Allocation and release proofs](../Clight/LocalObjects.v)

## Struct and union member locations

Given an aggregate expression and a field identifier, `certifyField` derives the Clight `Efield` and its type from the registered composite. The certificate proves which block, byte offset and bit slice the resulting lvalue designates on every evaluation of the base to a pointer. CompCert’s member typing rule supplies the selected type, including inherited volatility. Missing, ambiguous and padding names are rejected. [Field certificate](../Clight/CompositeFields.v)

For a live, suitably aligned parent whose extent fits in the address space, the proof transfers permissions and alignment to the whole selected storage unit. Distinct struct members occupy disjoint bit ranges, including adjacent bit-fields that share a byte. Union members start at offset zero. Clight can take a member’s address exactly when its designation is a full object. For an automatic aggregate, `local_field_live` derives the block and permissions from Clight’s frame allocation. [Location, alignment and separation proofs](../Clight/CompositeFields.v)

The native `CStructType` and `CUnionType` store their original member lists and support field selection through arbitrarily nested aggregates. A declaration can acquire a nominal tag with `.named`. For ordinary scalar fields, `AggregateDecl.ofStruct` and `.ofUnion` derive the CompCert member description and prove that its represented field types agree with the original list. For example, a byte followed by a signed I32 places the integer at byte four in a struct and byte zero in a union. Existing nil/cons construction and induction are supported. Code using the old generated recursors can use `inductionOnMembers` for structs and variable scopes. [Native types](../LeanC/Types.lean) · [Field selection](../LeanC/Expr.lean) · [Scalar member encoding](../LeanC/Clight/Aggregates.lean)

`certifyProjection` returns both the exact CompCert composite definition and the `Efield` with a proof. Any generated scalar-member declaration can be installed at a fresh tag. In every Clight program containing that declaration, Rocq proves the source alignment, size and offset agree with `build_composite_env` and that the lvalue uniquely designates the selected member when the base evaluates to a pointer. `certifyLocalMember` takes an encoded scoped base and packages its certificate. For a matching allocated local, `certified_local_projection` derives its block and freeable member range. This flat scalar interface also proves its layout formula for every fresh registration. [Declaration, layout and lvalue proofs](../Clight/AggregateExpr.v)

For nested members, `LocalSelection.fromStruct` and `.fromUnion` take the original declaration and evidence about an existing local field expression. Lean derives the dependency-ordered declaration table, root slot, member ordinals and expected result type. Its exactness theorems cover every evidenced nonempty selection in this interface. A named bit-field needs a positive width within an 8-, 16- or 32-bit integer carrier. Unnamed padding can have zero width. A volatile aggregate qualifies each selected member, including an aggregate used for the next selection. An already volatile member keeps its qualification. A narrow unsigned bit-field has CompCert’s signed result at the carrier size. [Native declarations](../LeanC/Types.lean) · [Source selection and encoding proofs](../LeanC/Clight/CompositeDeclarations.lean)

Rocq’s `ordered_rows_certified` proves registration succeeds for every decoded table with fresh tags, earlier dependencies of the required aggregate form and legal bit-field widths. `registered_member` identifies each decoded ordinal with its actual CompCert member. `certifySelection` checks the program’s exact declaration table, resolves the encoded path and checks the expected result type against the returned Clight code. For a live base pointer whose extent fits the address space, `selection_live` proves the unique lvalue, offset, bit slice and permissions over its storage. For a matching Clight frame allocation, `path_allocated_local` derives the exact block and freeable range from the allocation itself. `selectionCode_exact` proves the checker returns every path satisfying the target declaration, bounds and result-type judgments. The shared example selects a volatile three-bit unsigned field through a struct, union and struct. Its result is signed I32, with a four-byte storage unit starting at byte four and slice `Bits I32 Unsigned 8 3`. [CompCert registration and selection](../Clight/CompositeDeclarations.v) · [Native example](../Tests/TestLiteralsExpr.lean) · [Lvalue semantics](../Clight/NestedFields.v)

The native entry points accept qualified and unqualified local structs and unions. What remains is to derive the target registration and path premises from source-only assumptions on the original program, including compatible nominal tags and representable object sizes. Reusing a tag for conflicting definitions makes CompCert reject registration. The separate Lean and Rocq theorems have the [kernel correspondence obligation](#how-the-two-kernels-interact).

Lean reports `propext` for `bitfield_result_type` and also `Classical.choice` and `Quot.sound` for the two source request exactness theorems. In Rocq, `native_bit_result`, `ordered_rows_certified` and `certifySelection_exact` are closed under the global context. The Clight location theorems inherit dependent functional extensionality, classical excluded middle and the standard library’s two classical Dedekind-real assumptions. [Member interpretation and selection](../Clight/CompositeDeclarations.v) · [Allocated local proof](../Clight/NestedFields.v)

## Reading initialized fields

For an existing local struct or union selection, Lean takes the final `CExpr.field` declaration as the source of the read. Ordinary integer inputs are values in their declared range. Binary32 and binary64 inputs are IEEE bit patterns. A packed input is the unsigned content of the whole carrier and the bit position within it. The source computes the result by shifting, reducing to the declared width and interpreting that width with the declaration’s signedness. Position, width and carrier range are checked before a value is returned. The request carries the existing selection and the word for its final member. The input-domain characterization is proved twice today, as Lean’s `readFieldValue_domain` and Rocq’s `read_input_exact`. Sharing the evaluator’s source lets each proof refer to the same formulas. Reusing one proof across kernels requires the [checked interpretation](#a-route-to-a-checked-interface). [Lean read and request](../LeanC/Clight/FieldReads.lean) · [Shared value specification](../Clight/ObjectModel.v)

`certifyFieldRead` checks the registration, the selected Clight type, the actual slice and the byte offset’s alignment for the CompCert memory chunk. The read certificate names the exact expression returned. For every matching local binding and initialized carrier, the expression has exactly the specified result. Putting it in `Sset` gives normal termination, the empty trace, the same memory and the specified update to the temporary environment. The example stores 63 in one byte containing two three-bit fields. Both expressions have signed I8 result type. The unsigned declaration at position zero reads 7 and the signed declaration at position three reads −1. [Rocq certificate and storage example](../Clight/FieldReads.v)

`certified_read_initializable` starts at actual Clight frame allocation. For every accepted read, a matching declared local and an admissible input suffice to prove that a carrier store succeeds and that reading from the resulting memory gives exactly the specified value. The constructor has already discharged the alignment obligation. An intervening write to a disjoint byte range preserves that initialization. Freeing any overlapping byte precludes evaluation of the read through the old local binding. The initialization theorem writes the entire carrier. [Memory and lifetime theorems](../Clight/FieldReads.v)

For an individual field in an initialized writable carrier, `local_bitfield_assignment` proves the actual Clight `Sassign` has a unique final memory and an empty trace. Reading the field back yields the converted right-hand value reduced to the destination bit width. `adjacent_bitfield_kept` preserves the observed value of any disjoint bit slice in the same carrier. These assignment laws start from an evaluated right-hand expression and a successful Clight assignment conversion. General native assignment lowering, volatile accesses, pointer dereferences and the relation to dynamic heap generations remain open. [Bit-field assignment and adjacent slices](../Clight/FieldUpdates.v) · [Expression milestones](expression_hardening.md#implementation-order-and-completion-criteria)

## Static strings and integer tables

A string occupies its UTF-8 byte length plus one. The initializer preserves every encoded byte, including embedded zeros, and appends the final zero. For example, `"é"` has bytes 195, 169 and 0, and the empty string has one byte. The expression type and literal storage cost use the same extent. An integer table contains exactly the declared vector of in-range elements. The selected 64-bit target bounds the static byte extent. [Lean literal representation](../LeanC/Literals.lean) · [Checked storage and indexing](../LeanC/Clight/StaticLiterals.lean)

`certifyStorage` produces a global declaration and the Clight array lvalue. Its initializer satisfies CompCert’s alignment and symbol requirements. For any program resolving the symbol to this definition, `Genv.init_mem` yields the exact element values, byte extent and permissions whenever initialization succeeds. String storage is read-only. An integer table begins writable. Clight frame allocation and release preserve both kinds of global storage. The global reference requires a scope where its name is visible. A freshness theorem derives visibility from the function’s locals. [Initializer, permission and frame proofs](../Clight/StaticLiterals.v)

`certifyStaticIndex` certifies a fixed index into either literal. The actual Clight code decays the array, adds the index scaled by the element size and dereferences the resulting pointer. The certificate proves the unique loaded value in initialized memory, including signed byte and halfword loads. A subsequent write to a table requires a proof of its updated contents. This path uses the global storage duration declared by `CGlobalStaticMemoryBlock`. The hosted compound-literal emitter has block-scope lifetime when used inside a function. [Index certificate](../Clight/StaticLiterals.v)

## Build the proofs

Use the repository’s Lean toolchain and put `rocq` with CompCert on `PATH` for the initial target build. The checked configuration is Rocq 9.1.0, CompCert 3.17, AArch64 with 64-bit pointers. These two commands check the Lean construction and the Rocq library independently. Both can run before the exporter has even been built. [Rocq Platform release](https://github.com/rocq-prover/platform/releases/tag/2026.07.0)

```bash
lake build LeanC.Clight.Integer LeanC.Clight.ScalarExpr Examples.ClightAllocation
sh Clight/check.sh
```

The second command checks the library with the active Rocq installation and prints the compiled library directory. A Rocq client using `-Q <directory> LeanCProof` can obtain the program and its proof directly.

```coq
From LeanCProof Require Import AllocationProof.
Definition program := proj1_sig certified_example.
Definition guarantee : AllocationCorrect byte_value program := proj2_sig certified_example.
```

## Export the checked program

```bash
lake -q exe emitClightAllocation
```

Export copies the certified standalone module to `.lake/build/AllocationArtifact.v`. It reuses the library for the same proof sources and builds the static library on a cache miss. The executable checks the embedded program and the shared arithmetic and floating model definitions against the proof snapshot. The published file still defines `prog` and imports only upstream libraries. [Build and export driver](../Clight/check.sh)

## Input and results

There is one fixed `main(void)`. A volatile 32-bit read supplies `n` in `0 .. 2³¹−1`. For a positive count, a second volatile read supplies the admission decision, encoded as 0 or 1. These reads are observable Clight events. CompCert’s formal startup calls `main` with an empty argument list. Its built-in malloc rule produces a fresh pointer, so denial is a branch before the allocation call. The experiment’s earlier hosted `argc` and fallible allocator model has a different contract. [Clight startup](https://compcert.org/doc/html/compcert.cfrontend.Clight.html) · [CompCert external calls](https://compcert.org/doc/html/compcert.common.Events.html) · [Earlier experiment](scoped_allocation.md)

| Input | Return | Clight transitions | Peak new heap payload |
|---|---:|---:|---:|
| Zero count | 0 | 6 | 0 bytes |
| Positive count, denied | 127 | 10 | 0 bytes |
| Positive count, admitted | `n % 127` | 26 | `n` bytes |

## What is proved

- **Types and expressions.** The Lean reference requires the signed I32 declaration at slot zero. The `payload.evaluates` field gives the source result for every admissible initialized input. `eval_byte` proves its counterpart for the exact target term under a matching Clight temporary environment. The remainder fits in an unsigned byte, so the cast and load preserve the value.
- **Dynamic allocation.** `heap_operations` proves that the actual malloc, store, load and free operations can execute for every admitted positive size. `payload_extent` identifies exactly which nonnegative byte offsets have permission in the fresh block. `released` proves that all payload permissions are gone after free. The zero and denied paths preserve the initial memory.
- **Complexity.** `program_execution`, `all_returns` and `transition_bound` establish exact path lengths and a uniform bound of 26 CompCert transitions. The allocation calls, control flow, function entry and return count. The peak refers to newly allocated client payload. CompCert’s private header, global storage, native allocator work and machine cycles are outside that measure.
- **Whole program.** `program_execution` starts from CompCert’s initialized globals and ends in its formal final state. `all_prefixes` proves that every reachable prefix compatible with the supplied events can finish with the specified result in exactly the remaining number of steps. `all_returns` shows that any terminating execution with those events has the prescribed return value and transition count. [Whole-program proofs](../Clight/AllocationProof.v) · [Trace and determinacy lemmas](../Clight/Execution.v)

These statements use the upstream CompCert and Rocq library assumptions. The general determinacy lemma uses CompCert’s existing external-call determinacy contract. The program itself invokes only volatile loads, malloc and free. The proof build uses the Rocq compiler and the imported CompCert library. Assembly generation, source-to-binary resource transfer and the remaining expression families are separate roadmap items. [Roadmap](roadmap.md) · [Expression inventory](expression_hardening.md)
