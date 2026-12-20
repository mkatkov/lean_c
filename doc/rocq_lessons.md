# What to retain from the Rocq proofs

At revision `99d3c82`, the strongest example tied **one published Clight program** to a mathematical output function, an input protocol, a memory lifetime and exact transition counts. Its most useful feature was substitution. The allocation proof used the contracts of two operands, so changing how either operand computed its value required no new allocation proof.

The missing links were at both ends. The operand contracts did not identify an admitted LeanC term with its specification and resources. The publication theorem ended at a Clight tree. It said nothing about C text. The [LeanC reduction review](program_as_proof_audit.md#reduction-from-leanc-to-clight) and [printer goal](clight.md#output-after-clight) address those links.

This is a source review of all 35 historical units under `Clight/`. Retrieve a unit with a command such as `git show 99d3c82:Clight/AllocationProof.v`. No Rocq proofs were rerun for this review. Matching theorem names or examples in the two kernels give no proof that their models agree.

## What composed

1. **Specify a value and its domain.** In `CertifiedExpr.v`, `CheckedI32 P value` stored a Clight expression of type `tint`, a signed range proof and an `eval_expr` proof for every input and temporary environment satisfying `P`, uniformly over globals, locals and memory. `checked_temp` required an initialized slot. `checked_literal` required a representable value.
2. **Consume the operands' proofs.** `checked_rem` used both evaluations under the same premise and required a nonzero divisor and exclusion of `INT_MIN % -1`. `checked_as` let a client replace the stated function by a provably equal one on that domain while keeping exactly the same code. This gives a reusable rule for pure operands. Calls and stores also need a relation between successive states.
3. **Build the actual program.** `AllocationProgram.v` defined `allocation_program` with two expression parameters. In `AllocationProof.v`, `checked_allocation` took any proofs computing the count and payload in the specified input environment and a payload bound. It returned a program paired with `AllocationCorrect output` for that very program. The concrete instance used `count_word` and `byte_word`. The data projection reduced definitionally to `AllocationProgram.prog`, so `published_correct` followed directly from the proof projection.
4. **Cover other executions.** In `Execution.v`, `transitions_agree` showed that alternative steps have matching traces and the same successor when their traces agree. `split_matching` aligned the first events. With a terminating witness and a stopped final state, `complete_prefix` supplied a suffix from the actual reached state for each compatible prefix. `initial_unique` and `final_stops` supplied the program boundary facts. This argument needs justification for the selected Lean semantics and external calls. A single successful execution alone leaves open whether other executions get stuck.

To test the first step, set `P := fun _ _ => False`. Every evaluation obligation under that premise is vacuous. In Lean, use the source term's own admission predicate, prove that each admitted input has a matching state, and establish its specified observations for every matching state. [DefinedI32](../LeanC/Construction.lean), [implementation](../LeanC/Native/Construction.lean) and [coverage](../LeanC/Native/Coverage.lean) provide a starting point. Keep the source resource proof attached to that same construction before requesting any lowering.

## The combined claim to recover in Lean

The example accepted `0 ≤ n ≤ Int.max_signed` for a **signed 32-bit** count. The input environment bound the count temporary to its representation. The promised payload function satisfied `0 ≤ output n < 127`. The published instance used `n mod 127`. Each input event was a volatile `Mint32` load at offset zero on the specified global.

| Prescribed trace in order | Return | Memory in the complete run | Clight `step1` transitions |
|---|---|---|---:|
| Read count 0 | 0 | Initial memory | 6 |
| Read positive count, then grant 0 | 127 | Initial memory | 10 |
| Read positive count, then grant 1 | `output n` | Fresh block, store, load, release | 26 |

Declining the request bypassed `malloc`. This example gave no semantics for a failing system allocator. On success, `byte_lifetime` recorded allocation over `[-size_chunk Mptr, n)`, the size header at the negative offset, an unsigned byte store and load at offset zero, and release of the entire block. No payload byte retained current `Nonempty` permission. `payload_extent` characterized exactly which nonnegative offsets were freeable immediately after storing the header.

The three fields of `AllocationCorrect` had different quantifiers.

- `complete_run` exhibited initialization, a run with the prescribed trace, a final state and the memory facts above.
- `every_prefix` took any initial state and any execution consuming a prefix of that trace. The reached state could finish on the remaining trace with the promised return and exactly the remaining steps.
- `every_return` fixed both result and duration for every terminating run on that trace. The separate `transition_bound` gave the uniform bound of 26.

These are conditional guarantees for the specified input protocol. The durations count transitions in this particular Clight program. Source work, peak storage and hardware timing each have their own meaning.

**Gap after removal.** [NativeHeap](../Examples/NativeHeap.lean) treats the granted body. [NativeHeapMain](../Examples/NativeHeapMain.lean) closes a program per positive signed 64-bit literal with an unsigned 16-bit payload. [NativeAdmission](../Examples/NativeAdmission.lean) starts with a signed 64-bit count and a 32-bit reply in temporaries. [NativeVolatileRuns](../Examples/NativeVolatileRuns.lean) treats traces for another fixed program. Those theorems do not establish the table for one volatile allocation program. A replacement should compose the existing rules from initialized globals through all branches and discharge the prefix and return claims on that same program. Recalculate exact lengths if the Clight statements change. For example, a program that always reads the grant on count zero already violates the first row even if it returns zero.

## Supporting constructions in dependency order

These units explain the premises worth preserving. Several accepted encoded strings called *words*. Successful decoding supplied structured input to the Rocq proof. A theorem about a decoded word alone establishes neither its provenance from a particular LeanC construction nor acceptance by a C front end.

| Historical units | Evidence and useful distinction |
|---|---|
| `I32Model.v`, `I32Lowering.v` | Checked I32 and byte meanings, bindings and decoding. `lowerScalar_correct` preserved the result kind. `lower_correct` delivered a signed result. `byte_add_and_narrow` and `all_byte_sums` distinguished promotion from the later narrowing. `checkedWord` supplied the operand proof used above. |
| `IntegerModel.v`, `IntegerValues.v` | Widths, signedness, expression meanings and decoding. `promotion_type` and `usual_conversion_type` fixed types. `promotion_value`, `usual_conversion_values`, `int_cast_value` and `observe_repr` established the corresponding values. A type equality alone leaves conversion behavior open. |
| `IntegerArithmetic.v`, `IntegerBitwise.v`, `IntegerComparison.v` | Arithmetic at the common width, bitwise and unary operations, truth conversion and comparisons. `comparison_is_boolean` constrained the result in addition to proving evaluation. |
| `IntegerDivision.v`, `IntegerShift.v`, `IntegerConversions.v` | `division_operation_exact` and `division_expression_exact` characterized definedness. `shift_operation_correct` handled shifts. `lowerInteger_correct` assembled the expression rules and `certifyIntegerWord_exact` related certification to decoding. Keep the distinction between exact domains and success given sufficient premises. |
| `FloatModel.v`, `FloatLiteral.v`, `FloatFormat.v` | Binary32 and binary64 observations, finite dyadics, signed zeros, exceptional values and NaN payloads. `floatLiteral_correct`, `widen_finite_exact` and `narrow_finite_rounding` separated exact bit recovery, widening and rounding. |
| `FloatInteger.v`, `FloatToInteger.v` | `integer_rounding` and `integer_float_cast` covered rounding to floating point. `truncateFloat_correct` and `float_integer_expression_exact` characterized the reverse conversion including its domain. |
| `FloatUnary.v`, `FloatComparison.v`, `FloatArithmetic.v`, `FloatDivision.v` | Truth, negation, comparisons, mixed formats, arithmetic and division. Preserve exceptional observations and test rounding boundaries. Architecture matters even when the operands have identical bits. |
| `FloatExpr.v`, `ScalarExpr.v` | `observesFloat_unique` and `lowerFloat_correct` supported composition. `scalarWord_domain_exact` related target evaluation in both directions to the represented result, given successful decoding, matching integer bindings and ready leaves. An unavailable input cannot be treated as failure of an operator. |
| `ObjectModel.v`, `LocalObjects.v`, `ObjectExpr.v` | Declarations, local block count, allocation, location and frame release. `LocalAddressCorrect` justified addressing. Reading the contents requires further evidence. |
| `CompositeFields.v`, `AggregateExpr.v`, `CompositeDeclarations.v` | Member resolution, offsets, alignment, live ranges, disjoint struct fields and the domain of taking an address. `schema_installs` and `ordered_registration_exists` linked declaration order to registration. `selection_live` tied a selection to live storage. |
| `NestedFields.v`, `FieldReads.v`, `FieldUpdates.v` | `resolvePath_sound` and `resolvePath_complete` covered nested selection. `initialized_field_read` required initialized storage. `carrier_disjoint_store` and `local_field_after_free` tracked changes and lifetime. `assigned_bitfield_reads_back` and `adjacent_bitfield_kept` covered both the updated field and its neighbor in shared storage. |
| `StaticLiterals.v` | `static_global_initialized`, `static_literal_survives_frame` and `initialized_index_correct` linked global initialization, frame independence and indexing. The declaration, storage and read must refer to the same object. |

For the corresponding Lean work see the [file review](program_as_proof_audit.md#file-inventory), especially [scalar domains](../LeanC/Native/ScalarDomain.lean), [frame release](../LeanC/Native/FrameRelease.lean), [field updates](../LeanC/Native/FieldUpdate.lean) and [static lifetime](../LeanC/Native/StaticLifetime.lean). The legacy target was AArch64. The native x86-64 floating result can differ. For instance, subtracting signaling F32 NaN `0xff800002` from quiet NaN `0x7fc00001` selected `0xffc00002` under the AArch64 rule and `0x7fc00001` under the x86-64 rule. A proof for one target cannot discharge the other target's observation contract.

## Carry the proof through publication

The historical `Clight/check.sh` compared embedded source snapshots and indexed proof builds by their contents. This helped detect stale artifacts. The actual identity argument in `published_correct` came from reducing the program projection in the kernel. Neither technique verified C bytes.

For LeanC, derive the delivered tree and implementation theorem from the **same admitted source program**. Let a printer consume that tree. For every program in a stated supported family, prove that printing succeeds and the fixed C front end consumes the complete output and recovers the verified tree, or a tree proved to satisfy the same contract. Equal trees admit direct proof transport. A changed tree needs evidence for bindings, entry, data, effects, all promised observations, progress and bounds. In the allocation example, preserving the return while adding a volatile read or changing a promised exact length would fail that test. Keep source complexity proofs at construction and transport the target guarantees actually established for the delivered program. This publication step remains open.
