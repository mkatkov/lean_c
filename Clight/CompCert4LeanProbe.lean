/- Check the assumptions of the native lowering and its allocation client. -/
import Examples.NativeAllowed
import Examples.SourceComplexity
import Examples.NativeResize
import Examples.NativeStore
import Examples.NativeCallIndex
import Examples.NativeCallStore
import Examples.NativeDoubleCall
import LeanC.Program
import Examples.NativePackedCall

namespace LeanCPortCheck
open LeanC LeanC.Native
open CompCert4Lean.Cfrontend
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def lowerVar {Γ : Type u} [CContext Γ] (ref : CVarRef Γ CInt32Type) : Clight.expr :=
  lower (.slot ref.toNat)

theorem var_exact {Γ : Type u} [CContext Γ] (ref : CVarRef Γ CInt32Type)
    (source : I32Bindings Γ) (ge : Clight.genv) (e : Clight.env) (le : Clight.temp_env)
    (m : CompCert4Lean.Common.Memory.mem)
    (matching : PTree.get (tempId ref.toNat) le = (source.lookup ref.toNat).map represent) :
    Clight.typeof (lowerVar ref) = Ctypes.type_int32s ∧
    ∀ v, Clight.eval_expr ge e le m (lowerVar ref) v ↔
      ∃ x, I32EvaluatesIn source (.var ref) x ∧ v = represent x := by
  refine ⟨rfl, fun v => ?_⟩
  unfold lowerVar lower
  constructor
  · intro evaluated
    cases evaluated with
    | eval_Etempvar _ _ _ lookup =>
      rw [matching] at lookup
      obtain ⟨x, bound, eq⟩ := Option.map_eq_some_iff.mp lookup
      exact ⟨x, .var ref bound, eq.symm⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro ⟨x, sourceValue, rfl⟩
    cases sourceValue with
    | var _ bound =>
      apply Clight.eval_expr.eval_Etempvar
      rw [matching, bound]
      rfl

theorem literal_exact {Γ : Type u} [CContext Γ] (source : I32Bindings Γ)
    (x : Int) (fits : intFits .I32 true x = true) (ge : Clight.genv) (e : Clight.env)
    (le : Clight.temp_env) (m : CompCert4Lean.Common.Memory.mem) :
    let code := lower (.literal x)
    Clight.typeof code = Ctypes.type_int32s ∧ ∀ v, Clight.eval_expr ge e le m code v ↔
      ∃ y, I32EvaluatesIn source (.lit (.intLit .I32 true x rfl) fits) y ∧ v = represent y := by
  refine ⟨rfl, fun v => ?_⟩
  simp only [lower]
  constructor
  · intro evaluated
    cases evaluated with
    | const_int => exact ⟨x, .literal fits, rfl⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro ⟨y, sourceValue, rfl⟩
    have eq := I32EvaluatesIn.unique sourceValue (I32EvaluatesIn.literal fits)
    subst y
    exact Clight.eval_expr.const_int _ _

#print axioms literal_exact
#print axioms var_exact
end LeanCPortCheck

#print axioms LeanC.Native.certifyI32
#print axioms LeanC.Native.i32_coverage
#print axioms LeanC.Native.certifyScalar
#print axioms LeanC.Native.int_cast
#print axioms LeanC.Native.common_values
#print axioms LeanC.Native.integer_exact
#print axioms LeanC.Native.certifyInteger
#print axioms LeanC.Native.certifyFloatLiteral
#print axioms LeanC.Native.float_literal_coverage
#print axioms LeanC.Native.ExactValue.step_set
#print axioms Examples.ClightAllocation.operands_exact
#print axioms Examples.ClightAllocation.byte_step
#print axioms LeanC.Native.Control.certify
#print axioms LeanC.Native.Silent.exact
#print axioms Examples.NativeControl.guarded_exact
#print axioms LeanC.Native.integer_truth
#print axioms LeanC.Native.Control.emit_correct
#print axioms LeanC.Native.Control.EvalIn.logicalAndRight
#print axioms LeanC.Native.Control.EvalIn.logicalOrRight
#print axioms Examples.NativeControl.Wide.selected_exact
#print axioms Examples.NativeControl.Wide.guardedCode
#print axioms Examples.NativeControl.Wide.skipped_source
#print axioms Examples.NativeControl.Wide.promoted_exact
#print axioms LeanC.Native.decoded_class
#print axioms LeanC.Native.float_neg_bits
#print axioms LeanC.Native.FloatRep.unique
#print axioms LeanC.Native.FloatCode.correct
#print axioms LeanC.Native.FloatCode.neg
#print axioms LeanC.Native.FloatCode.logicalNot
#print axioms LeanC.Native.float_comparison
#print axioms LeanC.Native.FloatCode.compare
#print axioms LeanC.Native.ScalarIntegerCode.correct
#print axioms LeanC.Native.float_to_int
#print axioms LeanC.Native.FloatCode.cast_evaluation
#print axioms LeanC.Native.FloatCode.toInteger
#print axioms LeanC.Native.FloatCode.toIntegerExact
#print axioms LeanC.Native.FloatRound.normalize_eq
#print axioms LeanC.Native.FloatRound.normalized_bits
#print axioms LeanC.Native.FloatRound.integer_round
#print axioms LeanC.Native.integer_float_rep
#print axioms LeanC.Native.integer_float_cast
#print axioms LeanC.Native.certifyFloat
#print axioms LeanC.Native.ScalarIntegerCode.toFloat
#print axioms LeanC.Native.ScalarIntegerCode.cast
#print axioms LeanC.Native.encode_decode
#print axioms LeanC.Native.FloatFields.converted
#print axioms LeanC.Native.FloatRep.change
#print axioms LeanC.Native.float_format_cast
#print axioms LeanC.Native.FloatCode.cast
#print axioms LeanC.Native.FloatCode.compareMixed
#print axioms LeanC.Native.FloatFields.binary_nan
#print axioms LeanC.Native.FloatArithmetic.residual_round
#print axioms LeanC.Native.FloatArithmetic.quotient
#print axioms LeanC.Native.FloatArithmetic.normalize_sum
#print axioms LeanC.Native.FloatArithmetic.pack_model
#print axioms LeanC.Native.FloatArithmetic.unpack_model
#print axioms LeanC.Native.FloatArithmetic.ring_result
#print axioms LeanC.Native.FloatArithmetic.div_result
#print axioms LeanC.Native.FloatRep.arithmetic
#print axioms LeanC.Native.FloatRep.divide
#print axioms LeanC.Native.float_arithmetic
#print axioms LeanC.Native.float_division
#print axioms LeanC.Native.scalar_expr_exact
#print axioms LeanC.Native.certifyScalarExpr
#print axioms LeanC.Native.scalar_expr_coverage
#print axioms LeanC.Native.ScalarExprCorrect.execute
#print axioms LeanC.Native.FloatCode.ofScalar
#print axioms LeanC.Native.ScalarIntegerCode.ofScalar
#print axioms Examples.NativeScalar.mixed_exact
#print axioms LeanC.Native.scalar_inputs_ready
#print axioms LeanC.Native.scalar_domain_exact
#print axioms LeanC.Native.scalar_layout
#print axioms LeanC.Native.Frame.names_unique
#print axioms LeanC.Native.Frame.disjoint
#print axioms LeanC.Native.Frame.local_nth
#print axioms LeanC.Native.Frame.block_count
#print axioms LeanC.Native.frame_block_count
#print axioms LeanC.Native.frame_keeps_block
#print axioms LeanC.Native.allocated_local
#print axioms LeanC.Native.allocated_frame_releases
#print axioms LeanC.Native.local_released
#print axioms LeanC.Native.distinct_locals
#print axioms LeanC.Native.exact_local
#print axioms LeanC.Native.certifyLocalAddress
#print axioms LeanC.Native.Aggregate.declarations_ordered
#print axioms LeanC.Native.Aggregate.member_result
#print axioms LeanC.Native.Aggregate.member_at
#print axioms LeanC.Native.Aggregate.names_unique
#print axioms LeanC.Native.Aggregate.Built.registered
#print axioms LeanC.Native.Aggregate.declarations_iff
#print axioms LeanC.Native.Aggregate.register
#print axioms LeanC.Native.Aggregate.layout_exists
#print axioms LeanC.Native.Aggregate.offset_at
#print axioms LeanC.Native.Aggregate.Built.offset
#print axioms LeanC.Native.Aggregate.Layout.room
#print axioms LeanC.Native.Aggregate.Built.bounds
#print axioms LeanC.Native.Aggregate.Built.field
#print axioms LeanC.Native.Aggregate.path_location
#print axioms LeanC.Native.Aggregate.certifyPath
#print axioms LeanC.Native.Aggregate.PathCorrect.live
#print axioms LeanC.Native.Aggregate.LiveField.access
#print axioms LeanC.Native.Aggregate.LiveField.initialize
#print axioms LeanC.Native.Aggregate.extract_window
#print axioms LeanC.Native.Aggregate.slice_range
#print axioms LeanC.Native.Aggregate.field_deref
#print axioms LeanC.Native.Aggregate.read_at
#print axioms LeanC.Native.Aggregate.read_back
#print axioms LeanC.Native.Aggregate.LiveField.read_after_store
#print axioms LeanC.Native.Aggregate.LiveField.after_free
#print axioms LeanC.Native.Aggregate.LiveField.after_release
#print axioms LeanC.Native.Resource.initialize_field
#print axioms LeanC.Native.Resource.certifyFieldReadIn
#print axioms Examples.NativeComposite.nested_exact
#print axioms Examples.NativeComposite.extent
#print axioms Examples.NativeComposite.offset
#print axioms LeanC.Native.Resource.Total.execution
#print axioms LeanC.Native.Resource.Total.thenDo
#print axioms LeanC.Native.Resource.Total.record
#print axioms LeanC.Native.Resource.Extra.trans
#print axioms LeanC.Native.Resource.Budget.seq
#print axioms LeanC.Native.Resource.sequence
#print axioms LeanC.Native.Resource.envelope
#print axioms LeanC.Native.Resource.transitions
#print axioms LeanC.Native.Resource.temporaryBytes
#print axioms LeanC.Native.Resource.storage
#print axioms LeanC.Native.Resource.Rules.seq_sound
#print axioms LeanC.Native.Resource.Rules.join_sound
#print axioms LeanC.Native.Resource.Rules.get
#print axioms LeanC.Native.Resource.Rules.compose
#print axioms LeanC.Native.Resource.Rules.choice
#print axioms LeanC.Native.Resource.Rules.extend
#print axioms LeanC.Native.Resource.standard_iff
#print axioms LeanC.Native.Resource.pure_steps
#print axioms LeanC.Native.Resource.tests_bound
#print axioms LeanC.Native.Resource.control_resources
#print axioms LeanC.Native.Resource.value_resources
#print axioms LeanC.Native.Resource.scalar_resources
#print axioms LeanC.Native.Resource.Executes.seq
#print axioms LeanC.Native.Resource.Executes.binary
#print axioms LeanC.Native.Resource.binary_steps
#print axioms LeanC.Native.Resource.binary_storage
#print axioms LeanC.Native.Resource.Certified.guarantees
#print axioms LeanC.Native.Resource.certifyScalarIn
#print axioms LeanC.Native.Resource.certifyControlIn
#print axioms LeanC.Native.Resource.certifyLocalAddressIn
#print axioms Examples.NativeResources.mandatory
#print axioms Examples.NativeResources.monitored
#print axioms Examples.NativeResources.conditional
#print axioms Examples.NativeResources.same_code
#print axioms Examples.NativeResources.conditional_bounds
#print axioms Examples.NativeResources.Field.nested_read
#print axioms LeanC.Native.Static.resolve_original
#print axioms LeanC.Native.Static.selects_original
#print axioms LeanC.Native.Static.resolve_type
#print axioms LeanC.Native.Static.fromExpr
#print axioms LeanC.Native.Static.values_range
#print axioms LeanC.Native.Static.initializable
#print axioms LeanC.Native.Static.array_layout
#print axioms LeanC.Native.Static.initialized_head
#print axioms LeanC.Native.Static.initialized_element
#print axioms LeanC.Native.Static.init_exists
#print axioms LeanC.Native.Static.global_initialized
#print axioms LeanC.Native.Static.singleton_ready
#print axioms LeanC.Native.Static.unshadowed
#print axioms LeanC.Native.Static.Initialized.enter
#print axioms LeanC.Native.Static.Initialized.release
#print axioms LeanC.Native.Static.global_location
#print axioms LeanC.Native.Static.decay
#print axioms LeanC.Native.Static.address_exact
#print axioms LeanC.Native.Static.index_exact
#print axioms LeanC.Native.Static.one_past_unreadable
#print axioms LeanC.Native.Static.literal_correct
#print axioms LeanC.Native.Static.index_correct
#print axioms LeanC.Native.Resource.globalBytes_exact
#print axioms LeanC.Native.Resource.certifyStaticIn
#print axioms LeanC.Native.Resource.certifyStaticIndexIn
#print axioms LeanC.Native.Resource.static_index_in_frame
#print axioms Examples.NativeStatic.signed_read
#print axioms Examples.NativeStatic.ptr
#print axioms Examples.NativeStatic.storage
#print axioms Examples.NativeStatic.byte_bounds
#print axioms LeanC.Native.Aggregate.Packed.inserted_bit
#print axioms LeanC.Native.Aggregate.Packed.extract_local
#print axioms LeanC.Native.Aggregate.Packed.extract_insert
#print axioms LeanC.Native.Aggregate.Packed.extract_other
#print axioms LeanC.Native.Aggregate.Packed.read_back
#print axioms LeanC.Native.Aggregate.Packed.adjacent
#print axioms LeanC.Native.Aggregate.Packed.store_exists
#print axioms LeanC.Native.Aggregate.Packed.unique
#print axioms LeanC.Native.Aggregate.Packed.exact_step
#print axioms LeanC.Native.Aggregate.Packed.normalized
#print axioms LeanC.Native.Aggregate.Packed.Written.read
#print axioms LeanC.Native.Aggregate.Packed.Written.neighbor
#print axioms LeanC.Native.Aggregate.Packed.Written.store
#print axioms LeanC.Native.Aggregate.Packed.update_at
#print axioms LeanC.Native.Resource.initialize_writable_field
#print axioms LeanC.Native.Resource.include_history
#print axioms LeanC.Native.Resource.Extra.store
#print axioms LeanC.Native.Resource.Executes.store
#print axioms LeanC.Native.Resource.certifyBitUpdateIn
#print axioms Examples.NativeUpdates.costs
#print axioms Examples.NativeUpdates.write_read
#print axioms LeanC.boundedIndex?_some
#print axioms LeanC.boundedIndex?_domain
#print axioms LeanC.Native.Control.emitted
#print axioms LeanC.Native.Resource.maxTests_sound
#print axioms LeanC.Native.Resource.consume_resources
#print axioms LeanC.Native.Resource.static_frame
#print axioms LeanC.Native.Static.lookup_domain
#print axioms LeanC.Native.Static.lookup_iff
#print axioms LeanC.Native.Static.lookup_range
#print axioms LeanC.Native.Static.lookup_selects
#print axioms LeanC.Native.Static.computed_load
#print axioms LeanC.Native.Static.reads_domain
#print axioms LeanC.Native.Static.reads_result
#print axioms LeanC.Native.Static.computed_correct
#print axioms LeanC.Native.Resource.certifyComputedIndexIn
#print axioms LeanC.Native.Resource.certifyIntegerIndexIn
#print axioms LeanC.Native.Resource.computed_index_in_frame
#print axioms Examples.NativeIndex.limits
#print axioms Examples.NativeIndex.invalid
#print axioms Examples.NativeIndex.read_value
#print axioms Examples.NativeIndex.guarded_exact
#print axioms Examples.NativeIndex.guarded_read
#print axioms LeanC.CAllocationResult.granted
#print axioms LeanC.CAllocationResult.exists_of_grant
#print axioms LeanC.CAllocationResult.lookup_after
#print axioms LeanC.Native.exact_global
#print axioms LeanC.Native.Heap.malloc
#print axioms LeanC.Native.Heap.Region.release
#print axioms LeanC.Native.Heap.copy_prefix
#print axioms LeanC.Native.Heap.Realizes.allocate
#print axioms LeanC.Native.Heap.Realizes.release
#print axioms LeanC.Native.Heap.Realizes.resize
#print axioms LeanC.Native.Heap.Realizes.no_block
#print axioms LeanC.Native.Heap.Realizes.initialize
#print axioms LeanC.Native.Heap.Realizes.access
#print axioms LeanC.Native.Heap.Realizes.unsigned
#print axioms LeanC.Native.Heap.Initialized.unique
#print axioms LeanC.Native.Heap.Initialized.other_index
#print axioms LeanC.Native.Heap.Initialized.other_block
#print axioms LeanC.Native.Heap.fresh_uninitialized
#print axioms LeanC.Native.Heap.read_iff
#print axioms LeanC.Native.Heap.null_unreadable
#print axioms LeanC.Native.Heap.dead_unreadable
#print axioms LeanC.Native.Heap.misaligned_unreadable
#print axioms LeanC.Native.Heap.Realizes.one_past_unreadable
#print axioms LeanC.Native.Heap.Realizes.stale
#print axioms LeanC.Native.Heap.read_some
#print axioms LeanC.Native.Heap.read_write
#print axioms LeanC.Native.Heap.Agrees.initialize
#print axioms LeanC.Native.Heap.Agrees.release
#print axioms LeanC.Native.Heap.Agrees.allocate
#print axioms LeanC.Native.Heap.correct
#print axioms LeanC.Native.Heap.Destination.assign
#print axioms LeanC.Native.Heap.malloc_space
#print axioms LeanC.Native.Heap.free_space
#print axioms LeanC.Native.Heap.copy_space
#print axioms LeanC.Native.Heap.allocation_args
#print axioms LeanC.Native.Heap.allocate_statement
#print axioms LeanC.Native.Heap.free_statement
#print axioms LeanC.Native.Heap.no_retained
#print axioms LeanC.Native.Resource.certifyHeapReadIn
#print axioms LeanC.Native.Resource.certifyHeapStoreIn
#print axioms LeanC.Native.Resource.ExactArgs.cons
#print axioms LeanC.Native.Resource.call_entry
#print axioms LeanC.Native.Resource.call_external
#print axioms LeanC.Native.Resource.Executes.externalCall
#print axioms Examples.NativeHeap.run
#print axioms Examples.NativeHeap.linked
#print axioms Examples.NativeHeap.initialized
#print axioms Examples.NativeHeap.noProviders
#print axioms Examples.NativeHeap.before_body
#print axioms Examples.NativeHeap.after_body
#print axioms Examples.NativeHeap.complete
#print axioms Examples.NativeHeap.all_starts
#print axioms Examples.NativeHeap.execution
#print axioms LeanC.Native.Control.selected
#print axioms LeanC.Native.Control.join
#print axioms LeanC.Native.Resource.guardedStoreHistory.budget
#print axioms LeanC.Native.Resource.guardedStoreHistory.silent
#print axioms LeanC.Native.Resource.Executes.guardedStore
#print axioms LeanC.Native.Resource.certifyPointerIn
#print axioms LeanC.Native.Resource.certifyPointerReadIn
#print axioms LeanC.Native.Resource.certifyPointerStoreIn
#print axioms LeanC.Native.Heap.shift_value
#print axioms LeanC.Native.Heap.shift_exact
#print axioms LeanC.Native.Heap.Pointer.EvalIn.bounds
#print axioms LeanC.Native.Heap.Pointer.add_domain
#print axioms LeanC.Native.Heap.Pointer.selected
#print axioms LeanC.Native.Heap.Pointer.Ready.keep
#print axioms LeanC.Native.Heap.Pointer.address
#print axioms LeanC.Native.Heap.Pointer.form
#print axioms LeanC.Native.Heap.Pointer.read
#print axioms LeanC.Native.Heap.Pointer.assign
#print axioms LeanC.Native.Heap.Realizes.valid_address
#print axioms LeanC.Native.Heap.Realizes.weak_valid
#print axioms LeanC.Native.Heap.Realizes.alias_iff
#print axioms LeanC.Native.Heap.Realizes.one_past_unwritable
#print axioms Examples.NativeHeap.runAt
#print axioms Examples.NativeHeap.completeAt
#print axioms Examples.NativeOffset.difference
#print axioms Examples.NativeOffset.past_source
#print axioms Examples.NativeOffset.write_source
#print axioms Examples.NativeOffset.read_source
#print axioms Examples.NativeOffset.too_low
#print axioms Examples.NativeOffset.form_past
#print axioms Examples.NativeOffset.complete
#print axioms Examples.NativeOffset.execution
#print axioms LeanC.Native.Resource.branch_steps
#print axioms LeanC.Native.Resource.Executes.branch
#print axioms LeanC.Native.Resource.Executes.skip
#print axioms LeanC.Native.Resource.certifyBranchIn
#print axioms LeanC.Native.Heap.request_statement
#print axioms LeanC.Native.Heap.request_skipped
#print axioms Examples.NativeBranch.choose
#print axioms Examples.NativeBranch.evaluate
#print axioms Examples.NativeBranch.skipped
#print axioms Examples.NativeAdmission.checked
#print axioms Examples.NativeAdmission.agrees
#print axioms Examples.NativeAdmission.execute
#print axioms Examples.NativeAdmission.rejected
#print axioms Examples.NativeAdmission.nonpositive
#print axioms Examples.NativeAdmission.inputs_match
#print axioms Examples.NativeAdmission.run
#print axioms LeanC.Native.Volatile.in_range
#print axioms LeanC.Native.Volatile.normalized
#print axioms LeanC.Native.Volatile.signal
#print axioms LeanC.Native.Volatile.signal_iff
#print axioms LeanC.Native.Volatile.numeric_iff
#print axioms LeanC.Native.Volatile.Read.observe
#print axioms LeanC.Native.Volatile.load_iff
#print axioms LeanC.Native.Volatile.load_numeric
#print axioms LeanC.Native.Volatile.numeric_required
#print axioms LeanC.Native.Volatile.store_iff
#print axioms LeanC.Native.Volatile.Place.pointer
#print axioms LeanC.Native.Volatile.builtin_step
#print axioms LeanC.Native.Volatile.read_step
#print axioms LeanC.Native.Volatile.write_step
#print axioms LeanC.Native.Volatile.layout
#print axioms LeanC.Native.Volatile.initialized
#print axioms LeanC.Native.Volatile.Bound.ready
#print axioms LeanC.Native.Volatile.Bound.no_plain_access
#print axioms LeanC.Native.Volatile.init_exists
#print axioms LeanC.Native.Volatile.no_public
#print axioms LeanC.Native.Volatile.execute_read
#print axioms LeanC.Native.Volatile.execute_write
#print axioms LeanC.Native.Volatile.unqualify_value
#print axioms LeanC.Native.Volatile.correct
#print axioms LeanC.Native.Volatile.delivers
#print axioms LeanC.Native.Resource.eventHistory.single
#print axioms LeanC.Native.Resource.eventHistory.budget
#print axioms LeanC.Native.Resource.Executes.event
#print axioms LeanC.Native.Resource.Executes.selected
#print axioms LeanC.Native.Resource.HoldsInt.unique
#print axioms LeanC.Native.Resource.conditional_time
#print axioms LeanC.Native.Resource.conditional_space
#print axioms LeanC.Native.Resource.certifyEffectfulBranchIn
#print axioms LeanC.Native.Resource.certifyVolatileReadIn
#print axioms LeanC.Native.Resource.certifyVolatileIntegerStoreIn
#print axioms LeanC.Native.Resource.certifyVolatileStoreIn
#print axioms LeanC.Native.Resource.stopped
#print axioms LeanC.Native.Resource.Total.after_prefix
#print axioms LeanC.Native.Resource.Total.all_returns
#print axioms LeanC.Native.Main.initial_unique
#print axioms LeanC.Native.Main.enter
#print axioms LeanC.Native.Main.begin_sequence
#print axioms LeanC.Native.Main.resume_sequence
#print axioms LeanC.Native.Main.return_value
#print axioms Examples.NativeVolatile.choose
#print axioms Examples.NativeVolatile.write
#print axioms Examples.NativeVolatile.estimates_exact
#print axioms Examples.NativeVolatile.choose_run
#print axioms Examples.NativeVolatile.run
#print axioms Examples.NativeVolatile.initialized
#print axioms Examples.NativeVolatile.before_body
#print axioms Examples.NativeVolatile.after_body
#print axioms Examples.NativeVolatile.complete
#print axioms Examples.NativeVolatile.all_starts
#print axioms Examples.NativeVolatile.all_prefixes
#print axioms Examples.NativeVolatile.all_returns
#print axioms Examples.NativeVolatile.every_input
#print axioms Examples.NativeVolatile.observations_iff
#print axioms LeanC.Native.Resource.Executes.conditional
#print axioms LeanC.Native.Resource.Logic.constant
#print axioms LeanC.Native.Resource.Logic.normalized
#print axioms LeanC.Native.Resource.Logic.time
#print axioms LeanC.Native.Resource.Logic.space
#print axioms LeanC.Native.Resource.Logic.delivers
#print axioms LeanC.Native.Resource.certifyShortCircuitIn
#print axioms Examples.NativeVolatile.logical
#print axioms Examples.NativeVolatile.logical_cost
#print axioms Examples.NativeVolatile.logical_run
#print axioms Examples.NativeVolatile.alwaysTrue
#print axioms Examples.NativeVolatile.no_global_needed
#print axioms Examples.NativeVolatile.skip_exact
#print axioms LeanC.Native.Resource.resolved_entry
#print axioms LeanC.Native.Resource.Executes.call
#print axioms LeanC.Native.Resource.Returns.atSize
#print axioms LeanC.Native.Resource.invocation_time
#print axioms LeanC.Native.Resource.invocation_space
#print axioms LeanC.Native.Resource.nullary_costs
#print axioms LeanC.Native.Resource.invocation_split
#print axioms LeanC.Native.Resource.returned.delivers
#print axioms LeanC.Native.Resource.certifyNullaryIn
#print axioms LeanC.Native.Resource.Executes.binaryAfter
#print axioms LeanC.Native.Resource.WideSum.charges
#print axioms LeanC.Native.Resource.WideSum.apply_iff
#print axioms LeanC.Native.Resource.WideSum.sum_range
#print axioms LeanC.Native.Resource.WideSum.delivers
#print axioms LeanC.Native.Resource.certifyWideSumIn
#print axioms Examples.NativeVolatile.fn_returns
#print axioms Examples.NativeVolatile.named
#print axioms Examples.NativeVolatile.Observation.range
#print axioms Examples.NativeVolatile.sample
#print axioms Examples.NativeVolatile.linked
#print axioms Examples.NativeVolatile.sample_cost
#print axioms Examples.NativeVolatile.sample_run
#print axioms Examples.NativeVolatile.twice
#print axioms Examples.NativeVolatile.twice_cost
#print axioms Examples.NativeVolatile.twice_run
#print axioms Examples.NativeVolatile.Caller.initialized
#print axioms Examples.NativeVolatile.Caller.resolved
#print axioms Examples.NativeVolatile.Caller.setup
#print axioms Examples.NativeVolatile.Caller.exit
#print axioms Examples.NativeVolatile.Caller.all_starts
#print axioms LeanC.Native.Resource.Resolves.unique
#print axioms Examples.NativeVolatile.Caller.signature_iff
#print axioms LeanC.CVarScope.witnessAt
#print axioms LeanC.Native.Resource.sequence_split
#print axioms LeanC.Native.Resource.scalar_result
#print axioms LeanC.Native.Resource.scalar_cast
#print axioms LeanC.Native.Resource.Argument.integer
#print axioms LeanC.Native.Resource.Argument.scalar
#print axioms LeanC.Native.Resource.Argument.checked
#print axioms LeanC.Native.Resource.Arguments.original
#print axioms LeanC.Native.Resource.Arguments.arity
#print axioms LeanC.Native.Resource.Arguments.Eval.exact
#print axioms LeanC.Native.Resource.Arguments.execute
#print axioms LeanC.Native.Resource.Arguments.steps_exact
#print axioms LeanC.Native.Resource.Arguments.storage_cons
#print axioms LeanC.Native.Resource.Arguments.projections
#print axioms LeanC.Native.Resource.Arguments.nested
#print axioms LeanC.Native.Resource.Arguments.delivers
#print axioms LeanC.Native.Resource.certifyCallIn
#print axioms LeanC.Native.Resource.Extra.allocation
#print axioms LeanC.Native.Resource.Extra.frame
#print axioms LeanC.Native.Resource.Extra.released
#print axioms LeanC.Native.Resource.frame_release_unchanged
#print axioms LeanC.Native.initialized_frame_releases
#print axioms LeanC.Native.Aggregate.scalar_roundtrip
#print axioms LeanC.Native.Parameters.bind
#print axioms LeanC.Native.Parameters.Bound.read
#print axioms LeanC.Native.Parameters.Bound.no_growth
#print axioms LeanC.Native.Parameters.names
#print axioms LeanC.Native.Parameters.writable
#print axioms LeanC.Native.Parameters.frame_exists
#print axioms LeanC.Native.Parameters.Frame.space
#print axioms LeanC.Native.Parameters.Frame.preserves
#print axioms LeanC.Native.Parameters.Frame.enter
#print axioms LeanC.Native.Parameters.Frame.exit
#print axioms LeanC.Native.Parameters.Frame.returns
#print axioms Examples.NativeArguments.inputs_unique
#print axioms Examples.NativeArguments.original
#print axioms Examples.NativeArguments.namedSample
#print axioms Examples.NativeArguments.namedCombine
#print axioms Examples.NativeArguments.traversal
#print axioms Examples.NativeArguments.costs
#print axioms Examples.NativeArguments.args_ready
#print axioms Examples.NativeArguments.eval
#print axioms Examples.NativeArguments.run
#print axioms Examples.NativeArguments.initialized
#print axioms Examples.NativeArguments.resolved
#print axioms Examples.NativeArguments.linked_combine
#print axioms Examples.NativeArguments.setup
#print axioms Examples.NativeArguments.exit
#print axioms Examples.NativeArguments.all_starts
#print axioms LeanC.Clight.common_promoted
#print axioms LeanC.Clight.IntegerTerm.ringExpr
#print axioms LeanC.Clight.IntegerTerm.divisionExpr
#print axioms LeanC.Clight.IntegerTerm.bitExpr
#print axioms LeanC.Clight.IntegerTerm.comparisonExpr
#print axioms LeanC.Clight.IntegerTerm.shiftExpr
#print axioms LeanC.Native.Resource.BinaryInteger.agrees
#print axioms LeanC.Native.Resource.BinaryInteger.correct
#print axioms LeanC.Native.Resource.BinaryInteger.read_exact
#print axioms LeanC.Native.Resource.BinaryInteger.delivers
#print axioms LeanC.Native.Resource.BinaryInteger.costs
#print axioms LeanC.Native.Resource.certifyBinaryIn
#print axioms LeanC.Native.Resource.Law.Check.sound
#print axioms LeanC.Native.Resource.Rules.Check.sound
#print axioms LeanC.Native.Resource.Certified.withResource
#print axioms LeanC.Native.Resource.Certified.withResource_preserves
#print axioms LeanC.Native.Resource.Certified.fitsAt_sound
#print axioms LeanC.Native.Resource.Certified.deliverWithin
#print axioms Examples.NativeBinary.calculation
#print axioms Examples.NativeBinary.costs
#print axioms Examples.NativeBinary.saved
#print axioms Examples.NativeBinary.ready
#print axioms Examples.NativeBinary.left_result
#print axioms Examples.NativeBinary.right_result
#print axioms Examples.NativeBinary.run
#print axioms Examples.NativeLimits.unchanged
#print axioms Examples.NativeLimits.within_iff
#print axioms Examples.NativeLimits.deliver
#print axioms Examples.NativeLimits.exact_code
#print axioms LeanC.Clight.MemberEncoding.inherited_spec
#print axioms LeanC.Clight.MemberEncoding.word_decodes
#print axioms LeanC.Clight.MemberEncodings.words_decode
#print axioms LeanC.Native.Aggregate.PlainArray.layout
#print axioms LeanC.Native.Aggregate.PlainArray.full
#print axioms LeanC.Native.Aggregate.PlainArray.element
#print axioms LeanC.Native.Aggregate.PlainArray.outside
#print axioms LeanC.Native.Aggregate.PlainArray.inside
#print axioms LeanC.Native.Aggregate.LiveField.element_access
#print axioms LeanC.Native.Aggregate.LiveField.initialize_element
#print axioms LeanC.Native.Aggregate.LiveField.element_revoked
#print axioms LeanC.Native.Aggregate.PlainArray.decay
#print axioms LeanC.Native.Aggregate.array_add
#print axioms LeanC.Native.Aggregate.PlainArray.address
#print axioms LeanC.Native.Aggregate.PlainArray.load
#print axioms LeanC.Native.Aggregate.element_before
#print axioms LeanC.Native.Aggregate.load_other_element
#print axioms LeanC.Native.Aggregate.PlainArray.index_range
#print axioms LeanC.Native.Aggregate.LiveField.element_after_release
#print axioms LeanC.Native.Aggregate.LiveField.fill
#print axioms LeanC.Native.Aggregate.ArrayEntry.unchanged
#print axioms LeanC.Native.Aggregate.PathCorrect.initialize_array
#print axioms LeanC.Native.Aggregate.PathCorrect.element_value
#print axioms LeanC.Native.Resource.certifyArrayIndexIn
#print axioms LeanC.Native.Resource.array_index_domain
#print axioms LeanC.Native.Resource.certifyArrayIndexAtIn
#print axioms LeanC.Native.Resource.Index.costs
#print axioms LeanC.Native.Resource.Index.execute
#print axioms LeanC.Native.Resource.Index.delivers
#print axioms LeanC.Native.Resource.certifyArrayAfterIn
#print axioms LeanC.Native.Resource.certifyStaticAfterIn
#print axioms Examples.NativeArrayField.selection
#print axioms Examples.NativeArrayField.path
#print axioms Examples.NativeArrayField.layout
#print axioms Examples.NativeArrayField.small
#print axioms Examples.NativeArrayField.plain
#print axioms Examples.NativeArrayField.past
#print axioms Examples.NativeArrayField.selected
#print axioms Examples.NativeArrayField.matched
#print axioms Examples.NativeArrayField.fresh
#print axioms Examples.NativeArrayField.costs
#print axioms Examples.NativeArrayField.all_inputs
#print axioms Examples.SourceCall.identityReady
#print axioms Examples.SourceCall.identityIndex
#print axioms Examples.NativeArrayAfter.costs
#print axioms Examples.IntegerSum.fits_iff
#print axioms Examples.NativeArguments.charges_preserved
#print axioms Examples.NativeArguments.sum_result
#print axioms Examples.NativeArrayAfter.resolves
#print axioms Examples.NativeArrayAfter.all_inputs
#print axioms LeanC.BigO.uniform
#print axioms LeanC.Native.Resource.Actual.endpoint
#print axioms LeanC.Native.Resource.Budget.exit_le_peak
#print axioms LeanC.Native.Resource.Budget.complexity
#print axioms LeanC.Native.Resource.Rules.measure_bound
#print axioms LeanC.Native.Resource.Certified.lowering_complexity
#print axioms Examples.NativeGrowth.callSteps
#print axioms Examples.NativeGrowth.callSpace
#print axioms Examples.NativeGrowth.event_bound
#print axioms Examples.NativeGrowth.nested
#print axioms Examples.NativeGrowth.heapTime
#print axioms Examples.NativeGrowth.heapSpace
#print axioms Examples.NativeGrowth.heap
#print axioms LeanC.Native.Resource.Certified.deliverBy
#print axioms LeanC.Native.Resource.Certified.deliver
#print axioms Examples.NativeLimits.inhabited
#print axioms Examples.NativeLimits.covers
#print axioms Examples.NativeAllowed.sample
#print axioms Examples.NativeAllowed.restricted
#print axioms Examples.NativeAllowed.publish
#print axioms Examples.NativeAllowed.publishWithin
#print axioms Examples.NativeAllowed.flag_required
#print axioms Examples.NativeAllowed.exact_code
#print axioms Examples.NativeAllowed.run
#print axioms LeanC.CFunc.invoke_bounds
#print axioms LeanC.exprTime_in_o1
#print axioms LeanC.exprMem_in_o1
#print axioms Examples.NativeVolatile.source_cost
#print axioms Examples.NativeVolatile.twice_work
#print axioms LeanC.CExpr.standard
#print axioms LeanC.CExpr.costs_get
#print axioms LeanC.Native.Resource.Certified.source_costs
#print axioms Examples.SourceComplexity.exact_costs
#print axioms Examples.SourceComplexity.growth
#print axioms Examples.SourceComplexity.timeSpec
#print axioms Examples.SourceComplexity.memorySpec
#print axioms Examples.SourceComplexity.nested
#print axioms LeanC.Native.Heap.Copied.range
#print axioms LeanC.Native.Heap.Copied.chunk
#print axioms LeanC.Native.Heap.outside_other
#print axioms LeanC.Native.Heap.copy_one
#print axioms LeanC.Native.Heap.outside_step
#print axioms LeanC.Native.Heap.Copied.step
#print axioms LeanC.Native.Heap.allocation_value
#print axioms LeanC.Native.Heap.Copy.counter_value
#print axioms LeanC.Native.Heap.Copy.previous_value
#print axioms LeanC.Native.Heap.Copy.address
#print axioms LeanC.Native.Heap.Copy.move_step
#print axioms LeanC.Native.Heap.Copy.Runs.done
#print axioms LeanC.Native.Heap.Copy.Runs.next
#print axioms LeanC.Native.Heap.Copy.run
#print axioms LeanC.Native.Heap.Copy.minimum
#print axioms LeanC.Native.Heap.Copy.full
#print axioms LeanC.Native.Heap.Copy.execute
#print axioms LeanC.Native.Heap.read_resized
#print axioms LeanC.Native.Heap.Agrees.resize
#print axioms LeanC.Native.Heap.Resize.finish
#print axioms LeanC.Native.Heap.Resize.Result.read
#print axioms LeanC.Native.Heap.Resize.Result.uninitialized
#print axioms LeanC.Native.Heap.Resize.Result.stale
#print axioms LeanC.Native.Heap.Resize.costs
#print axioms LeanC.Native.Heap.Resize.execute
#print axioms LeanC.Native.Heap.Resize.request
#print axioms Examples.NativeResize.execute
#print axioms LeanC.CExpr.usage_fits
#print axioms LeanC.CExpr.resource_fits
#print axioms LeanC.CExpr.assignment_fits
#print axioms LeanC.CExpr.Usage.Fits.seq
#print axioms LeanC.CExpr.Usage.Fits.branch
#print axioms LeanC.CExpr.Usage.Fits.binary
#print axioms LeanC.CExpr.Usage.arguments
#print axioms LeanC.CExpr.Usage.complexity
#print axioms LeanC.CExpr.complexity
#print axioms LeanC.CExpr.ResourceProof.derive
#print axioms LeanC.CExpr.ResourceProof.transfer
#print axioms LeanC.CExpr.constructI32
#print axioms LeanC.CExpr.constructConstantI32
#print axioms LeanC.CExpr.DefinedI32.admitted
#print axioms LeanC.CExpr.DefinedI32.lower
#print axioms LeanC.CExpr.DefinedI32.correct
#print axioms LeanC.CExpr.DefinedI32.implements
#print axioms LeanC.CExpr.DefinedI32.assign
#print axioms LeanC.ScopedDraft.admits_iff
#print axioms LeanC.ScopedDraft.admits_requiring
#print axioms LeanC.ScopedDraft.constant_time
#print axioms LeanC.I32EvaluatesIn.constant
#print axioms LeanC.constant_work
#print axioms LeanC.constant_cells
#print axioms LeanC.CFunc.usage_fits
#print axioms LeanC.CFunc.return_usage
#print axioms LeanC.CFunc.invoke_at_size
#print axioms LeanC.CFunc.invoke_usage
#print axioms LeanC.Native.Control.pathCost_subset
#print axioms LeanC.Native.Control.EvalIn.pathCost
#print axioms LeanC.Native.Control.EvalIn.path_bounds
#print axioms LeanC.Native.Control.EvalIn.leaf_input
#print axioms LeanC.Native.Resource.Certified.source_bounds
#print axioms LeanC.Native.Resource.Certified.complexity
#print axioms LeanC.Native.Resource.Certified.fitsSourceAt_sound
#print axioms Examples.NativeLimits.source_iff
#print axioms Examples.NativeLimits.delivered_usage
#print axioms Examples.SourceComplexity.usage_one
#print axioms Examples.SourceComplexity.all_paths
#print axioms Examples.SourceComplexity.nested_path
#print axioms Examples.SourceComplexity.no_constant_budget
#print axioms Examples.SourceComplexity.wrapper_path
#print axioms Examples.SourceComplexity.addition_accepted
#print axioms Examples.SourceComplexity.nested_rejected
#print axioms Examples.SourceComplexity.linear_accepted
#print axioms Examples.SourceComplexity.increment
#print axioms Examples.SourceComplexity.increment_bounds
#print axioms Examples.SourceComplexity.increment_rejected
#print axioms Examples.NativeResources.fast_conditional
#print axioms Examples.NativeResources.Staged.no_nested_code
#print axioms Examples.NativeResources.Staged.generated_exact
#print axioms Examples.NativeControl.guarded_work
#print axioms LeanC.CExpr.DefinedI32.initialized
#print axioms LeanC.CExpr.constantResources
#print axioms LeanC.Clight.IntegerBindings.initialized
#print axioms LeanC.Clight.IntegerBindings.fresh
#print axioms LeanC.Clight.IntegerBindings.restrict
#print axioms LeanC.Clight.IntegerTerm.scalarCost
#print axioms LeanC.Clight.FloatTerm.scalarCost
#print axioms LeanC.Clight.ScalarTerm.scalarCost
#print axioms LeanC.Clight.IntegerTerm.Evaluates.inScope
#print axioms LeanC.Clight.FloatTerm.Evaluates.inScope
#print axioms LeanC.Clight.ScalarTerm.Evaluates.inScope
#print axioms LeanC.Clight.CheckedScalarExpr.prepare
#print axioms LeanC.Clight.CheckedScalarExpr.prepareConstant
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.lower
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.correct
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.implements
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.assign
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.assign_exact
#print axioms LeanC.Native.Control.EvalIn.inScope
#print axioms LeanC.Native.Control.constant
#print axioms LeanC.Native.Control.prepare
#print axioms LeanC.Native.Control.prepareConstant
#print axioms LeanC.Native.Control.Prepared.lower
#print axioms LeanC.Native.Control.Prepared.implements
#print axioms LeanC.Native.Control.Prepared.assign
#print axioms LeanC.Native.Control.Prepared.assign_exact
#print axioms LeanC.FloatControl.Evaluates.ifFloatYes
#print axioms LeanC.FloatControl.Evaluates.ifFloatNo
#print axioms LeanC.FloatControl.Evaluates.inScope
#print axioms LeanC.FloatControl.constant
#print axioms LeanC.FloatControl.pathCost_subset
#print axioms LeanC.FloatControl.Evaluates.path_bounds
#print axioms LeanC.FloatControl.prepare
#print axioms LeanC.FloatControl.prepareConstant
#print axioms LeanC.FloatControl.Prepared.lower
#print axioms LeanC.FloatControl.Prepared.implements
#print axioms LeanC.FloatControl.Prepared.assign
#print axioms LeanC.FloatControl.Prepared.assign_exact
#print axioms Examples.NativeControl.Wide.prepared
#print axioms Examples.NativeScalar.guardReady
#print axioms Examples.NativeScalar.defined
#print axioms Examples.NativeScalar.guarded_exact
#print axioms Examples.NativeScalar.guardedAssignment
#print axioms LeanC.CExpr.fixedResources
#print axioms LeanC.CExpr.DefinedI32.covered
#print axioms LeanC.Clight.CheckedScalarExpr.Prepared.covered
#print axioms LeanC.Clight.ObjectFrame.bytes_exact
#print axioms LeanC.Clight.ObjectFrame.fresh
#print axioms LeanC.Clight.LocalObjectRef.location
#print axioms LeanC.Clight.LocalObjectRef.slotBound
#print axioms LeanC.Clight.LocalObjectRef.temporary
#print axioms LeanC.Clight.LocalObjectRef.prepare
#print axioms LeanC.Clight.LocalObjectRef.prepareConstant
#print axioms LeanC.Clight.LocalObjectRef.Prepared.assign
#print axioms LeanC.Clight.LocalObjectRef.Prepared.covered
#print axioms LeanC.Clight.LocalObjectRef.Prepared.implements
#print axioms LeanC.Native.Control.Prepared.covered
#print axioms LeanC.FloatControl.Prepared.covered
#print axioms LeanC.Native.Resource.certifyReadIn
#print axioms LeanC.Native.Resource.Certified.Covered.deliver
#print axioms LeanC.Native.Resource.Certified.Covered.exact
#print axioms LeanC.Native.Static.byteEntry_size
#print axioms LeanC.Native.Static.pool_cells
#print axioms LeanC.Native.Static.literal_cost
#print axioms LeanC.Native.Static.index_cost
#print axioms LeanC.Native.Static.prepare
#print axioms LeanC.Native.Static.prepareIndex
#print axioms LeanC.Native.Static.prepareConstant
#print axioms LeanC.Native.Static.prepareIndexConstant
#print axioms LeanC.Native.Static.prepareRead
#print axioms LeanC.Native.Static.computed_cost
#print axioms LeanC.Native.Static.prepareReadConstant
#print axioms LeanC.Native.Static.PreparedRead.inScope
#print axioms LeanC.Native.Static.PreparedRead.inBounds
#print axioms LeanC.Native.Static.PreparedRead.pathBounds
#print axioms LeanC.Native.Static.prepareFromControl
#print axioms LeanC.Native.Static.poolId_injective
#print axioms LeanC.Native.Static.poolNames
#print axioms LeanC.Native.Static.installedAt
#print axioms LeanC.Native.Static.initPool
#print axioms LeanC.Native.Static.poolBytes
#print axioms LeanC.Native.Static.poolFresh
#print axioms LeanC.Native.Static.differentBlocks
#print axioms LeanC.Native.Static.poolFrame
#print axioms LeanC.Native.Static.poolBlock
#print axioms LeanC.Native.Static.block_eq
#print axioms LeanC.Native.Static.realized
#print axioms LeanC.Native.Static.Prepared.assign
#print axioms LeanC.Native.Static.PreparedIndex.assign
#print axioms LeanC.Native.Static.PreparedRead.assign
#print axioms LeanC.Native.Static.Prepared.covered
#print axioms LeanC.Native.Static.PreparedIndex.covered
#print axioms LeanC.Native.Static.PreparedRead.covered
#print axioms LeanC.Native.Static.PreparedRead.implements
#print axioms Examples.NativeStatic.sizes
#print axioms Examples.NativeStatic.readyText
#print axioms Examples.NativeStatic.readyFirst
#print axioms Examples.NativeStatic.localBytes
#print axioms Examples.NativeStatic.distinct_tables
#print axioms Examples.NativeStatic.initializer_size
#print axioms Examples.NativeStatic.address
#print axioms Examples.NativeIndex.sourceRead
#print axioms Examples.NativeIndex.ready
#print axioms Examples.NativeIndex.insufficient
#print axioms Examples.NativeIndex.monitoredRead
#print axioms Examples.NativeIndex.delivered
#print axioms Examples.NativeIndex.sameCode
#print axioms LeanC.Native.Heap.stride_pos
#print axioms LeanC.Native.Heap.ValidContents.empty
#print axioms LeanC.Native.Heap.ValidContents.write
#print axioms LeanC.Native.Heap.realizeHeap
#print axioms LeanC.Native.Heap.realizeContents
#print axioms LeanC.Native.Heap.contents_iff
#print axioms LeanC.Native.Heap.Pointer.EvalIn.inScope
#print axioms LeanC.Native.Heap.Pointer.constant
#print axioms LeanC.Native.Heap.Pointer.defineAt
#print axioms LeanC.Native.Heap.Pointer.Defined.prepare
#print axioms LeanC.Native.Heap.Pointer.Defined.prepareConstant
#print axioms LeanC.Native.Heap.Pointer.prepareRead
#print axioms LeanC.Native.Heap.Pointer.prepareReadConstant
#print axioms LeanC.Native.Heap.Pointer.prepareStore
#print axioms LeanC.Native.Heap.Pointer.prepareStoreConstant
#print axioms LeanC.Native.Heap.Pointer.PreparedStore.written
#print axioms LeanC.Native.Heap.Pointer.freshResult
#print axioms LeanC.Native.Heap.Pointer.Defined.ready
#print axioms LeanC.Native.Heap.Pointer.Prepared.assign
#print axioms LeanC.Native.Heap.Pointer.PreparedRead.assign
#print axioms LeanC.Native.Heap.Pointer.PreparedStore.assign
#print axioms LeanC.Native.Heap.Pointer.Prepared.covered
#print axioms LeanC.Native.Heap.Pointer.PreparedRead.covered
#print axioms LeanC.Native.Heap.Pointer.PreparedStore.covered
#print axioms LeanC.Native.Resource.Certified.atInputs
#print axioms Examples.NativeOffset.handle
#print axioms Examples.NativeOffset.pastReady
#print axioms Examples.NativeOffset.storeReady
#print axioms Examples.NativeOffset.readReady
#print axioms Examples.NativeOffset.invalidOther_rejected
#print axioms Examples.NativeOffset.endPointer
#print axioms Examples.NativeOffset.writeElement
#print axioms Examples.NativeOffset.readElement
#print axioms Examples.NativeOffset.delivered_body
#print axioms Examples.NativeOffset.delivered_past
#print axioms LeanC.CExpr.constantAssignment
#print axioms LeanC.Native.Resource.Certified.fromProof
#print axioms LeanC.Native.Resource.Certified.mapPost
#print axioms LeanC.Native.Aggregate.field_ranges
#print axioms LeanC.Native.Aggregate.accessField
#print axioms LeanC.Native.Aggregate.window_bounds
#print axioms LeanC.Native.Aggregate.lowerPath_ok
#print axioms LeanC.Native.Aggregate.coordinates_field
#print axioms LeanC.Native.Aggregate.FieldLayout.roundUp
#print axioms LeanC.Native.Aggregate.FieldLayout.bitAlignment
#print axioms LeanC.Native.Aggregate.FieldLayout.bitPositive
#print axioms LeanC.Native.Aggregate.FieldLayout.boundary_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.plainAlignment
#print axioms LeanC.Native.Aggregate.FieldLayout.dimensions_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.advance_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.endBits_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.alignment_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.unionBytes_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.measure_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.table_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.root_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.place_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.offset_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.locate_eq
#print axioms LeanC.Native.Aggregate.FieldLayout.selected
#print axioms LeanC.Native.Aggregate.FieldLayout.exact
#print axioms LeanC.Native.Aggregate.DeclaredPath.constant
#print axioms LeanC.Native.Aggregate.DeclaredPath.resolves
#print axioms LeanC.Native.Aggregate.DeclaredPath.lower
#print axioms LeanC.Native.Aggregate.DeclaredPath.small
#print axioms LeanC.Native.Aggregate.DeclaredPath.globals
#print axioms LeanC.Native.Aggregate.DeclaredPath.located
#print axioms LeanC.Native.Aggregate.FieldAccess.domain
#print axioms LeanC.Native.Aggregate.FieldAccess.observe
#print axioms LeanC.Native.Aggregate.FieldAccess.result
#print axioms LeanC.Native.Aggregate.FieldAccess.result_eq
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedRead.ranges
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareRead
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareReadConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCarrier
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCarrierConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareUpdate
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareUpdateConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.width_ok
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.result
#print axioms LeanC.Native.Aggregate.FieldAccess.readable_field
#print axioms LeanC.Native.Aggregate.FieldAccess.initialized
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedRead.result
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedRead.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedRead.covered
#print axioms LeanC.Native.Aggregate.FieldAccess.written
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.covered
#print axioms LeanC.Native.Aggregate.ArrayAccess.Reads.result
#print axioms LeanC.Native.Aggregate.ArrayAccess.reads
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareIndex
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareIndexConstant
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareRead
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareReadConstant
#print axioms LeanC.Native.Aggregate.ArrayAccess.selected
#print axioms LeanC.Native.Aggregate.ArrayAccess.initialized
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedIndex.assign
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedIndex.covered
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedRead.assign
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedRead.covered
#print axioms Examples.NativeComposite.selectedField
#print axioms Examples.NativeComposite.measured
#print axioms Examples.NativeComposite.oversized
#print axioms Examples.NativeResources.Field.initialized
#print axioms Examples.NativeResources.Field.original
#print axioms Examples.NativeResources.Field.readReady
#print axioms Examples.NativeResources.Field.monitoredRead
#print axioms Examples.NativeResources.Field.deliveredRead
#print axioms Examples.NativeUpdates.writeReady
#print axioms Examples.NativeUpdates.monitoredWrite
#print axioms Examples.NativeUpdates.deliveredWrite
#print axioms Examples.NativeUpdates.actual
#print axioms Examples.NativeArrayField.selectedArray
#print axioms Examples.NativeArrayField.measured
#print axioms Examples.NativeArrayField.data_valid
#print axioms Examples.NativeArrayField.readReady
#print axioms Examples.NativeArrayField.fixedReady
#print axioms Examples.NativeArrayField.missing_zero
#print axioms Examples.NativeArrayField.monitored
#print axioms Examples.NativeArrayField.monitoredFixed
#print axioms Examples.NativeArrayField.delivered
#print axioms Examples.NativeArrayField.deliveredFixed
#print axioms Examples.NativeArrayField.sameCode
#print axioms Examples.SignedSlice.selection
#print axioms Examples.SignedSlice.field
#print axioms Examples.SignedSlice.measured
#print axioms Examples.SignedSlice.valid
#print axioms Examples.SignedSlice.ready
#print axioms Examples.SignedSlice.delivered
#print axioms LeanC.Native.Aggregate.DeclaredPath.atPosition
#print axioms LeanC.Native.Aggregate.FieldAccess.bitsAt
#print axioms LeanC.Native.Aggregate.ArrayAccess.arrayAt
#print axioms Examples.NativeArrayField.extent
#print axioms LeanC.CHeap.empty_size
#print axioms LeanC.CHeap.free_size
#print axioms LeanC.CAllocationResult.fresh_size
#print axioms LeanC.CAllocationResult.resize_size
#print axioms LeanC.Native.Heap.ValidContents.free
#print axioms LeanC.Native.Heap.ValidContents.fresh
#print axioms LeanC.Native.Heap.ValidContents.resize
#print axioms LeanC.Native.Heap.admitted_iff
#print axioms LeanC.Native.Heap.evaluated
#print axioms LeanC.Native.Heap.Decision.agrees
#print axioms LeanC.Native.Heap.Decision.prepareFresh
#print axioms LeanC.Native.Heap.Decision.prepareResize
#print axioms LeanC.Native.Heap.Decision.fresh
#print axioms LeanC.Native.Heap.Decision.resize
#print axioms LeanC.Native.Heap.prepareRelease
#print axioms LeanC.Native.Heap.PreparedFresh.bounds
#print axioms LeanC.Native.Heap.PreparedResize.bounds
#print axioms LeanC.Native.Heap.PreparedRelease.bounds
#print axioms LeanC.Native.Heap.PreparedFresh.live
#print axioms LeanC.Native.Heap.PreparedResize.live
#print axioms LeanC.Native.Heap.PreparedResize.inhabited
#print axioms LeanC.Native.Heap.PreparedRelease.inhabited
#print axioms LeanC.Native.Heap.result_fresh
#print axioms LeanC.Native.Heap.allocator_memory
#print axioms LeanC.Native.Heap.PreparedFresh.covered
#print axioms LeanC.Native.Heap.PreparedResize.covered
#print axioms LeanC.Native.Heap.PreparedRelease.covered
#print axioms LeanC.Native.Heap.PreparedFresh.deliver
#print axioms LeanC.Native.Heap.PreparedResize.deliver
#print axioms LeanC.Native.Heap.PreparedRelease.deliver
#print axioms LeanC.Native.Heap.Usage.fresh_fits
#print axioms LeanC.Native.Heap.Usage.resize_fits
#print axioms LeanC.Native.Heap.Usage.fresh_space
#print axioms LeanC.Native.Heap.Usage.resize_space
#print axioms LeanC.Native.Heap.Usage.fresh_constant
#print axioms LeanC.Native.Heap.Usage.resize_work
#print axioms LeanC.Native.Heap.Usage.linear_cells
#print axioms LeanC.Native.Heap.Usage.resize_linear
#print axioms LeanC.Native.Heap.Usage.not_constant
#print axioms LeanC.Native.Heap.Usage.resize_mono
#print axioms Examples.NativeAdmission.admission
#print axioms Examples.NativeAdmission.fresh
#print axioms Examples.NativeAdmission.growing_rejected
#print axioms Examples.NativeAdmission.capped
#print axioms Examples.NativeAdmission.release
#print axioms Examples.NativeAdmission.monitored
#print axioms Examples.NativeAdmission.same_code
#print axioms Examples.NativeResize.resize
#print axioms Examples.NativeResize.growing_rejected
#print axioms Examples.NativeResize.monitored
#print axioms Examples.NativeResize.same_code
#print axioms LeanC.Clight.ScalarDecl.stored_range
#print axioms LeanC.CExpr.ResourceProof.seq
#print axioms LeanC.CExpr.SequenceProof.bounds
#print axioms LeanC.CExpr.SequenceProof.transfer
#print axioms LeanC.CExpr.ResourceProof.seqConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareStore
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareStoreConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.plain_observe
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedStore.readback
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedStore.reload
#print axioms LeanC.Native.Aggregate.FieldAccess.fresh_writable
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedStore.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedStore.covered
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedStore.storeReload
#print axioms LeanC.Native.Heap.Pointer.StoreContract.written
#print axioms LeanC.Native.Heap.Pointer.prepareScalarStore
#print axioms LeanC.Native.Heap.Pointer.prepareScalarStoreConstant
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.written
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.updated
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.reload
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.assign
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.covered
#print axioms LeanC.Native.Heap.Pointer.PreparedScalarStore.storeReload
#print axioms LeanC.Native.Resource.scalar_stored
#print axioms LeanC.Native.Resource.Certified.sequence
#print axioms Examples.MemberStore.selects
#print axioms Examples.MemberStore.selected
#print axioms Examples.MemberStore.offset
#print axioms Examples.MemberStore.ready
#print axioms Examples.MemberStore.result
#print axioms Examples.MemberStore.both
#print axioms Examples.MemberStore.separate
#print axioms Examples.MemberStore.pair_fits_iff
#print axioms Examples.MemberStore.rejected
#print axioms Examples.MemberStore.delivered
#print axioms Examples.MemberStore.monitored
#print axioms Examples.MemberStore.together
#print axioms Examples.MemberStore.checkedPair
#print axioms Examples.MemberStore.same_code
#print axioms Examples.MemberStore.run
#print axioms Examples.FloatStore.atIndex
#print axioms Examples.FloatStore.ready
#print axioms Examples.FloatStore.readback
#print axioms Examples.FloatStore.rounded_tie
#print axioms Examples.FloatStore.both
#print axioms Examples.FloatStore.delivered
#print axioms Examples.FloatStore.run
#print axioms LeanC.Native.integer_exact_with
#print axioms LeanC.Native.lowerIntegerWith_type
#print axioms LeanC.Native.IntegerCall.charges
#print axioms LeanC.Native.IntegerCall.prepare
#print axioms LeanC.Native.IntegerCall.prepareConstant
#print axioms LeanC.Native.IntegerCall.returnsFor
#print axioms LeanC.Native.IntegerCall.resolves
#print axioms LeanC.Native.IntegerCall.initialized
#print axioms LeanC.Native.IntegerCall.Prepared.original
#print axioms LeanC.Native.IntegerCall.Prepared.eval
#print axioms LeanC.Native.IntegerCall.Prepared.assign
#print axioms LeanC.Native.IntegerCall.Prepared.observed
#print axioms LeanC.Native.IntegerCall.Prepared.covered
#print axioms LeanC.Native.Aggregate.ArrayAccess.initializedIn
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareCall
#print axioms LeanC.Native.Aggregate.ArrayAccess.prepareCallConstant
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedCall.assign
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedCall.ready
#print axioms LeanC.Native.Aggregate.ArrayAccess.PreparedCall.covered
#print axioms Examples.SourceCall.reverseBody
#print axioms Examples.SourceCall.ready
#print axioms Examples.SourceCall.fits_iff
#print axioms Examples.SourceCall.delivered
#print axioms Examples.SourceCall.exact_code
#print axioms Examples.SourceCall.target_costs
#print axioms Examples.SourceCall.checkedRead
#print axioms Examples.SourceCall.same_code
#print axioms LeanC.CExpr.fixedAssignment
#print axioms LeanC.Native.Resource.Argument.thenUse
#print axioms LeanC.Native.Resource.testedValue
#print axioms LeanC.Native.IntegerCall.convertedFixed
#print axioms LeanC.Native.IntegerCall.initial
#print axioms LeanC.Native.IntegerCall.Prepared.asRhs
#print axioms LeanC.Native.IntegerCall.Prepared.assigned
#print axioms LeanC.Native.Aggregate.DeclaredPath.callFrame
#print axioms LeanC.Native.Aggregate.FieldAccess.writable_in
#print axioms LeanC.Native.Aggregate.FieldAccess.writable.unchanged
#print axioms LeanC.Native.Aggregate.FieldAccess.write_step
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCallStore
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCallStoreConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallStore.reload
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallStore.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallStore.covered
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallStore.storeReload
#print axioms LeanC.Native.Heap.Realizes.unchanged
#print axioms LeanC.Native.Heap.Agrees.unchanged
#print axioms LeanC.Native.Heap.Pointer.Ready.unchanged
#print axioms LeanC.Native.Heap.Pointer.Address.ofBound
#print axioms LeanC.Native.Heap.Pointer.prepareCallStore
#print axioms LeanC.Native.Heap.Pointer.prepareCallStoreConstant
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.updated
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.reload
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.assign
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.covered
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.storeReload
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepare
#print axioms LeanC.Native.Heap.Pointer.CallOffset.fixed
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareConstant
#print axioms LeanC.Native.Heap.Pointer.CallOffset.memberFixed
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareRead
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareStore
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareReadConstant
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareStoreConstant
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreAt.reload
#print axioms LeanC.Native.Heap.Pointer.CallOffset.assign
#print axioms LeanC.Native.Heap.Pointer.CallOffset.covered
#print axioms LeanC.Native.Heap.Pointer.CallOffset.Read.assign
#print axioms LeanC.Native.Heap.Pointer.CallOffset.Read.covered
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreAt.assign
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreAt.covered
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreAt.storeReload
#print axioms Examples.MemberCall.store
#print axioms Examples.MemberCall.both
#print axioms Examples.MemberCall.result
#print axioms Examples.MemberCall.delivered
#print axioms Examples.MemberCall.limited
#print axioms Examples.MemberCall.same_code
#print axioms Examples.HeapCall.store
#print axioms Examples.HeapCall.both
#print axioms Examples.HeapCall.backToStart
#print axioms Examples.HeapCall.writeFirst
#print axioms Examples.HeapCall.again
#print axioms Examples.HeapCall.observed
#print axioms Examples.HeapCall.endAddress
#print axioms Examples.HeapCall.noCellAtEnd
#print axioms Examples.HeapCall.pair_fits_iff
#print axioms Examples.HeapCall.rightSide
#print axioms Examples.HeapCall.pastEnd
#print axioms Examples.HeapCall.start
#print axioms Examples.HeapCall.read
#print axioms Examples.HeapCall.shiftedPair
#print axioms Examples.HeapCall.target_costs
#print axioms Examples.HeapCall.run
#print axioms LeanC.Native.IntegerCall.Prepared.assignAt
#print axioms LeanC.Native.IntegerCall.Prepared.together
#print axioms LeanC.Native.Resource.BinaryInteger.charges
#print axioms LeanC.Native.IntegerCall.Together.binary
#print axioms LeanC.Native.IntegerCall.Together.binaryConstant
#print axioms LeanC.Native.IntegerCall.Together.namedBoth
#print axioms LeanC.Native.IntegerCall.Together.resolves
#print axioms LeanC.Native.IntegerCall.Together.initialized
#print axioms LeanC.Native.IntegerCall.Together.ready
#print axioms LeanC.Native.IntegerCall.Together.evaluated
#print axioms LeanC.Native.IntegerCall.Together.thenUse
#print axioms LeanC.Native.IntegerCall.Together.Binary.assign
#print axioms LeanC.Native.IntegerCall.Together.Binary.covered
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareStoreCall
#print axioms LeanC.Native.Heap.Pointer.CallOffset.prepareStoreCallConstant
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreCall.reload
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreCall.assign
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreCall.covered
#print axioms LeanC.Native.Heap.Pointer.CallOffset.StoreCall.storeReload
#print axioms Examples.DoubleCall.pair
#print axioms Examples.DoubleCall.sum
#print axioms Examples.DoubleCall.differentBodies
#print axioms Examples.DoubleCall.store
#print axioms Examples.DoubleCall.shared
#print axioms Examples.DoubleCall.both
#print axioms Examples.DoubleCall.saved
#print axioms Examples.DoubleCall.fits_iff
#print axioms Examples.DoubleCall.zeroSum
#print axioms Examples.DoubleCall.sameCallee
#print axioms Examples.DoubleCall.delivered
#print axioms Examples.DoubleCall.costs
#print axioms Examples.DoubleCall.run
#print axioms LeanC.CVarRef.no_empty
#print axioms LeanC.CVarRef.same_slot_type
#print axioms LeanC.CFunc.signature
#print axioms LeanC.CFunc.invoke
#print axioms LeanC.programFindFunc_unique
#print axioms LeanC.exprCalls_declared
#print axioms LeanC.ProgramMeetsSpec.call_binding
#print axioms LeanC.ProgramMeetsSpec.same_slot
#print axioms LeanC.callResolves.ref
#print axioms LeanC.callResolves.signature_eq
#print axioms LeanC.Native.Aggregate.Packed.bit
#print axioms LeanC.Native.Aggregate.Packed.range
#print axioms LeanC.Native.Aggregate.Packed.window_eq
#print axioms LeanC.Native.Aggregate.Packed.read
#print axioms LeanC.Native.Aggregate.Packed.neighbor
#print axioms LeanC.Native.Aggregate.Packed.inserted
#print axioms LeanC.Native.Aggregate.Packed.Written.exactStore
#print axioms LeanC.Native.Aggregate.Packed.convert_low
#print axioms LeanC.Native.Aggregate.FieldAccess.point_eq
#print axioms LeanC.Native.Aggregate.FieldAccess.admits
#print axioms LeanC.Native.Aggregate.FieldAccess.afterUpdate
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.reload
#print axioms LeanC.Native.Aggregate.FieldAccess.Neighbor.read
#print axioms LeanC.Native.Resource.bitUpdateStep
#print axioms LeanC.Native.Aggregate.FieldAccess.initialized_after
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.storeReload
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCallUpdate
#print axioms LeanC.Native.Aggregate.FieldAccess.prepareCallUpdateConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.reload
#print axioms LeanC.Native.Aggregate.FieldAccess.preserveCarrier
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.covered
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.storeReload
#print axioms Examples.PackedCall.update
#print axioms Examples.PackedCall.checked
#print axioms Examples.PackedCall.plain
#print axioms Examples.PackedCall.answer_eq
#print axioms Examples.PackedCall.result
#print axioms Examples.PackedCall.fits_iff
#print axioms Examples.PackedCall.direct
#print axioms Examples.PackedCall.delivered
#print axioms Examples.PackedCall.costs
#print axioms Examples.PackedCall.run

/- Compare the actual lowerings independently of the example programs.
These witnesses live only in the probe. They add no production route. -/
namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Native LeanC.Clight.Model LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {Γ : Type u} [CContext Γ]

/-- Inspect the signed subset using only existing IntegerTerm constructors. -/
private def asInteger : I32 Γ → IntegerTerm Γ (.fixed .s32)
  | .temp r => .temp r
  | .literal z fits => .literal .s32 z ((integer_literal_range .s32 z).mp fits)
  | .neg a => .unary .opposite .s32 rfl (asInteger a)
  | .add a b => .ring .sumOp .s32 rfl (asInteger a) (asInteger b)
  | .sub a b => .ring .differenceOp .s32 rfl (asInteger a) (asInteger b)
  | .mul a b => .ring .productOp .s32 rfl (asInteger a) (asInteger b)
  | .div a b => .division .quotient .s32 rfl (asInteger a) (asInteger b)
  | .rem a b => .division .remainder .s32 rfl (asInteger a) (asInteger b)

private theorem asInteger_expr (t : I32 Γ) : (asInteger t).expr = t.toExpr := by
  induction t with
  | temp | literal => rfl
  | neg a ih => exact congrArg (CExpr.unop CNegOp.neg) ih
  | add a b ia ib => exact congr (congrArg (CExpr.binop (In := CInt32Type) CAddOp.add) ia) ib
  | sub a b ia ib => exact congr (congrArg (CExpr.binop (In := CInt32Type) CSubOp.sub) ia) ib
  | mul a b ia ib => exact congr (congrArg (CExpr.binop (In := CInt32Type) CMulOp.mul) ia) ib
  | div a b ia ib => exact congr (congrArg (CExpr.binop (In := CInt32Type) CDivOp.div) ia) ib
  | rem a b ia ib => exact congr (congrArg (CExpr.binop (In := CInt32Type) CModOp.mod) ia) ib

private theorem check_s32 {x z : Int} (h : checkedI32 x = some z) :
    x = z ∧ InRange .s32 x := by
  unfold checkedI32 at h
  split at h
  · exact ⟨Option.some.inj h,(integer_literal_range .s32 x).mp (by assumption)⟩
  · contradiction

private theorem safe_s32 {x y q : Int} (nz : y ≠ 0)
    (ok : checkedI32 (x.tdiv y) = some q) : DivisionSafe .s32 x y := by
  refine ⟨nz,?_⟩
  rintro rfl rfl
  exact (by decide : ¬ InRange .s32 ((lowerBound .s32).tdiv (-1))) (check_s32 ok).2

private theorem ring_s32 (op : RingOp) {x y z : Int}
    (hx : InRange .s32 x) (hy : InRange .s32 y)
    (ok : checkedI32 (ringValue op x y) = some z) : ringAt op .s32 x y = some z := by
  rw [ringAt,convert_preserves hx,convert_preserves hy]
  exact checkInt_some.mpr (check_s32 ok)

private theorem asInteger_eval (t : I32 Γ) (env : I32Bindings Γ) {z : Int}
    (run : evalI32In? env t.toExpr = some z) :
    (asInteger t).Evaluates (Native.Control.signedBindings env) z := by
  induction t generalizing z with
  | temp ref =>
    change env.lookup ref.toNat = some z at run
    refine .temp (d := .fixed .s32) (z := z) ref ?_
      ((integer_literal_range .s32 z).mp (env.valid _ _ run).2)
    simp [Native.Control.signedBindings,run,IntegerDecl.kind]
  | literal v fits =>
    obtain ⟨rfl,_⟩ := check_s32 (x := v) run
    exact .literal _ _ _
  | neg a ih =>
    change (evalI32In? env a.toExpr).bind (fun x => checkedI32 (-x)) = some z at run
    obtain ⟨x,hx,ok⟩ := Option.bind_eq_some_iff.mp run
    exact .unary .opposite rfl (ih hx) (checkInt_some.mpr (check_s32 ok))
  | add l r hl hr | sub l r hl hr | mul l r hl hr | div l r hl hr | rem l r hl hr =>
    simp only [I32.toExpr, evalI32In?, binaryOperation, IsCBinOp.operation, Bind.bind, Option.bind_eq_some_iff] at run
    obtain ⟨x,hx,y,hy,ok⟩ := run
    have a := hl hx
    have b := hr hy
    first
    | exact .ring .sumOp rfl a b (ring_s32 .sumOp a.range b.range ok)
    | exact .ring .differenceOp rfl a b (ring_s32 .differenceOp a.range b.range ok)
    | exact .ring .productOp rfl a b (ring_s32 .productOp a.range b.range ok)
    | change (if y = 0 then none else checkedI32 (x.tdiv y)) = some z at ok
      split at ok
      · contradiction
      · rename_i nz
        obtain ⟨rfl,_⟩ := check_s32 ok
        exact .division .quotient rfl a b (safe_s32 nz ok)
    | change (if y = 0 then none else (checkedI32 (x.tdiv y)).bind (fun _ => checkedI32 (x.tmod y))) = some z at ok
      split at ok
      · contradiction
      · rename_i nz
        obtain ⟨_,hq,hm⟩ := Option.bind_eq_some_iff.mp ok
        obtain ⟨rfl,_⟩ := check_s32 hm
        exact .division .remainder rfl a b (safe_s32 nz hq)

private theorem asInteger_tree (t : I32 Γ) : (asInteger t).tree = t.tree.toInteger := by
  induction t <;> simp_all only [asInteger, IntegerTerm.tree, IntegerDecl.kind, I32.tree, Tree.toInteger]

/-- Every admitted signed-I32 construction has a checked integer witness
for the same input family, CExpr, resource requirement and Clight AST. -/
theorem signed_construction_in_integer {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {source : CExpr (ScopedDraft scope) CInt32Type}
    {bindings : I → I32Bindings (ScopedDraft scope)} {result : I → Int}
    (h : source.DefinedI32 ctx bindings result) :
    ∃ a : CheckedInteger (ScopedDraft scope) (fun i => Control.signedBindings (bindings i)) (.fixed .s32) result,
      a.term.expr = source ∧ ∃ ready : a.scalar.Prepared ctx,
      (certifyInteger a ready).val = h.lower := by
  obtain ⟨t,rfl⟩ := h.admitted
  refine ⟨⟨asInteger t,fun i => asInteger_eval t (bindings i) (h.value i).agrees⟩,
    asInteger_expr t,⟨?_,h.domain⟩,?_⟩
  · change CExpr.ResourceProof ctx (asInteger t).expr; rw [asInteger_expr t]; exact h.resources
  · change lowerInteger (asInteger t).tree = Native.lower (I32.reify t.toExpr h.admitted)
    rw [I32.reify_exact, asInteger_tree]
    rfl

#print axioms signed_construction_in_integer

/-- The general compiler now receives this precise tree, including the
implicit byte promotion in the small arithmetic language. -/
theorem scalar_lowering_in_integer (t : Tree) :
    integerKind t.toInteger =
        (match resultKind t with | .signedInt => IntKind.s32 | .unsignedByte => .u8) ∧
    lowerInteger t.toInteger = lower t :=
  ⟨t.toInteger_kind,rfl⟩

#print axioms LeanC.Native.lower_correct
#print axioms scalar_lowering_in_integer

open LeanC.Native.Resource
open CompCert4Lean.Common.AST (ident)

/-- Specialize the caller side of certifyCallIn to an empty argument list.
Compare the exact source term, budgets, statement, entry and result of
certifyNullaryIn. Each route still requires a linked callee with a return proof. -/
theorem empty_call_contract {scope : List Type} {I : Type u}
    (ctx : ScopedDraft scope) (rules : Rules ctx.rs) (size : I → Nat)
    (id dst : ident) (k : IntKind) (f : CFunc)
    (callee : CVarRef (ScopedDraft scope) (CFunctionType .nil false (CIntType k.size k.signed)))
    (agrees : f.signature = CFunctionType .nil false (CIntType k.size k.signed))
    (fd : fundef) (base : RStore [StepCost, Storage]) (extra : RStore ctx.rs)
    (pre : Arguments.Requires I) (post : Arguments.Ensures I) :
    let args : Arguments ctx rules size .nil := .nil
    let d := ScalarDecl.integer (.fixed k)
    let ret := IntKind.ofCType k.size k.signed
    args.source (d := d) f callee agrees = nullarySource scope f callee agrees ∧
    args.origins ∧ args.context extra = invocationContext ctx rules extra ∧
    args.bounds (invocationCost standard oneStepCosts base) = invocationCost standard oneStepCosts base ∧
    args.wrap (callCode (some dst) id args.types (scalarExprType d) args.registers) =
      callCode (some dst) id [] (intType ret) [] ∧
    (∀ i xi g e le m, (Resolves g e id fd args.types (scalarExprType d) ∧
        args.Ready i xi g e le m ∧
        ∀ tr mid after vs, args.Eval i le m tr mid after vs → pre i xi g vs after) ↔
        Resolves g e id fd [] (intType ret) ∧ pre i xi g [] m) ∧
    args.Result d dst post = returned ret dst (fun i => post i []) := by
  dsimp only
  rw [Control.ofCType_size]
  refine ⟨?_,True.intro,rfl,rfl,rfl,?_,?_⟩
  · unfold Arguments.source nullarySource
    congr 1
    funext i
    exact Fin.elim0 i
  · intro i xi g e le m
    constructor
    · exact fun ⟨linked,_,h⟩ => ⟨linked,h _ _ _ _ ⟨rfl,rfl,rfl,rfl⟩⟩
    · rintro ⟨linked,h⟩
      refine ⟨linked,True.intro,?_⟩
      rintro _ _ _ _ ⟨rfl,rfl,rfl,rfl⟩
      exact h
  · funext i le m tr last after
    apply propext
    constructor
    · rintro ⟨first,mid,m',vs,rest,x,⟨rfl,rfl,rfl,rfl⟩,range,out,rfl,rfl⟩
      exact ⟨x,range,out,rfl⟩
    · rintro ⟨x,range,out,rfl⟩
      exact ⟨_,_,_,_,tr,x,⟨rfl,rfl,rfl,rfl⟩,range,out,rfl,rfl⟩

/-- The high-level addition constructors need not give the same expression.
The general constructor inserts conversions before emitting Clight. -/
theorem byte_add_routes :
    let small : CheckedScalar DraftCtx (fun (_ : Unit) _ => none) .signedInt (fun _ => 3) :=
      (CheckedScalar.byteLit 1).add (CheckedScalar.byteLit 2)
    let a : CheckedInteger DraftCtx (fun (_ : Unit) _ => none) (.fixed .u8) (fun _ => 1) :=
      .literal .u8 1
    let b : CheckedInteger DraftCtx (fun (_ : Unit) _ => none) (.fixed .u8) (fun _ => 2) :=
      .literal .u8 2
    let wide : CheckedInteger DraftCtx (fun (_ : Unit) _ => none) (.fixed .s32) (fun _ => 3) :=
      CheckedInteger.ring .sumOp a b
    (certifyScalar (ctx := CExpr.constantLimits []) small sourceResources).val ≠ (certifyInteger wide wide.scalar.prepareConstant).val ∧
      ∀ n, exprTimeFn small.expr n = 1 ∧ exprTimeFn wide.term.expr n = 3 := by
  dsimp only
  refine ⟨?_,fun _ => ⟨rfl,rfl⟩⟩
  intro same
  cases same

#print axioms empty_call_contract
#print axioms byte_add_routes

open LeanC.Clight.FloatModel LeanC.Clight.ScalarModel

/-- On the same scalar operands, the incremental builders and the recursive
compiler agree on the Clight nodes, including both mixed-precision casts. -/
theorem float_builder_code {I : Type v} {env : I → IntegerBindings}
    {src dst : BinaryFloatFormat} {f g : I → FloatObservation}
    (a : CheckedScalarExpr Γ env (.floating src) f)
    (b : CheckedScalarExpr Γ env (.floating dst) g) (op : CmpOp) :
    let x := FloatCode.ofScalar a
    let y := FloatCode.ofScalar b
    x.neg.code = lowerScalarExpr a.floatNeg.term ∧
    x.logicalNot.code = lowerScalarExpr a.floatNot.term ∧
    (x.cast dst).code = lowerScalarExpr (a.floatCast dst).term ∧
    (FloatCode.compareMixed op x y).code = lowerScalarExpr (a.floatCompare op b).term :=
  ⟨rfl,rfl,rfl,rfl⟩

#print axioms float_builder_code

/-- Casting before or after embedding a checked integer gives the same
source expression, admission decision and Clight node in all three paths. -/
theorem integer_conversion_routes {scope : List Type} {I : Type v} {env : I → IntegerBindings}
    {k : IntegerDecl} {f : I → Int}
    (a : CheckedInteger (ScopedDraft scope) env k f) (dst : IntKind) (fmt : BinaryFloatFormat)
    (ctx : ScopedDraft scope) :
    let x := ScalarIntegerCode.ofInteger a
    let i := a.scalar.intCast dst
    let y := a.scalar.toFloat fmt
    (a.cast dst).term.expr = i.term.expr ∧
    (a.toFloat fmt).term.expr = y.term.expr ∧
    ((a.cast dst).scalar.Prepared ctx ↔ i.Prepared ctx) ∧
    ((a.toFloat fmt).scalar.Prepared ctx ↔ y.Prepared ctx) ∧
    (x.cast dst).code = lowerInteger (a.cast dst).term.tree ∧
    (x.cast dst).code = lowerScalarExpr i.term ∧
    (x.toFloat fmt).code = lowerFloat (a.toFloat fmt).term ∧
    (x.toFloat fmt).code = lowerScalarExpr y.term := by
  cases k <;> exact ⟨rfl,rfl,
    ⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.resources,h.domain⟩⟩,
    ⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.resources,h.domain⟩⟩,rfl,rfl,rfl,rfl⟩

/-- The two checked rules for a floating-to-integer conversion use different
premises. When both apply, all paths construct the same cast. -/
theorem float_conversion_routes {scope : List Type} {I : Type v} {env : I → IntegerBindings}
    {fmt : BinaryFloatFormat} {f : I → FloatObservation}
    (a : CheckedScalarExpr (ScopedDraft scope) env (.floating fmt) f) (k : IntKind) (result : I → Int)
    (truncated : ∀ i, truncateFloat fmt (f i) = some (result i))
    (fits : ∀ i, InRange k (result i)) (ctx : ScopedDraft scope) :
    let x := FloatCode.ofScalar a
    let ok : ∀ i, (floatToInt fmt k (f i)).isSome :=
      fun i => Option.isSome_of_eq_some (floatToInt_exact (truncated i) (fits i))
    let exactCast := a.toIntegerExact k result truncated fits
    let cast := a.toInteger k ok
    exactCast.term = cast.term ∧
    (exactCast.Prepared ctx ↔ cast.Prepared ctx) ∧
    (∀ i, (floatToInt fmt k (f i)).get (ok i) = result i) ∧
    (x.toIntegerExact k result truncated fits).code = lowerScalarExpr exactCast.term ∧
    (x.toInteger k ok).code = lowerScalarExpr exactCast.term :=
  ⟨rfl,⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.resources,h.domain⟩⟩,
    fun i => Option.get_of_eq_some _ (floatToInt_exact (truncated i) (fits i)),
    rfl,rfl⟩

/-- This comparison covers arbitrary certified operand code. No assumption
about which compiler produced either operand is required. -/
theorem same_format_routes {I : Type v} {env : I → IntegerBindings}
    {fmt : BinaryFloatFormat} {f g : I → FloatObservation}
    {a : CheckedScalarExpr Γ env (.floating fmt) f}
    {b : CheckedScalarExpr Γ env (.floating fmt) g}
    (x : FloatCode a) (y : FloatCode b) (op : CmpOp) :
    x.castSame = x.cast fmt ∧ FloatCode.compare op x y = FloatCode.compareMixed op x y :=
  ⟨rfl,rfl⟩

/-- The converse fails. Binary32 300.75 narrows to U8 44 after the
register conversion. No U8 can equal the truncated integer 300. -/
theorem narrowing_is_not_exact :
    let x := FloatObservation.bitPattern 0x43966000
    floatToInt .binary32 .u8 x = some 44 ∧
      ¬ ∃ z, truncateFloat .binary32 x = some z ∧ InRange .u8 z := by
  refine ⟨rfl,?_⟩
  rintro ⟨z,h,fit⟩
  change some (300 : Int) = some z at h
  cases h
  exact (by decide : ¬ InRange .u8 300) fit

#print axioms narrowing_is_not_exact
#print axioms integer_conversion_routes
#print axioms float_conversion_routes
#print axioms same_format_routes

end LeanCPortCheck

#print axioms LeanC.CExpr.DefinedI32.control
#print axioms LeanC.CExpr.DefinedI32.assign_exact
#print axioms LeanC.Native.i32_certifiable_iff
#print axioms LeanC.Native.I32Correct.same_code
#print axioms LeanC.Clight.ScalarEval.inScope
#print axioms LeanC.Native.ScalarCorrect.implements
#print axioms Examples.ClightAllocation.count_resources
#print axioms Examples.ClightAllocation.byte_resources
#print axioms Examples.NativeControl.unguarded_rejected
#print axioms Examples.NativeControl.unguarded_no_code
#print axioms Examples.NativeControl.divisionReady
#print axioms Examples.NativeControl.guardedDelivery
#print axioms LeanC.Native.scalar_certifiable_iff
#print axioms LeanC.Native.ScalarCorrect.assign
#print axioms LeanC.Native.ScalarCorrect.covered
#print axioms Examples.ClightAllocation.byte_delivered

#print axioms LeanC.Native.integer_lowering
#print axioms LeanC.Native.scalar_expr_lowering
#print axioms LeanC.Native.certified_literal_bits
#print axioms LeanC.Clight.CheckedInteger.inScope
#print axioms Examples.NativeScalar.mixed_cost
#print axioms Examples.NativeScalar.mixed_rejected
#print axioms Examples.NativeScalar.mixedDelivery
#print axioms Examples.NativeScalar.mixed_delivered

#print axioms LeanC.Native.Control.Prepared.correct
#print axioms Examples.NativeControl.Wide.wideDivisionReady
#print axioms Examples.NativeControl.Wide.promotedReady

#print axioms LeanC.CFunc.Body.admitted
#print axioms LeanC.CFunc.Body.deliver
#print axioms LeanC.ProgramMeetsSpec.definition
#print axioms LeanC.measured_no_program
#print axioms LeanC.ProgramMeetsSpec.body_lowering

#print axioms Examples.NativeControl.guarded_executable
#print axioms Examples.NativeControl.guarded_stored
#print axioms Examples.NativeScalar.guarded_stored
#print axioms Examples.BodyAdmission.no_zero_divisor
#print axioms Examples.BodyAdmission.bad_rejected
#print axioms Examples.BodyAdmission.cost_only
#print axioms Examples.BodyAdmission.no_program
#print axioms Examples.BodyAdmission.program
#print axioms Examples.BodyAdmission.delivered
#print axioms Examples.BodyAdmission.skipped_exact

#print axioms LeanC.ProgramCallsResolve.call_binding
#print axioms LeanC.ProgramCallsResolve.same_slot

#print axioms LeanC.Native.IntegerCall.lookup_at
#print axioms LeanC.Native.IntegerCall.argument
#print axioms LeanC.Native.IntegerCall.defined
#print axioms LeanC.Native.IntegerCall.costs
#print axioms LeanC.Native.IntegerCall.usage_exact
#print axioms LeanC.Native.IntegerCall.Prepared.implementation_exact
#print axioms LeanC.Native.IntegerCall.formal_types
#print axioms LeanC.Native.IntegerCall.local_types
#print axioms LeanC.Native.IntegerCall.local_bytes
#print axioms LeanC.Native.IntegerCall.functionFor
#print axioms LeanC.Native.IntegerCall.signature
#print axioms LeanC.Native.IntegerCall.callFor
#print axioms Examples.IntegerSum.contract
#print axioms Examples.IntegerSum.source_cost
#print axioms Examples.IntegerSum.admitted
#print axioms Examples.NativeArguments.admitted
#print axioms LeanC.Native.IntegerCall.definition_correct

#print axioms Examples.IntegerSum.Admitted.sample
#print axioms Examples.IntegerSum.binary_fits_iff
#print axioms Examples.IntegerSum.BinaryAdmitted.inner
#print axioms Examples.IntegerSum.binaryAdmitted
#print axioms Examples.NativeArguments.invocation_source
#print axioms Examples.NativeBinary.right_source
#print axioms Examples.NativeBinary.operands_ready
#print axioms Examples.NativeBinary.same_code
#print axioms Examples.NativeBinary.charges_preserved

#print axioms LeanC.Native.Resource.Argument.ready_one
#print axioms LeanC.Native.Resource.Argument.eval_one
#print axioms LeanC.Native.Resource.Arguments.thenUse
#print axioms LeanC.Native.Resource.Returns.afterStatement
#print axioms LeanC.Native.Static.Initialized.store
#print axioms LeanC.Native.Static.Initialized.fill
#print axioms LeanC.Native.Static.index_current
#print axioms LeanC.Native.Static.computed_current
#print axioms LeanC.Native.Static.Copy.prepare
#print axioms LeanC.Native.Static.Copy.costs
#print axioms LeanC.Native.Static.Copy.returns
#print axioms LeanC.Native.Static.Copy.Prepared.invoke
#print axioms LeanC.Native.Static.Copy.Prepared.assign
#print axioms LeanC.Native.Static.Copy.Prepared.ready
#print axioms LeanC.Native.Static.Copy.initialized
#print axioms LeanC.Native.Static.Copy.Prepared.covered
#print axioms LeanC.Native.Static.Copy.Prepared.implements
#print axioms Examples.CopyIndex.changed
#print axioms Examples.CopyIndex.ready
#print axioms Examples.CopyIndex.fits_iff
#print axioms Examples.CopyIndex.invalid
#print axioms Examples.CopyIndex.delivered
#print axioms Examples.CopyIndex.from_initializer

#print axioms LeanC.CAssign.fits
#print axioms LeanC.CReturn.bounds
#print axioms LeanC.Native.Static.initial_valid
#print axioms LeanC.Native.Static.preserves
#print axioms LeanC.Native.Static.result_range
#print axioms LeanC.Native.Static.prepareBody
#print axioms LeanC.Native.Static.Copy.charges
#print axioms LeanC.Native.Static.Copy.body_costs
#print axioms LeanC.Native.Static.Copy.prepareConstant
#print axioms LeanC.Native.Static.Copy.fits_iff
#print axioms LeanC.Native.Static.Copy.contents_after
#print axioms LeanC.Native.Static.Copy.steps_eq
#print axioms LeanC.Native.Static.Copy.body_standard
#print axioms LeanC.Native.Static.Copy.Prepared.bounds
#print axioms LeanC.Native.Static.Copy.covers
#print axioms LeanC.Native.Static.Copy.correct
#print axioms LeanC.CFunc.Body.lowering
#print axioms LeanC.ProgramMeetsSpec.deliverSteps
#print axioms Examples.CopyIndex.twice_ready
#print axioms Examples.CopyIndex.changed_twice
#print axioms Examples.CopyIndex.body_rejected
#print axioms Examples.CopyIndex.read_rejected
#print axioms Examples.CopyIndex.registered
#print axioms Examples.CopyIndex.registry_rejected
#print axioms Examples.CopyIndex.twiceDelivered
#print axioms Examples.CopyIndex.imageProof
#print axioms Examples.CopyIndex.program_correct

#print axioms LeanC.Native.ScalarRunIn.neg
#print axioms LeanC.Native.ScalarRunIn.logicalNot
#print axioms LeanC.Native.ScalarRunIn.compare
#print axioms LeanC.Native.ScalarRunIn.castFloat
#print axioms LeanC.Native.ScalarRunIn.toInteger
#print axioms LeanC.Native.ScalarRunIn.toFloat
#print axioms LeanC.Native.ScalarRunIn.castInt
#print axioms LeanC.Native.ScalarRunIn.integer
#print axioms LeanC.Native.float_exact_with
#print axioms LeanC.Native.lowerScalarExprWith_type
#print axioms LeanC.Native.scalar_expr_exact_with
#print axioms LeanC.Native.ScalarRunIn.observed
#print axioms LeanC.Native.scalar_expr_at
#print axioms LeanC.Native.scalar_domain_exact_with
#print axioms LeanC.CExpr.ResourceProof.return_iff
#print axioms LeanC.Native.IntegerCall.scalar_admitted
#print axioms LeanC.Native.IntegerCall.prepareScalarConstant
#print axioms LeanC.Native.IntegerCall.scalar_fits_iff
#print axioms LeanC.Native.IntegerCall.scalar_costs
#print axioms LeanC.Native.IntegerCall.scalarCall
#print axioms LeanC.Native.IntegerCall.unary_terms
#print axioms LeanC.Native.IntegerCall.unary_eval
#print axioms LeanC.Native.IntegerCall.deliverScalar
#print axioms LeanC.Native.IntegerCall.scalar_delivery_iff
#print axioms LeanC.Native.IntegerCall.assignScalar
#print axioms LeanC.Native.IntegerCall.scalar_entry
#print axioms LeanC.Native.IntegerCall.scalar_covered
#print axioms LeanC.Native.IntegerCall.scalar_implements
#print axioms Examples.NativeScalar.return_fits
#print axioms Examples.NativeScalar.return_ready
#print axioms Examples.NativeScalar.too_small
#print axioms Examples.NativeScalar.call_fits
#print axioms Examples.NativeScalar.call_ready
#print axioms Examples.NativeScalar.actual_ready
#print axioms Examples.NativeScalar.mixedFunction
#print axioms Examples.NativeScalar.mixed_return
#print axioms Examples.NativeScalar.mixedCall
#print axioms Examples.NativeScalar.mixed_call
#print axioms Examples.IntegerSum.activation_fits
#print axioms LeanC.CExpr.ResourceProof.constantReturn
#print axioms Examples.NativeScalar.body_fits_iff
#print axioms Examples.NativeScalar.guardBody

namespace LeanCPortCheck
open LeanC LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory (mem)

/-- Same source charges, ordered statements and target bounds for any
certified pair, even when an operand is a call. Entry conditions and
postconditions of the two interfaces are separate obligations. -/
theorem wide_sum_routes {scope : List Type} {I : Type u}
    {l r : CExpr (ScopedDraft scope) CInt32Type}
    {lProof rProof : CExpr (ScopedDraft scope) CInt32Type → statement → Prop}
    {size : I → Nat} {lp rp : Entry I} {lq rq : I → temp_env → mem → Post}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} {lc rc : RStore ctx.rs}
    (left right dst : ident)
    (a : Certified (estimates ctx lc) extras l lProof size lp lq)
    (b : Certified (estimates ctx rc) extras r rProof size rp rq)
    (lhs : Delivers lq left .s32) (rhs : Delivers rq right .s32)
    (permit : CExpr.ResourceProof ctx (WideSum.source l r))
    (tick : ∀ i, Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (kept : ∀ i le m tr last after x, rq i le m tr last after →
      HoldsInt le left .s32 x → HoldsInt last left .s32 x) :
    let x := Argument.integer (ctx := ctx) (extra := lc) .s64 left a lhs
    let y := Argument.integer (ctx := ctx) (extra := rc) .s64 right b rhs
    let sum := certifyWideSumIn ctx permit extras (lc := lc) (rc := rc) left right dst tick a b lhs rhs kept
    let general := certifyBinaryIn WideSum.add x y permit dst tick
    let wide := fun slot => expr.Ecast (.Etempvar slot (intType .s32)) (intType .s64)
    WideSum.source l r = (.binop CAddOp.add (.cast l (.integer .I64 true))
      (.cast r (.integer .I64 true)) : CExpr (ScopedDraft scope) CInt64Type) ∧
    sum.code = general.code ∧
    sum.code = .Ssequence a.code (.Ssequence b.code
      (.Sset dst (.Ebinop .Oadd (wide left) (wide right) (intType .s64)))) ∧
    sum.bounds = general.bounds ∧
    sum.bounds = binaryCost standard oneStepCosts a.bounds b.bounds oneStepCosts ∧
    WideSum.context ctx extras lc rc = BinaryInteger.context x y :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

#print axioms wide_sum_routes
end LeanCPortCheck

#print axioms LeanC.Native.IntegerCall.paired
#print axioms LeanC.Native.Static.Copy.admitConstant
#print axioms LeanC.Native.Static.Copy.actualValues
#print axioms LeanC.Native.Static.Copy.afterCalls
#print axioms LeanC.Native.Static.Copy.actualCosts
#print axioms LeanC.Native.Static.Copy.application_costs
#print axioms LeanC.Native.Static.Copy.applyConstant
#print axioms LeanC.Native.Static.Copy.applied_iff
#print axioms LeanC.Native.Static.Copy.invokeAt
#print axioms LeanC.Native.Static.Copy.argument_terms
#print axioms LeanC.Native.Static.Copy.argument_types
#print axioms LeanC.Native.Static.Copy.writesFor.initialized
#print axioms LeanC.Native.Static.Copy.argument_results
#print axioms LeanC.Native.Static.Copy.argument_entry
#print axioms LeanC.Native.Static.Copy.argument_bounds
#print axioms LeanC.Native.Static.Copy.Applied.names
#print axioms LeanC.Native.Static.Copy.Applied.assign
#print axioms LeanC.Native.Static.Copy.Applied.entry
#print axioms LeanC.Native.Static.Copy.Applied.initialized
#print axioms LeanC.Native.Static.Copy.Applied.covered
#print axioms LeanC.Native.Static.Copy.Applied.bounds
#print axioms LeanC.Native.Static.Copy.Applied.implements
#print axioms Examples.CopyIndex.ordered
#print axioms Examples.CopyIndex.constant
#print axioms Examples.CopyIndex.limits
#print axioms Examples.CopyIndex.allowed
#print axioms Examples.CopyIndex.sumDelivered
#print axioms Examples.CopyIndex.sum_from_initializer

#print axioms LeanC.ScopedDraft.limiting
#print axioms LeanC.ScopedDraft.standardAdmits_iff
#print axioms LeanC.CExpr.localCharge
#print axioms LeanC.CExpr.operationCharges
#print axioms LeanC.CExpr.ResourceProof.ofAdmission
#print axioms LeanC.CExpr.ResourceProof.additional
#print axioms LeanC.CExpr.paths_fits
#print axioms LeanC.CExpr.operationPaths_fits
#print axioms LeanC.CExpr.ResourceProof.limiting_iff
#print axioms LeanC.CExpr.ResourceProof.paths
#print axioms LeanC.CExpr.ResourceProof.return_paths
#print axioms LeanC.CExpr.SequenceProof.paths
#print axioms LeanC.CFunc.sourceCharges
#print axioms LeanC.CFunc.price
#print axioms LeanC.CFunc.price_exact
#print axioms LeanC.CFunc.Accounted
#print axioms LeanC.CFunc.accounted_iff
#print axioms LeanC.Native.Resource.Certified.denied
#print axioms Examples.NativeArguments.five_denied
#print axioms Examples.IntegerSum.accounted
#print axioms Examples.IntegerSum.stacked_iff
#print axioms Examples.IntegerSum.stacked
#print axioms Examples.IntegerSum.repeated
#print axioms Examples.IntegerSum.return_required
#print axioms Examples.CopyIndex.counted_iff
#print axioms Examples.CopyIndex.underpriced
#print axioms Examples.CopyIndex.counted
#print axioms Examples.CopyIndex.counted_same_code

/- Guarded source construction, exact paths and nonempty delivery. -/
#print axioms LeanC.Clight.CheckedInteger.atInputs
#print axioms LeanC.Clight.CheckedInteger.dividePromoted
#print axioms LeanC.Clight.CheckedI32.atInputs
#print axioms LeanC.Native.Control.eval_iff
#print axioms LeanC.Native.Control.EvalIn.unique
#print axioms LeanC.Native.Control.EvalIn.takes_iff
#print axioms LeanC.Native.Control.EvalIn.choice
#print axioms LeanC.Native.Control.EvalIn.exactPath
#print axioms LeanC.Native.Control.Computes.control
#print axioms LeanC.Native.Control.Computes.signed
#print axioms LeanC.Native.Control.Computes.integer
#print axioms LeanC.Native.Control.Computes.scalar
#print axioms LeanC.Native.Control.Computes.atInputs
#print axioms LeanC.Native.Control.Computes.cast
#print axioms LeanC.Native.Control.Computes.result
#print axioms LeanC.Native.Control.Computes.prepare
#print axioms LeanC.Native.Control.Computes.prepareConstant
#print axioms LeanC.Native.Control.Computes.tern
#print axioms LeanC.Native.Control.Computes.select
#print axioms LeanC.Native.Control.Computes.land
#print axioms LeanC.Native.Control.Computes.lor
#print axioms LeanC.Native.Control.Computes.logicalAnd
#print axioms LeanC.Native.Control.Computes.logicalOr
#print axioms LeanC.CExpr.Usage.seq_exact
#print axioms LeanC.CExpr.ScalarCost.exact
#print axioms LeanC.FloatControl.eval_iff
#print axioms LeanC.FloatControl.Evaluates.unique
#print axioms LeanC.FloatControl.Evaluates.exactPath
#print axioms LeanC.FloatControl.Computes.control
#print axioms LeanC.FloatControl.Computes.scalar
#print axioms LeanC.FloatControl.Computes.atInputs
#print axioms LeanC.FloatControl.Computes.result
#print axioms LeanC.FloatControl.Computes.prepare
#print axioms LeanC.FloatControl.Computes.prepareConstant
#print axioms LeanC.FloatControl.Computes.tern
#print axioms LeanC.FloatControl.Computes.ifFloat
#print axioms LeanC.Native.control_coverage
#print axioms LeanC.Native.float_control_coverage
#print axioms LeanC.Native.Resource.Certified.Delivered.inputs
#print axioms LeanC.Native.Resource.Certified.Delivered.resources
#print axioms LeanC.Native.Resource.Certified.Delivered.matchesEntry
#print axioms LeanC.Native.Resource.Certified.Delivered.execute
#print axioms LeanC.Native.Resource.Certified.Delivered.covered
#print axioms LeanC.Native.Resource.Certified.delivery_iff
#print axioms LeanC.Native.Resource.Certified.no_empty_delivery
#print axioms Examples.NativeControl.Wide.unreachable
#print axioms Examples.NativeControl.Wide.dead_denied
#print axioms Examples.NativeControl.Wide.skippedReady
#print axioms Examples.NativeControl.Wide.wrong_guard_denied
#print axioms Examples.NativeControl.Wide.skippedCode
#print axioms Examples.NativeControl.Wide.no_dead_export
#print axioms Examples.NativeControl.Wide.skipped_exact

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Flocq.IEEE754.Binary
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Repeating an arm repeats its syntax. In any matching state a defined
integer test transfers control to just one copy of the consumer. -/
theorem repeated_pointer_use {Γ : Type u} [CContext Γ] {kind : IntKind} {d : ScalarDecl}
    {src : CExpr Γ (CPointerType d.type)} (p : Heap.Pointer d src) (use : expr → statement)
    {b : IntegerBindings} {x : Int} {t : IntegerTerm Γ (.fixed kind)}
    (test : t.Evaluates b x) {le : temp_env} (init : IntegerMatches b le)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) (m : mem) :
    let code := (Heap.Pointer.tern (.integer t) p p).emit use
    code = .Sifthenelse (lowerInteger t.tree) (p.emit use) (p.emit use) ∧
      Silent xi ge 1 (.State fn code k e le m) (.State fn (p.emit use) k e le m) := by
  refine ⟨rfl,?_⟩
  have step := branch_steps (.integer test) init (p.emit use) (p.emit use) xi ge fn k e m
  rw [ite_self] at step
  exact step
end LeanCPortCheck

#print axioms LeanC.Native.Control.EvalIn.exactYes
#print axioms LeanC.Native.Control.EvalIn.exactNo
#print axioms LeanC.Native.Heap.Pointer.atRoot
#print axioms LeanC.Native.Heap.Pointer.atRoot_all
#print axioms LeanC.Native.Heap.Pointer.atRoot_map₂
#print axioms LeanC.Native.Heap.Pointer.EvalIn.root
#print axioms LeanC.Native.Heap.Pointer.EvalIn.root_inScope
#print axioms LeanC.Native.Heap.Pointer.EvalIn.unique
#print axioms LeanC.Native.Heap.Pointer.pathCost_subset
#print axioms LeanC.Native.Heap.Pointer.EvalIn.exactPath
#print axioms LeanC.Native.Heap.Pointer.EvalIn.path_bounds
#print axioms LeanC.Native.Heap.Pointer.Computes.var
#print axioms LeanC.Native.Heap.Pointer.Computes.add
#print axioms LeanC.Native.Heap.Pointer.Computes.tern
#print axioms LeanC.Native.Heap.Pointer.Computes.pointer
#print axioms LeanC.Native.Heap.Pointer.Computes.define
#print axioms LeanC.Native.Heap.Pointer.eval_choice
#print axioms LeanC.Native.Heap.Pointer.choice_costs
#print axioms LeanC.Native.Heap.Pointer.emit_choice
#print axioms LeanC.Native.Heap.Pointer.coverage
#print axioms Examples.NativeOffset.choiceComputes
#print axioms Examples.NativeOffset.chosenSlot
#print axioms Examples.NativeOffset.choiceReady
#print axioms Examples.NativeOffset.choice_refused
#print axioms Examples.NativeOffset.reversed_undefined
#print axioms Examples.NativeOffset.TwoSlots.root
#print axioms Examples.NativeOffset.TwoSlots.ready
#print axioms Examples.NativeOffset.choiceElement
#print axioms Examples.NativeOffset.choice_same_read
#print axioms Examples.NativeOffset.differentSlots
#print axioms Examples.NativeOffset.differentSlots_code
#print axioms LeanCPortCheck.repeated_pointer_use

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Flocq.IEEE754.Binary
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.AST (ident)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
variable {scope : List Type} {ctx : ScopedDraft scope} {d : ScalarDecl}

/-- A plain read has no integer operands. The direct interface hides
the mapping to target blocks that the general interface exposes. -/
theorem direct_pointer_read (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (r : CVarRef (ScopedDraft scope) (CPointerType d.type))
    (resources : CExpr.ResourceProof ctx (.deref (.var r))) (dst : ident)
    (fresh : tempId r.toNat ≠ dst) :
    (certifyHeapReadIn ctx extras r resources dst fresh).code =
      (Heap.Pointer.var r).readCode dst ∧
    ∀ (a : Heap.Input d) (le : temp_env) (m : mem), Heap.Matches r a le m ↔
      ∃ ids, Heap.Pointer.Ready (.var r) (fun _ => none) ids a.ref a.index.toNat le m ∧
        Heap.Agrees a.heap a.contents ids m := by
  refine ⟨rfl,fun a le m => ?_⟩
  constructor
  · rintro ⟨ids,world,agree,base⟩
    exact ⟨ids,⟨world,(by intro i k x bad; cases bad),base⟩,agree⟩
  · rintro ⟨ids,ready,agree⟩
    exact ⟨ids,ready.world,agree,ready.base⟩

/-- A direct store carries the same block mapping and the integer
bindings of the value being assigned. The old cell may be unknown. -/
theorem direct_pointer_store {src dst : IntegerDecl} {I : Type u}
    {bindings : I → IntegerBindings} {value : I → Int}
    (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (r : CVarRef (ScopedDraft scope) (CPointerType (ScalarDecl.integer dst).type))
    (rhs : CheckedInteger (ScopedDraft scope) bindings src value)
    (resources : CExpr.ResourceProof ctx (.deref (.var r)) (storeRhs rhs.term.expr)) :
    (certifyHeapStoreIn ctx extras r rhs resources).code =
      (Heap.Pointer.var r).storeCode (lowerInteger rhs.term.tree) ∧
    ∀ (i : I) (a : Heap.Destination (.integer dst)) (le : temp_env) (m : mem),
      IntegerMatches (bindings i) le ∧ a.ready r le m ↔
      Heap.Pointer.Ready (.var r) (bindings i) a.ids a.ref a.index.val le m ∧
        Heap.Agrees a.heap a.contents a.ids m := by
  refine ⟨rfl,fun i a le m => ?_⟩
  constructor
  · rintro ⟨ints,world,agree,base⟩
    exact ⟨⟨world,ints,base⟩,agree⟩
  · rintro ⟨ready,agree⟩
    exact ⟨ready.ints,ready.world,agree,ready.base⟩
end LeanCPortCheck

#print axioms LeanCPortCheck.direct_pointer_read
#print axioms LeanCPortCheck.direct_pointer_store

#print axioms LeanC.CExpr.resource_no_calls
#print axioms LeanC.Clight.IntegerTerm.no_calls
#print axioms LeanC.Clight.ScalarTerm.no_calls
#print axioms LeanC.Native.Parameters.norepet
#print axioms LeanC.Native.Static.Copy.afterCalls_valid
#print axioms LeanC.Native.Static.Copy.sumFor
#print axioms LeanC.Native.Static.Copy.sumFor_repeat
#print axioms LeanC.Native.Static.Copy.sourceWork
#print axioms LeanC.Native.Static.Copy.Applied.prices
#print axioms LeanC.Native.Static.Copy.Applied.producer_price
#print axioms LeanC.Native.Static.Copy.Applied.consumer_price
#print axioms LeanC.Native.Static.Copy.Applied.limiting_iff
#print axioms LeanC.Native.Static.Copy.argumentSteps
#print axioms LeanC.Native.Static.Copy.Applied.functionId_injective
#print axioms LeanC.Native.Static.Copy.Applied.slotMap
#print axioms LeanC.Native.Static.Copy.Applied.permits
#print axioms LeanC.Native.Static.Copy.Applied.functions
#print axioms LeanC.Native.Static.Copy.Applied.linked
#print axioms LeanC.Native.Static.Copy.Applied.noDuplicates
#print axioms LeanC.Native.Static.Copy.Applied.Execution
#print axioms LeanC.Native.Static.Copy.Applied.delivers
#print axioms LeanC.Native.Static.Copy.Applied.from_initializer
#print axioms Examples.CopyIndex.Mixed.narrowing
#print axioms Examples.CopyIndex.Mixed.ordered
#print axioms Examples.CopyIndex.Mixed.order_matters
#print axioms Examples.CopyIndex.Mixed.constant
#print axioms Examples.CopyIndex.Mixed.reversed
#print axioms Examples.CopyIndex.Mixed.limits
#print axioms Examples.CopyIndex.Mixed.allowed
#print axioms Examples.CopyIndex.Mixed.counted_iff
#print axioms Examples.CopyIndex.Mixed.counted
#print axioms Examples.CopyIndex.Mixed.collision_denied
#print axioms Examples.CopyIndex.Mixed.same_code
#print axioms Examples.CopyIndex.Mixed.all_tables
#print axioms Examples.CopyIndex.Mixed.from_initializer
#print axioms LeanC.Native.Static.Copy.Applied.same_code

#print axioms LeanC.Native.Resource.Certified.effects
#print axioms LeanC.Native.Resource.Certified.withLinks
#print axioms LeanC.Native.Aggregate.DeclaredPath.callsFrame
#print axioms LeanC.Native.Aggregate.FieldAccess.sameCarrier
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.range
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.updated_range
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.read
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.write
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.chunk
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.writable
#print axioms LeanC.Native.Aggregate.FieldAccess.Writable
#print axioms LeanC.Native.Aggregate.FieldAccess.Writable.after
#print axioms LeanC.Native.Aggregate.FieldAccess.Writable.loaded
#print axioms LeanC.Native.Aggregate.FieldAccess.Updated
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.updates
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.readAs
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.read
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.write
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.followingCosts
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.write_result
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.read_result
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.thenCall
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.follow
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.assignAt
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.bounds
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.effect
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.updates
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.blocks
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.beginAt
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.ready
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.finish
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.deliver
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenCall.implements
#print axioms Examples.PackedCall.Overlap.dst
#print axioms Examples.PackedCall.Overlap.src
#print axioms Examples.PackedCall.Overlap.shared
#print axioms Examples.PackedCall.Overlap.call
#print axioms Examples.PackedCall.Overlap.secondCall
#print axioms Examples.PackedCall.Overlap.store
#print axioms Examples.PackedCall.Overlap.both
#print axioms Examples.PackedCall.Overlap.reading
#print axioms Examples.PackedCall.Overlap.readReady
#print axioms Examples.PackedCall.Overlap.second
#print axioms Examples.PackedCall.Overlap.stale
#print axioms Examples.PackedCall.Overlap.limits
#print axioms Examples.PackedCall.Overlap.separate
#print axioms Examples.PackedCall.Overlap.firstStore
#print axioms Examples.PackedCall.Overlap.later
#print axioms Examples.PackedCall.Overlap.throughCall
#print axioms Examples.PackedCall.Overlap.throughCosts
#print axioms Examples.PackedCall.Overlap.required
#print axioms Examples.PackedCall.Overlap.startTwice
#print axioms Examples.PackedCall.Overlap.twice
#print axioms Examples.PackedCall.Overlap.loadAfter
#print axioms Examples.PackedCall.Overlap.writeAfter
#print axioms Examples.PackedCall.Overlap.executes
#print axioms Examples.PackedCall.Overlap.bothCalls
#print axioms Examples.PackedCall.Overlap.repeated
#print axioms Examples.PackedCall.Overlap.two_calls

#print axioms LeanC.CExpr.SequenceProof.time
#print axioms LeanC.CExpr.SequenceProof.cells
#print axioms LeanC.CExpr.SequenceProof.charges
#print axioms LeanC.CExpr.SequenceProof.admission
#print axioms LeanC.Native.IntegerCall.argumentCharges
#print axioms LeanC.Native.IntegerCall.fixedInvocation
#print axioms LeanC.Native.IntegerCall.released
#print axioms LeanC.Native.IntegerCall.invokeBounds
#print axioms LeanC.Native.IntegerCall.ReadResult
#print axioms LeanC.Native.IntegerCall.readArgs
#print axioms LeanC.Native.IntegerCall.read_terms
#print axioms LeanC.Native.IntegerCall.read_original
#print axioms LeanC.Native.IntegerCall.read_eval
#print axioms LeanC.Native.IntegerCall.control_read
#print axioms LeanC.Native.IntegerCall.Prepared.callRead
#print axioms LeanC.Native.IntegerCall.Prepared.assignReadAt
#print axioms LeanC.Native.IntegerCall.Prepared.assignReadIn
#print axioms LeanC.Native.IntegerCall.Prepared.asRhsAt
#print axioms LeanC.Native.IntegerCall.Prepared.assignedAt
#print axioms LeanC.Native.IntegerCall.Compatible.linked
#print axioms LeanC.Native.IntegerCall.Compatible.Links
#print axioms LeanC.Native.IntegerCall.Compatible.resolves
#print axioms LeanC.Native.IntegerCall.Compatible.initialized
#print axioms LeanC.Native.IntegerCall.Compatible.initial
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.linkedUpdates
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.linkedStart
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.beforeCall
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.linkedUpdates
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenReadCall
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.thenReadCall
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.thenReadCallConstant
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenReadCall.blocks
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedCallUpdate.ThenReadCall.deliver
#print axioms LeanC.Native.Aggregate.FieldAccess.PreparedUpdate.thenReadCall
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.bodyReady
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.observed
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.exactRead
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.Limits
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.assign
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.bounds
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.sequence
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.deliver
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.afterUpdate
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadCall
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.thenReadCall
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.thenReadCallConstant
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.assignAt
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.bodyReady
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.ids
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.load
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.exactRead
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.Limits
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.beginAt
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.covered
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.finish
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.sequence
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.bounds
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.deliver
#print axioms Examples.PackedCall.Overlap.Consume.before
#print axioms Examples.PackedCall.Overlap.Consume.sameDefinition
#print axioms Examples.PackedCall.Overlap.Consume.reused
#print axioms Examples.PackedCall.Overlap.Consume.unsigned
#print axioms Examples.PackedCall.Overlap.Consume.distinct
#print axioms Examples.PackedCall.Overlap.Consume.changed
#print axioms Examples.PackedCall.Overlap.Consume.stale_denied
#print axioms Examples.PackedCall.Overlap.Consume.underpriced
#print axioms Examples.PackedCall.Overlap.Consume.charges
#print axioms Examples.PackedCall.Overlap.Consume.necessary
#print axioms Examples.PackedCall.Overlap.Consume.direct
#print axioms Examples.PackedCall.Overlap.Consume.plainRead
#print axioms Examples.PackedCall.Overlap.Consume.constantStore
#print axioms Examples.PackedCall.Overlap.Consume.constant
#print axioms Examples.PackedCall.Overlap.Consume.refused
#print axioms Examples.PackedCall.Overlap.Consume.unaccounted
#print axioms Examples.PackedCall.Overlap.Consume.twiceNegated
#print axioms Examples.PackedCall.Overlap.Consume.widened
#print axioms Examples.PackedCall.Overlap.Consume.fromDirect
#print axioms Examples.PackedCall.Overlap.Consume.bounded
#print axioms Examples.PackedCall.Overlap.Consume.same_code
#print axioms Examples.PackedCall.Overlap.Consume.all_inputs
#print axioms Examples.HeapCall.Consume.range
#print axioms Examples.HeapCall.Consume.consumer
#print axioms Examples.HeapCall.Consume.negative
#print axioms Examples.HeapCall.Consume.read
#print axioms Examples.HeapCall.Consume.repeatCall
#print axioms Examples.HeapCall.Consume.wraparound
#print axioms Examples.HeapCall.Consume.costs
#print axioms Examples.HeapCall.Consume.numeric
#print axioms Examples.HeapCall.Consume.allowed
#print axioms Examples.HeapCall.Consume.necessary
#print axioms Examples.HeapCall.Consume.identityCall
#print axioms Examples.HeapCall.Consume.secondNegation
#print axioms Examples.HeapCall.Consume.withCap
#print axioms Examples.HeapCall.Consume.same_code
#print axioms Examples.HeapCall.Consume.all_inputs
#print axioms Examples.MemberCall.paramOn
#print axioms Examples.MemberCall.negateOn
#print axioms Examples.HeapCall.argument
#print axioms Examples.HeapCall.negateArgument

#print axioms LeanC.Native.Heap.Pointer.RootsAgree
#print axioms LeanC.Native.Heap.Pointer.sameOrigin
#print axioms LeanC.Native.Heap.Pointer.Defined.readyPair_iff
#print axioms LeanC.Native.Heap.Pointer.Ready.preserved
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.thenReadAt
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.thenReadAtConstant
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.observed
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.input
#print axioms LeanC.Native.Heap.Pointer.PreparedCallStore.ThenReadAt.read
#print axioms LeanC.Native.Resource.Certified.withEntry
#print axioms LeanC.Native.Resource.bitAssignment
#print axioms Examples.NativeOffset.TwoSlots.leftBase
#print axioms Examples.NativeOffset.TwoSlots.leftDefined
#print axioms Examples.NativeOffset.TwoSlots.agree_iff
#print axioms Examples.NativeOffset.TwoSlots.shared_iff
#print axioms Examples.HeapCall.Consume.forwardRead
#print axioms Examples.HeapCall.Consume.interior
#print axioms Examples.HeapCall.Consume.incompatible
#print axioms Examples.HeapCall.Consume.missing
#print axioms Examples.HeapCall.Consume.initial
#print axioms Examples.HeapCall.Consume.initializedStore
#print axioms Examples.HeapCall.Consume.observed
#print axioms Examples.HeapCall.Consume.consumeFirst
#print axioms Examples.HeapCall.Consume.baseReady
#print axioms Examples.HeapCall.Consume.aliasOrNeighbor
#print axioms Examples.HeapCall.Consume.different_results
#print axioms Examples.HeapCall.Consume.path_costs
#print axioms Examples.HeapCall.Consume.limitedStore
#print axioms Examples.HeapCall.Consume.limited
#print axioms Examples.HeapCall.Consume.base_necessary
#print axioms Examples.HeapCall.Consume.stale
#print axioms Examples.HeapCall.Consume.viaBase
#print axioms Examples.HeapCall.Consume.firstElement
#print axioms Examples.HeapCall.Consume.cap_preserves_code
#print axioms Examples.HeapCall.Consume.first_result

#print axioms LeanC.CFunc.Body.bindings
#print axioms LeanC.CFunc.Body.decl
#print axioms LeanC.CFunc.Body.decl_type
#print axioms LeanC.CFunc.Body.value
#print axioms LeanC.CFunc.Body.assignment
#print axioms LeanC.CFunc.Body.deliver_exact
#print axioms LeanC.CFunc.Body.tests
#print axioms LeanC.CFunc.Body.execution
#print axioms LeanC.CFunc.Body.closedFunction
#print axioms LeanC.CFunc.Body.closedReturns
#print axioms LeanC.CFunc.ClosedExpression
#print axioms LeanC.CFunc.ClosedExpression.facts
#print axioms LeanC.CFunc.ClosedExpression.function
#print axioms LeanC.exprNested_empty
#print axioms LeanC.CProgram.prepareExpressions
#print axioms LeanC.CProgram.ClosedExpressions
#print axioms LeanC.Native.Main.returning
#print axioms LeanC.Native.Main.enterReturning
#print axioms LeanC.Native.Static.resolvesFunction
#print axioms LeanC.Native.Resource.scalarAssignment
#print axioms LeanC.CProgram.ClosedExpressions.spec
#print axioms LeanC.CProgram.ClosedExpressions.result
#print axioms LeanC.CProgram.ClosedExpressions.definitions
#print axioms LeanC.CProgram.ClosedExpressions.linked
#print axioms LeanC.CProgram.ClosedExpressions.distinct
#print axioms LeanC.CProgram.ClosedExpressions.atSlot
#print axioms LeanC.CProgram.ClosedExpressions.resolves
#print axioms LeanC.CProgram.ClosedExpressions.initialized
#print axioms LeanC.CProgram.ClosedExpressions.Outcome
#print axioms LeanC.CProgram.ClosedExpressions.execution
#print axioms LeanC.CProgram.ClosedExpressions.Implements
#print axioms LeanC.CProgram.ClosedExpressions.deliver
#print axioms LeanC.CProgram.ClosedExpressions.Implements.returns_iff
#print axioms Examples.BodyAdmission.closed
#print axioms Examples.BodyAdmission.Registry.answer
#print axioms Examples.BodyAdmission.Registry.scalar
#print axioms Examples.BodyAdmission.Registry.entryBody
#print axioms Examples.BodyAdmission.Registry.floating
#print axioms Examples.BodyAdmission.Registry.floatBody
#print axioms Examples.BodyAdmission.Registry.entryFunction
#print axioms Examples.BodyAdmission.Registry.floatFunction
#print axioms Examples.BodyAdmission.Registry.bundle
#print axioms LeanC.CFunc.closedDecidable
#print axioms Examples.BodyAdmission.Registry.fits_iff
#print axioms Examples.BodyAdmission.Registry.admitted
#print axioms Examples.BodyAdmission.Registry.first
#print axioms Examples.BodyAdmission.Registry.wrong_slot
#print axioms Examples.BodyAdmission.Registry.denied
#print axioms Examples.BodyAdmission.Registry.results
#print axioms Examples.BodyAdmission.Registry.firstImage
#print axioms Examples.BodyAdmission.Registry.lastImage
#print axioms Examples.BodyAdmission.Registry.same_definitions
#print axioms Examples.BodyAdmission.Registry.different_entry
#print axioms Examples.BodyAdmission.Registry.same_assignment
#print axioms Examples.BodyAdmission.Registry.float_installed
#print axioms Examples.BodyAdmission.Registry.exits
#print axioms Examples.BodyAdmission.Registry.all_starts

#print axioms LeanC.Native.Parameters.returnExpr
#print axioms LeanC.Native.Parameters.returning
#print axioms LeanC.Native.IntegerCall.scalarReturnAt
#print axioms LeanC.CFunc.Body.closedScalar
#print axioms LeanC.CFunc.Body.closedSignature
#print axioms LeanC.CFunc.Body.consume
#print axioms LeanC.CFunc.Body.Evaluates.selected
#print axioms LeanC.FloatControl.emit
#print axioms LeanC.FloatControl.selected
#print axioms LeanC.Native.integer_slots_congr
#print axioms LeanC.Native.scalar_slots_congr
#print axioms LeanC.Native.closed_scalar_slots
#print axioms LeanC.CProgram.ClosedExpressions.binding
#print axioms LeanC.CProgram.ClosedExpressions.invocation
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall
#print axioms LeanC.CProgram.ClosedExpressions.prepareCall
#print axioms LeanC.CProgram.ClosedExpressions.prices
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.costs
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.usage
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.price
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.limiting_iff
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.assign
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.covered
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.same_code
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.execution
#print axioms Examples.BodyAdmission.Registry.scalar_installed
#print axioms Examples.BodyAdmission.Registry.caller
#print axioms Examples.BodyAdmission.Registry.guarded_call
#print axioms Examples.BodyAdmission.Registry.float_call
#print axioms Examples.BodyAdmission.Registry.scalar_call
#print axioms Examples.BodyAdmission.Registry.call_fits
#print axioms Examples.BodyAdmission.Registry.wrong_callee
#print axioms Examples.BodyAdmission.Registry.countedCaller
#print axioms Examples.BodyAdmission.Registry.counted_iff
#print axioms Examples.BodyAdmission.Registry.counted
#print axioms Examples.BodyAdmission.Registry.underpriced
#print axioms Examples.BodyAdmission.Registry.guardedStatement
#print axioms Examples.BodyAdmission.Registry.scalarStatement
#print axioms Examples.BodyAdmission.Registry.floatStatement
#print axioms Examples.BodyAdmission.Registry.calls
#print axioms Examples.BodyAdmission.Registry.float_result


namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.FloatModel
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The very same floating expression can be stored directly or as a
control leaf. Both consumer choices preserve the exact Clight syntax. -/
theorem floating_body_routes {I : Type u} {ctx : DraftCtx} {fmt : BinaryFloatFormat}
    {env : I → IntegerBindings} {result : I → FloatObservation}
    (a : CheckedScalarExpr DraftCtx env (.floating fmt) result .x86_64)
    (ready : a.Prepared ctx.forReturn) :
    let direct : CFunc.Body [] a.term.expr := .scalar ready
    let leaf : CFunc.Body [] a.term.expr :=
      .floating (tree := FloatControl.scalar a.term)
        ⟨ready.resources,ready.domain,FloatControl.Computes.scalar a⟩
    direct.context = leaf.context ∧ HEq direct.value result ∧ HEq leaf.value result ∧
      (∀ use, direct.consume use = leaf.consume use) ∧
      direct.closedFunction = leaf.closedFunction := by
  exact ⟨rfl,HEq.rfl,HEq.rfl,fun _ => rfl,rfl⟩

open LeanC.Native LeanC.Clight.IntegerModel

/-- Every fixed-width integer result has the same scalar and control
return, including expressions containing mixed floating operations. -/
theorem integer_body_routes {I : Type u} {ctx : DraftCtx} {k : IntKind}
    {env : I → IntegerBindings} {result : I → Int}
    (a : CheckedScalarExpr DraftCtx env (.integer (.fixed k)) result .x86_64)
    (ready : a.Prepared ctx.forReturn) :
    let direct := CFunc.Body.scalar ready
    let leaf := CFunc.Body.integer (tree := Control.scalar a.term) (env := env)
      (ctx := ctx) (result := result)
      ⟨ready.resources,ready.domain,fun i => ⟨0,Control.Computes.scalar a i⟩⟩
    direct.context = leaf.context ∧ HEq direct.value result ∧ HEq leaf.value result ∧
      (∀ use, direct.consume use = leaf.consume use) ∧
      direct.closedFunction = leaf.closedFunction := by
  cases k <;> exact ⟨rfl,HEq.rfl,HEq.rfl,fun _ => rfl,rfl⟩

/-- Integer trees embedded as scalar leaves still have their exact direct
return and assignment, for all fixed-width integer declarations. -/
theorem fixed_body_routes {I : Type u} {ctx : DraftCtx} {k : IntKind}
    {env : I → IntegerBindings} {result : I → Int}
    (a : CheckedInteger DraftCtx env (.fixed k) result)
    (ready : a.scalar.Prepared ctx.forReturn) :
    let direct := CFunc.Body.scalar ready
    let leaf := CFunc.Body.integer (tree := Control.integer a.term) (env := env)
      (ctx := ctx) (result := result)
      ⟨ready.resources,ready.domain,fun i => ⟨0,Control.Computes.integer a i⟩⟩
    (∀ use, direct.consume use = leaf.consume use) ∧
      direct.closedFunction = leaf.closedFunction := by
  cases k <;> exact ⟨fun _ => rfl,rfl⟩

theorem signed_body_routes {I : Type u} {ctx : DraftCtx} {source : CExpr DraftCtx CInt32Type}
    {bindings : I → I32Bindings DraftCtx} {result : I → Int}
    (h : source.DefinedI32 ctx.forReturn bindings result) :
    ∃ a : CheckedInteger DraftCtx (fun i => Control.signedBindings (bindings i)) (.fixed .s32) result,
      a.term.expr = source ∧ ∃ ready : a.scalar.Prepared ctx.forReturn,
        (CFunc.Body.scalar ready).closedFunction = (CFunc.Body.signed h).closedFunction := by
  obtain ⟨a,same,ready,eq⟩ := signed_construction_in_integer h
  exact ⟨a,same,ready,congrArg (Parameters.returnExpr [] (intType .s32)) eq⟩

end LeanCPortCheck

#print axioms LeanCPortCheck.floating_body_routes
#print axioms LeanCPortCheck.integer_body_routes

#print axioms LeanC.CFunc.Body.Evaluates
#print axioms LeanC.CFunc.Body.pathCost
#print axioms LeanC.CFunc.Body.computes
#print axioms LeanC.CFunc.Body.Evaluates.unique
#print axioms LeanC.CFunc.Body.evaluates_iff
#print axioms LeanC.CFunc.Body.pathCost_subset
#print axioms LeanC.CFunc.Body.Evaluates.exactPath
#print axioms LeanC.CFunc.Body.constant
#print axioms LeanC.CFunc.Body.activation
#print axioms LeanC.CFunc.Body.Implements.behavior
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.selectedPath
#print axioms Examples.NativeControl.guarded_activation
#print axioms Examples.NativeControl.guarded_behavior
#print axioms Examples.BodyAdmission.Registry.guarded_path
#print axioms LeanCPortCheck.fixed_body_routes
#print axioms LeanCPortCheck.signed_body_routes

#print axioms LeanC.Native.Aggregate.FieldAccess.Separate
#print axioms LeanC.Native.Aggregate.FieldAccess.Separate.symm
#print axioms LeanC.Native.Aggregate.FieldAccess.SameCarrier.not_separate
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.shared
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.admissible_iff
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.ranges
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.read
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.write
#print axioms LeanC.Native.Aggregate.FieldAccess.Writable.unchanged
#print axioms LeanC.Native.Aggregate.FieldAccess.carrierBytes
#print axioms LeanC.Native.Aggregate.FieldAccess.Separate.preserved
#print axioms LeanC.Native.Aggregate.FieldAccess.Prior
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.initialize
#print axioms LeanC.Native.Aggregate.FieldAccess.Writable.unique
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.unique
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.writable
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.start
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.coveredAt
#print axioms LeanC.Native.Aggregate.FieldAccess.Updates.covered
#print axioms LeanC.Native.Aggregate.FieldAccess.ReadCall.argument_unique
#print axioms Examples.PackedCall.Separate.earlier
#print axioms Examples.PackedCall.Separate.other
#print axioms Examples.PackedCall.Separate.offsets
#print axioms Examples.PackedCall.Separate.apart
#print axioms Examples.PackedCall.Separate.prices
#print axioms Examples.PackedCall.Separate.limited
#print axioms Examples.PackedCall.Separate.start
#print axioms Examples.PackedCall.Separate.prior
#print axioms Examples.PackedCall.Separate.changed
#print axioms Examples.PackedCall.Separate.observed
#print axioms Examples.PackedCall.Separate.value
#print axioms Examples.PackedCall.Separate.words
#print axioms Examples.PackedCall.Separate.read
#print axioms Examples.PackedCall.Separate.constant
#print axioms Examples.PackedCall.Separate.charges
#print axioms Examples.PackedCall.Separate.refused
#print axioms Examples.PackedCall.Separate.wrong_unit
#print axioms Examples.PackedCall.Separate.out_of_range
#print axioms Examples.PackedCall.Separate.beforeBoth
#print axioms Examples.PackedCall.Separate.both
#print axioms Examples.PackedCall.Separate.bothCost
#print axioms Examples.PackedCall.Separate.plainRead
#print axioms Examples.PackedCall.Separate.plainWrite
#print axioms Examples.PackedCall.Separate.afterDirect
#print axioms Examples.PackedCall.Separate.delivered
#print axioms Examples.PackedCall.Separate.bounded
#print axioms Examples.PackedCall.Separate.fromPlain
#print axioms Examples.PackedCall.Separate.load
#print axioms Examples.PackedCall.Separate.write
#print axioms Examples.PackedCall.Separate.twoStores
#print axioms Examples.PackedCall.Separate.same_code
#print axioms Examples.PackedCall.Separate.all_inputs
#print axioms Examples.PackedCall.Separate.both_words

#print axioms LeanC.Native.Aggregate.Packed.read_of_admits
#print axioms LeanC.Native.Aggregate.Packed.byteAt
#print axioms LeanC.Native.Aggregate.Packed.assemble
#print axioms LeanC.Native.Aggregate.Packed.assemble_range
#print axioms LeanC.Native.Aggregate.Packed.byteAt_assemble
#print axioms LeanC.Native.Aggregate.Packed.assemble_byteAt
#print axioms LeanC.Native.Aggregate.Packed.byte_span
#print axioms LeanC.Native.Aggregate.Packed.bytes_ext
#print axioms LeanC.Native.Aggregate.Packed.ByteAt
#print axioms LeanC.Native.Aggregate.Packed.ByteAt.unique
#print axioms LeanC.Native.Aggregate.Packed.byte_reads
#print axioms LeanC.Native.Aggregate.Packed.carrier_bytes
#print axioms LeanC.Native.Aggregate.Packed.store_bytes
#print axioms LeanC.Native.Aggregate.Packed.load_bytes
#print axioms LeanC.Native.Aggregate.FieldAccess.ContainsByte
#print axioms LeanC.Native.Aggregate.FieldAccess.Overlap
#print axioms LeanC.Native.Aggregate.FieldAccess.merge
#print axioms LeanC.Native.Aggregate.FieldAccess.merge_range
#print axioms LeanC.Native.Aggregate.FieldAccess.merge_byte
#print axioms LeanC.Native.Aggregate.FieldAccess.CarrierAfter.overlap
#print axioms LeanC.Native.Aggregate.FieldAccess.Outside
#print axioms LeanC.Native.Aggregate.FieldAccess.Outside.unchanged
#print axioms LeanC.Native.Aggregate.FieldAccess.outside_store
#print axioms Examples.PackedCall.Overlap.Bytes.part
#print axioms Examples.PackedCall.Overlap.Bytes.full
#print axioms Examples.PackedCall.Overlap.Bytes.high
#print axioms Examples.PackedCall.Overlap.Bytes.whole
#print axioms Examples.PackedCall.Overlap.Bytes.offsets
#print axioms Examples.PackedCall.Overlap.Bytes.wider
#print axioms Examples.PackedCall.Overlap.Bytes.smaller
#print axioms Examples.PackedCall.Overlap.Bytes.upper
#print axioms Examples.PackedCall.Overlap.Bytes.put
#print axioms Examples.PackedCall.Overlap.Bytes.changed
#print axioms Examples.PackedCall.Overlap.Bytes.joined
#print axioms Examples.PackedCall.Overlap.Bytes.mixed
#print axioms Examples.PackedCall.Overlap.Bytes.wordValue
#print axioms Examples.PackedCall.Overlap.Bytes.readWord
#print axioms Examples.PackedCall.Overlap.Bytes.replaceAll
#print axioms Examples.PackedCall.Overlap.Bytes.replaced
#print axioms Examples.PackedCall.Overlap.Bytes.extracted
#print axioms Examples.PackedCall.Overlap.Bytes.covered
#print axioms Examples.PackedCall.Overlap.Bytes.signedValue
#print axioms Examples.PackedCall.Overlap.Bytes.readPart
#print axioms Examples.PackedCall.Overlap.Bytes.byte_values
#print axioms Examples.PackedCall.Overlap.Bytes.word_value
#print axioms Examples.PackedCall.Overlap.Bytes.signed_value
#print axioms Examples.PackedCall.Overlap.Bytes.changed_argument
#print axioms Examples.PackedCall.Overlap.Bytes.no_stale_word
#print axioms Examples.PackedCall.Overlap.Bytes.widerRead
#print axioms Examples.PackedCall.Overlap.Bytes.smallerRead
#print axioms Examples.PackedCall.Overlap.Bytes.all_inputs


namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel
open LeanC.Native LeanC.Native.Aggregate LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Strengthening the initial state for another packed view introduces
no additional code. In particular there is no emitted byte merge. -/
theorem packed_sequence {scope : List Type} {S α β : Type} [IsCType S] [IsCType α] [IsCType β]
    {base : CVarRef (ScopedDraft scope) S} {a : CExpr (ScopedDraft scope) α}
    {b : CExpr (ScopedDraft scope) β} {path steps : List Nat} {fs : List Type}
    {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs} {k j : IntKind} {w n : Nat}
    {field : FieldAccess base a path u' tag v ds (.sliceRead k w)}
    {other : FieldAccess base b steps u' tag v ds (.sliceRead j n)}
    {ctx : ScopedDraft scope} {extras : Rules ctx.rs} [SupportsPure extras ctx.store]
    {I : Type u} {size : I → Nat} {raw value current result : I → Int}
    {bindings : I → IntegerBindings} {blocks : I → block} {left : Option (StoreRhs scope)}
    {origin : CExpr (ScopedDraft scope) α → statement → Prop}
    {pre : Entry I} {post : I → temp_env → mem → Post}
    {first : Certified ctx extras a origin size pre post left}
    (h : field.Updates raw value bindings blocks first)
    (use : field.CarrierAfter other (field.updated raw value) current)
    (both : CExpr.SequenceProof ctx a left b none)
    (read : other.PreparedRead ctx current result)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Certified.KeepsLimits extras ctx.store) :
    (use.start first blocks).code = first.code ∧
    (use.start first blocks).bounds = first.bounds ∧
    (h.readAs use both read tick keeps).val =
      .Ssequence first.code (read.assign size extras).code :=
  ⟨rfl,rfl,rfl⟩

end LeanCPortCheck

#print axioms LeanCPortCheck.packed_sequence

#print axioms LeanC.ScopedDraft.forActivation
#print axioms LeanC.CFunc.Body.callAt
#print axioms LeanC.CFunc.withCall
#print axioms LeanC.CFunc.Executable.caller
#print axioms LeanC.CFunc.linkedIn
#print axioms LeanC.CFunc.linkedIn_of_no_calls
#print axioms LeanC.programLinksOfNoCalls
#print axioms LeanC.ProgramMeetsSpec.linked
#print axioms LeanC.CFunc.CallLowering
#print axioms LeanC.CProgram.ClosedExpressions.Exit
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Returning
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.store
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.stored_cost
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.stored_price
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.stored_path
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.extend
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.extended
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.preserved
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.envelope
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.installed
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.enter
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.limiting_iff
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.spec
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.result
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.returning
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.returning_eq
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.fn
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.statement_eq
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.linked
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.distinct
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.resolves
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.initialized
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.execution
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.Implements
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.deliver
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.same_code
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.Implements.returns_iff
#print axioms Examples.BodyAdmission.Registry.Stored.registry
#print axioms Examples.BodyAdmission.Registry.Stored.guardCall
#print axioms Examples.BodyAdmission.Registry.Stored.guardEntry
#print axioms Examples.BodyAdmission.Registry.Stored.scalarCall
#print axioms Examples.BodyAdmission.Registry.Stored.scalarEntry
#print axioms Examples.BodyAdmission.Registry.Stored.costs
#print axioms Examples.BodyAdmission.Registry.Stored.return_denied
#print axioms Examples.BodyAdmission.Registry.Stored.tightProgram
#print axioms Examples.BodyAdmission.Registry.Stored.caller_fits
#print axioms Examples.BodyAdmission.Registry.Stored.program_denied
#print axioms Examples.BodyAdmission.Registry.Stored.floatCall
#print axioms Examples.BodyAdmission.Registry.Stored.float_storable
#print axioms Examples.BodyAdmission.Registry.Stored.float_not_entry
#print axioms Examples.BodyAdmission.Registry.Stored.replacement
#print axioms Examples.BodyAdmission.Registry.Stored.other
#print axioms Examples.BodyAdmission.Registry.Stored.wrong
#print axioms Examples.BodyAdmission.Registry.Stored.prices_match
#print axioms Examples.BodyAdmission.Registry.Stored.substitution_denied
#print axioms Examples.BodyAdmission.Registry.Stored.counting
#print axioms Examples.BodyAdmission.Registry.Stored.price
#print axioms Examples.BodyAdmission.Registry.Stored.count_iff
#print axioms Examples.BodyAdmission.Registry.Stored.undercharged
#print axioms Examples.BodyAdmission.Registry.Stored.byGuard
#print axioms Examples.BodyAdmission.Registry.Stored.byScalar
#print axioms Examples.BodyAdmission.Registry.Stored.exits
#print axioms Examples.BodyAdmission.Registry.Stored.same_call
#print axioms Examples.BodyAdmission.Registry.Stored.byFloat
#print axioms Examples.BodyAdmission.Registry.Stored.float_returns
#print axioms Examples.BodyAdmission.Registry.Stored.preserves

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight

/-- Reusing the checked member builder leaves the field and its
inherited qualification exactly as in the original path traversal. -/
theorem field_step (s : Selection) (a : expr) (i : Nat) :
    fieldCode a s.1 i ⟨s.2.2.spec,s.2.2.valid⟩ = .Efield a (tempId i) (annotation s) := rfl

theorem indexed_field (d : ScalarDecl) (a ix : expr) :
    indexedField d a ix = Heap.Pointer.loadCode d (Heap.addCode d a ix) ∧
    indexedField d a ix = .Ederef (Heap.addCode d a ix) (scalarExprType d) := ⟨rfl,rfl⟩

end LeanCPortCheck

#print axioms LeanC.CFunc.Body.Chain.base
#print axioms LeanC.CFunc.Body.Chain.push
#print axioms LeanC.CFunc.Body.Chain.visit
#print axioms LeanC.CFunc.Body.Chain.definition
#print axioms LeanC.CFunc.Body.Chain.executable
#print axioms LeanC.CFunc.Body.Chain.contract
#print axioms LeanC.CFunc.Body.Chain.signature
#print axioms LeanC.CFunc.Body.Chain.price_step
#print axioms LeanC.CFunc.Body.Chain.costs
#print axioms LeanC.CFunc.Body.Chain.usage
#print axioms LeanC.CFunc.Body.Chain.selectedPath
#print axioms LeanC.CFunc.Body.Chain.linkedIn
#print axioms LeanC.CFunc.Body.Chain.binding
#print axioms LeanC.CFunc.Body.Chain.call
#print axioms LeanC.CFunc.Body.Chain.constant
#print axioms LeanC.CFunc.Body.Chain.fn
#print axioms LeanC.CFunc.Body.Chain.fnSignature
#print axioms LeanC.CFunc.Body.Chain.Links
#print axioms LeanC.CFunc.Body.Chain.run
#print axioms LeanC.CFunc.Body.Chain
#print axioms LeanC.CFunc.ReturnsScalar
#print axioms LeanC.CFunc.ClosedExpression.scalar
#print axioms LeanC.CFunc.ReturnsScalar.function
#print axioms LeanC.ProgramMeetsSpec.prices
#print axioms LeanC.ProgramMeetsSpec.lookupPrice
#print axioms LeanC.CProgram.ScalarRegistry
#print axioms LeanC.CProgram.addEntry
#print axioms LeanC.CProgram.ClosedExpressions.registry
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.route
#print axioms LeanC.CProgram.ClosedExpressions.PreparedCall.Entry.registry
#print axioms LeanC.CProgram.ScalarRegistry.extended
#print axioms LeanC.CProgram.ScalarRegistry.preserved
#print axioms LeanC.CProgram.ScalarRegistry.installed
#print axioms LeanC.CProgram.ScalarRegistry.append
#print axioms LeanC.CProgram.ScalarRegistry.definitions
#print axioms LeanC.CProgram.ScalarRegistry.linked
#print axioms LeanC.CProgram.ScalarRegistry.distinct
#print axioms LeanC.CProgram.ScalarRegistry.atSlot
#print axioms LeanC.CProgram.ScalarRegistry.resolves
#print axioms LeanC.CProgram.ScalarRegistry.links
#print axioms LeanC.CProgram.ScalarRegistry.initialized
#print axioms LeanC.CProgram.ScalarRegistry.append_eq
#print axioms LeanC.CProgram.ScalarRegistry.result
#print axioms LeanC.CProgram.ScalarRegistry.execution
#print axioms LeanC.CProgram.ScalarRegistry.Implements
#print axioms LeanC.CProgram.ScalarRegistry.deliver
#print axioms LeanC.CProgram.ScalarRegistry.Implements.returns_iff
#print axioms Examples.BodyAdmission.Registry.Stored.middle
#print axioms Examples.BodyAdmission.Registry.Stored.four
#print axioms Examples.BodyAdmission.Registry.Stored.fourReady
#print axioms Examples.BodyAdmission.Registry.Stored.outerContext
#print axioms Examples.BodyAdmission.Registry.Stored.outer
#print axioms Examples.BodyAdmission.Registry.Stored.five
#print axioms Examples.BodyAdmission.Registry.Stored.fiveReady
#print axioms Examples.BodyAdmission.Registry.Stored.nested_cost
#print axioms Examples.BodyAdmission.Registry.Stored.nested_denied
#print axioms Examples.BodyAdmission.Registry.Stored.nestedCounting
#print axioms Examples.BodyAdmission.Registry.Stored.countedOuter
#print axioms Examples.BodyAdmission.Registry.Stored.nested_price
#print axioms Examples.BodyAdmission.Registry.Stored.nested_short
#print axioms Examples.BodyAdmission.Registry.Stored.nested_underpriced
#print axioms Examples.BodyAdmission.Registry.Stored.byChain
#print axioms Examples.BodyAdmission.Registry.Stored.chain_exits
#print axioms Examples.BodyAdmission.Registry.Stored.one_call_at_head
#print axioms LeanCPortCheck.field_step
#print axioms LeanCPortCheck.indexed_field

#print axioms LeanC.Clight.IntegerTerm.unaryExpr
#print axioms LeanC.CFunc.Body.intAt
#print axioms LeanC.CFunc.withComputed
#print axioms LeanC.CFunc.Executable.computed
#print axioms LeanC.CExpr.ComputesInt
#print axioms LeanC.CExpr.ComputesScalar.pure
#print axioms LeanC.CExpr.ComputesScalar.call
#print axioms LeanC.CExpr.ComputesScalar.convert
#print axioms LeanC.CExpr.ComputesScalar.unary
#print axioms LeanC.CExpr.ComputesScalar.binary
#print axioms LeanC.CExpr.ComputesScalar.charges
#print axioms LeanC.CExpr.ComputesScalar.Prepared
#print axioms LeanC.CExpr.ComputesScalar.prepare
#print axioms LeanC.CExpr.ComputesScalar.binary_parts
#print axioms LeanC.CExpr.ComputesScalar.unary_parts
#print axioms LeanC.CExpr.ComputesScalar.nested_call
#print axioms LeanC.CExpr.ComputesScalar.fixed
#print axioms LeanC.CExpr.ComputesScalar.pathCost
#print axioms LeanC.CExpr.ComputesScalar.selectedPath
#print axioms LeanC.CExpr.ComputesScalar.Prepared.activation
#print axioms LeanC.CExpr.ComputesScalar.Prepared.constant
#print axioms LeanC.CExpr.ComputesScalar.Linked
#print axioms LeanC.CExpr.ComputesScalar.linked_of_no_calls
#print axioms LeanC.CExpr.ComputesScalar.Linked.mono
#print axioms LeanC.CExpr.ComputesScalar.intSignature
#print axioms LeanC.CExpr.ComputesScalar.Linked.resolves
#print axioms LeanC.CExpr.ComputesScalar.charges_eq
#print axioms LeanC.CExpr.ComputesScalar.invokeAt
#print axioms LeanC.CExpr.ComputesScalar.slots
#print axioms LeanC.CExpr.ComputesScalar.slots_calls
#print axioms LeanC.CExpr.ComputesScalar.steps
#print axioms LeanC.CExpr.ComputesScalar.Prepared.signature
#print axioms LeanC.CExpr.ComputesScalar.Prepared.fn
#print axioms LeanC.CExpr.ComputesScalar.direct
#print axioms LeanC.CExpr.ComputesScalar.Links
#print axioms LeanC.CExpr.ComputesScalar.Prepared.run
#print axioms LeanC.CProgram.ScalarRegistry.appendComputed
#print axioms LeanC.CProgram.ScalarRegistry.computedLinks
#print axioms LeanC.CProgram.ScalarRegistry.append_function
#print axioms LeanC.CProgram.ScalarRegistry.ImplementsInteger
#print axioms LeanC.CProgram.ScalarRegistry.deliverInteger
#print axioms LeanC.CProgram.ScalarRegistry.ImplementsInteger.returns_iff
#print axioms LeanC.Native.Resource.BinaryInteger.node
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.prior
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.installed
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.limits
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.f
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.g
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.difference
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.total
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.affordable
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.ready
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.entry
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.program
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.checked
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.costs
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.selected_work
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.replaced
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.no_quotient
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.counted
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.countedTotal
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.count_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.countedReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.price
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.delivered
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.exits
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.runs
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.same_code
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.registers
#print axioms LeanC.CExpr.ComputesScalar.Prepared.noCalls

namespace LeanCPortCheck
open LeanC.Native LeanC.Clight.IntegerModel CompCert4Lean.Cfrontend.Clight

/-- Check each former equation for arbitrary subtrees and either slot
convention. The right side describes the expected syntax one level deep. -/
theorem integer_nodes (slot : Nat → IntKind → expr) (tree : IntTree) :
    lowerIntegerWith slot tree = match tree with
    | .intLit k x => integerLiteral k x
    | .intSlot k i => slot i k
    | .intCast k a => .Ecast (lowerIntegerWith slot a) (intType k)
    | .intRing op l r => .Ebinop (ringOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
        (intType (commonInt (integerKind l) (integerKind r)))
    | .intDiv op l r => .Ebinop (divOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
        (intType (commonInt (integerKind l) (integerKind r)))
    | .intUnary op a => .Eunop (unaryOperator op) (lowerIntegerWith slot a)
        (intType (unaryResultKind op (promoteInt (integerKind a))))
    | .intBit op l r => .Ebinop (bitOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
        (intType (commonInt (integerKind l) (integerKind r)))
    | .intCompare op l r => .Ebinop (compareOp op) (lowerIntegerWith slot l) (lowerIntegerWith slot r) (intType .s32)
    | .intShift op l r => .Ebinop (shiftOperator op) (lowerIntegerWith slot l) (lowerIntegerWith slot r)
        (intType (promoteInt (integerKind l))) := by
  cases tree <;> rfl

end LeanCPortCheck

#print axioms LeanCPortCheck.integer_nodes
#print axioms LeanC.Clight.promote_idem
#print axioms LeanC.Native.Resource.BinaryInteger.target
#print axioms LeanC.Native.intCastCode
#print axioms LeanC.Native.intUnaryCode
#print axioms LeanC.CProgram.ScalarRegistry.computedAdmission
#print axioms LeanC.CProgram.ScalarRegistry.computedAt
#print axioms LeanC.CProgram.ScalarRegistry.integerDelivery_iff
#print axioms LeanC.CExpr.ComputesScalar.stored
#print axioms LeanC.CExpr.ComputesScalar.Accounted
#print axioms LeanC.CExpr.ComputesScalar.Linked.onSlots
#print axioms LeanC.CExpr.ComputesScalar.registered
#print axioms LeanC.CExpr.ComputesScalar.Prepared.invoke
#print axioms LeanC.CExpr.ComputesScalar.Prepared.invoke_linked
#print axioms LeanC.CExpr.ComputesScalar.Prepared.invoke_accounted_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.five
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.fiveReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.budget
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twiceReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twiceEntry
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.six
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.sixReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.stricter_program
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_costs
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twiceCounted
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_count_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.extraReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_underpriced
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_price
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twiceDelivered
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_delivery_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_exits
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_runs
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.twice_code

-- Control-dependent integer calls and preservation of direct call sites.
#print axioms LeanC.Native.Control.num
#print axioms LeanC.Native.Control.choose
#print axioms LeanC.Native.Control.normalize
#print axioms LeanC.Native.Control.andCode
#print axioms LeanC.Native.Control.orCode
#print axioms LeanC.CExpr.ComputesScalar.tern
#print axioms LeanC.CExpr.ComputesScalar.land
#print axioms LeanC.CExpr.ComputesScalar.lor
#print axioms LeanC.CExpr.ComputesScalar.select
#print axioms LeanC.CExpr.ComputesScalar.Prepared.usage_of_path
#print axioms LeanC.CExpr.ComputesScalar.decisions
#print axioms LeanC.CExpr.ComputesScalar.slots_length
#print axioms LeanC.CExpr.ComputesScalar.directCalls
#print axioms LeanC.CExpr.ComputesScalar.callId
#print axioms LeanC.CExpr.ComputesScalar.Prepared.call_sites
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.safe_path
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlBudget
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.positive
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.zeroCall
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.unreachableQuotient
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.unreachable_alone
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.guardedSum
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.guarded_iff
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlReady
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlEntry
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlProgram
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlChecked
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.guarded_costs
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.controlled
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.control_exits
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.control_sites
#print axioms Examples.BodyAdmission.Registry.Stored.Arithmetic.control_runs

-- Exact parameter scopes and execution in multidefinition registries.
#print axioms LeanC.CIntSize
#print axioms LeanC.CIntType
#print axioms LeanC.IsCType.integer
#print axioms LeanC.CFunc.ParameterBody
#print axioms LeanC.CFunc.scalarParameters
#print axioms LeanC.CFunc.ReturnsScalar.scalar_eq
#print axioms LeanC.CProgram.addFunction
#print axioms LeanC.Native.IntegerCall.declaredKinds
#print axioms LeanC.Native.IntegerCall.declared_parameters
#print axioms LeanC.Native.IntegerCall.parameters_injective
#print axioms LeanC.Native.IntegerCall.storedFunction
#print axioms LeanC.Native.IntegerCall.stored_eq
#print axioms LeanC.Native.IntegerCall.delivered_signature
#print axioms LeanC.Native.IntegerCall.ScalarExecution
#print axioms LeanC.CProgram.ScalarRegistry.append_cost
#print axioms LeanC.CProgram.ScalarRegistry.appendScalar
#print axioms LeanC.CProgram.ScalarRegistry.scalarAdmission
#print axioms LeanC.CProgram.ScalarRegistry.memory
#print axioms LeanC.CProgram.ScalarRegistry.scalarAt
#print axioms LeanC.CProgram.ScalarRegistry.deliverScalarCall
#print axioms LeanC.CProgram.ScalarRegistry.scalarDelivery_iff
#print axioms LeanC.CProgram.ScalarRegistry.appendScalar_eq
#print axioms Examples.NativeScalar.Registry.first
#print axioms Examples.NativeScalar.Registry.firstReady
#print axioms Examples.NativeScalar.Registry.base
#print axioms Examples.NativeScalar.Registry.helpers
#print axioms Examples.NativeScalar.Registry.helper_iff
#print axioms Examples.NativeScalar.Registry.installed
#print axioms Examples.NativeScalar.Registry.slots_preserved
#print axioms Examples.NativeScalar.Registry.call
#print axioms Examples.NativeScalar.Registry.same_statement
#print axioms Examples.NativeScalar.Registry.run
#print axioms Examples.NativeScalar.Registry.both_formals
#print axioms Examples.NativeScalar.Registry.original
#print axioms Examples.NativeScalar.Registry.entry_preserved
#print axioms LeanC.ProgramMeetsSpec.bodyPrice
#print axioms LeanC.ProgramMeetsSpec.scalarAccounted
#print axioms Examples.NativeScalar.Registry.counted
#print axioms Examples.NativeScalar.Registry.covered_price
#print axioms Examples.NativeScalar.Registry.counted_iff
#print axioms Examples.NativeScalar.Registry.counted_argument
#print axioms Examples.NativeScalar.Registry.underpriced
#print axioms Examples.NativeScalar.Registry.countedCall

-- Calling a registered helper with a computed argument in a stored entry.
#print axioms LeanC.Native.IntegerCall.delivered_frame
#print axioms LeanC.CProgram.ClosedExpressions.ExitAt
#print axioms LeanC.CExpr.ComputesScalar.result
#print axioms LeanC.CExpr.ComputesScalar.applyAt
#print axioms LeanC.CExpr.ComputesScalar.peak
#print axioms LeanC.CExpr.ComputesScalar.dispatches
#print axioms LeanC.CExpr.ComputesScalar.dispatches_perm
#print axioms LeanC.CExpr.ComputesScalar.dispatches_eq
#print axioms LeanC.CExpr.ComputesScalar.Prepared.call_inventory
#print axioms LeanC.CExpr.ComputesScalar.effects
#print axioms LeanC.CExpr.ComputesScalar.Run
#print axioms LeanC.CExpr.ComputesScalar.Run.ofSilent
#print axioms LeanC.CExpr.ComputesScalar.Run.relax
#print axioms LeanC.CExpr.ComputesScalar.Run.join
#print axioms LeanC.CExpr.ComputesScalar.Run.next
#print axioms LeanC.CExpr.ComputesScalar.Run.finish
#print axioms LeanC.CExpr.ComputesScalar.Run.invoke
#print axioms LeanC.CExpr.ComputesScalar.Run.frame
#print axioms Examples.NativeScalar.Registry.Frames.pass
#print axioms Examples.NativeScalar.Registry.Frames.passReady
#print axioms Examples.NativeScalar.Registry.Frames.prior
#print axioms Examples.NativeScalar.Registry.Frames.installed
#print axioms Examples.NativeScalar.Registry.Frames.limits
#print axioms Examples.NativeScalar.Registry.Frames.sum
#print axioms Examples.NativeScalar.Registry.Frames.ready
#print axioms Examples.NativeScalar.Registry.Frames.admission
#print axioms Examples.NativeScalar.Registry.Frames.entry
#print axioms Examples.NativeScalar.Registry.Frames.program
#print axioms Examples.NativeScalar.Registry.Frames.checked
#print axioms Examples.NativeScalar.Registry.Frames.selected
#print axioms Examples.NativeScalar.Registry.Frames.costs
#print axioms Examples.NativeScalar.Registry.Frames.gated
#print axioms Examples.NativeScalar.Registry.Frames.gateReady
#print axioms Examples.NativeScalar.Registry.Frames.gatedEntry
#print axioms Examples.NativeScalar.Registry.Frames.gatedProgram
#print axioms Examples.NativeScalar.Registry.Frames.gateChecked
#print axioms Examples.NativeScalar.Registry.Frames.gate_usage
#print axioms Examples.NativeScalar.Registry.Frames.delivered
#print axioms Examples.NativeScalar.Registry.Frames.exits
#print axioms Examples.NativeScalar.Registry.Frames.order
#print axioms Examples.NativeScalar.Registry.Frames.runs
#print axioms Examples.NativeScalar.Registry.Frames.delivery_iff
#print axioms Examples.NativeScalar.Registry.Frames.gatedCode
#print axioms Examples.NativeScalar.Registry.Frames.gated_exits

-- Ordered computed operands in stored calls.
#print axioms LeanC.Native.IntegerCall.parameterTerms
#print axioms LeanC.Native.IntegerCall.parameterTerms_map
#print axioms LeanC.CExpr.ComputesScalar.allArgs
#print axioms LeanC.CExpr.ComputesScalar.allArgs_iff
#print axioms LeanC.CExpr.ComputesScalar.Actual
#print axioms LeanC.CExpr.ComputesScalar.asArgument
#print axioms LeanC.CExpr.ComputesScalar.operands
#print axioms LeanC.CExpr.ComputesScalar.applyArgsAt
#print axioms Examples.NativeScalar.Registry.Ordered.prior
#print axioms Examples.NativeScalar.Registry.Ordered.installed
#print axioms Examples.NativeScalar.Registry.Ordered.limits
#print axioms Examples.NativeScalar.Registry.Ordered.inner
#print axioms Examples.NativeScalar.Registry.Ordered.outer
#print axioms Examples.NativeScalar.Registry.Ordered.tree
#print axioms Examples.NativeScalar.Registry.Ordered.ready
#print axioms Examples.NativeScalar.Registry.Ordered.admission
#print axioms Examples.NativeScalar.Registry.Ordered.entry
#print axioms Examples.NativeScalar.Registry.Ordered.program
#print axioms Examples.NativeScalar.Registry.Ordered.checked
#print axioms Examples.NativeScalar.Registry.Ordered.costs
#print axioms Examples.NativeScalar.Registry.Ordered.delivered
#print axioms Examples.NativeScalar.Registry.Ordered.exits
#print axioms Examples.NativeScalar.Registry.Ordered.order
#print axioms Examples.NativeScalar.Registry.Ordered.runs
#print axioms Examples.NativeScalar.Registry.Ordered.delivery_iff

-- Stored scalar results and their checked conversions.
#print axioms LeanC.CExpr.ComputesScalar
#print axioms LeanC.CExpr.ComputesScalar.fromFloat
#print axioms LeanC.CExpr.ComputesScalar.floatCast
#print axioms LeanC.CExpr.ComputesScalar.floatNot
#print axioms LeanC.CExpr.ComputesScalar.floatNeg
#print axioms LeanC.CExpr.ComputesScalar.toInteger
#print axioms LeanC.CExpr.ComputesScalar.toIntegerExact
#print axioms LeanC.CProgram.ScalarRegistry.keepEntry
#print axioms LeanC.CProgram.ScalarRegistry.appendComputed_eq
#print axioms LeanC.CProgram.ScalarRegistry.integerDelivery_prepared
#print axioms Examples.NativeScalar.Registry.Floating.baseProgram
#print axioms Examples.NativeScalar.Registry.Floating.baseReady
#print axioms Examples.NativeScalar.Registry.Floating.budget
#print axioms Examples.NativeScalar.Registry.Floating.helper
#print axioms Examples.NativeScalar.Registry.Floating.helperReady
#print axioms Examples.NativeScalar.Registry.Floating.prior
#print axioms Examples.NativeScalar.Registry.Floating.installed
#print axioms Examples.NativeScalar.Registry.Floating.tree
#print axioms Examples.NativeScalar.Registry.Floating.ready
#print axioms Examples.NativeScalar.Registry.Floating.admission
#print axioms Examples.NativeScalar.Registry.Floating.entry
#print axioms Examples.NativeScalar.Registry.Floating.program
#print axioms Examples.NativeScalar.Registry.Floating.checked
#print axioms Examples.NativeScalar.Registry.Floating.costs
#print axioms Examples.NativeScalar.Registry.Floating.infinite
#print axioms Examples.NativeScalar.Registry.Floating.infiniteReady
#print axioms Examples.NativeScalar.Registry.Floating.withInfinity
#print axioms Examples.NativeScalar.Registry.Floating.infinityInstalled
#print axioms Examples.NativeScalar.Registry.Floating.edgeLimits
#print axioms Examples.NativeScalar.Registry.Floating.exceptional
#print axioms Examples.NativeScalar.Registry.Floating.noInteger
#print axioms Examples.NativeScalar.Registry.Floating.guarded
#print axioms Examples.NativeScalar.Registry.Floating.guardedReady
#print axioms Examples.NativeScalar.Registry.Floating.guardedProgram
#print axioms Examples.NativeScalar.Registry.Floating.guardedChecked
#print axioms Examples.NativeScalar.Registry.Floating.helper_bits
#print axioms Examples.NativeScalar.Registry.Floating.delivered
#print axioms Examples.NativeScalar.Registry.Floating.order
#print axioms Examples.NativeScalar.Registry.Floating.exits
#print axioms Examples.NativeScalar.Registry.Floating.runs
#print axioms Examples.NativeScalar.Registry.Floating.delivery_iff
#print axioms Examples.NativeScalar.Registry.Floating.guardedCode
#print axioms Examples.NativeScalar.Registry.Floating.guarded_exits

-- Strict scalar operands share the pure operation, including x86-64 NaNs.
#print axioms LeanC.Clight.BinaryFloat
#print axioms LeanC.Clight.BinaryFloat.source
#print axioms LeanC.Clight.BinaryFloat.term
#print axioms LeanC.Clight.BinaryFloat.value
#print axioms LeanC.Clight.BinaryFloat.agrees
#print axioms LeanC.Native.floatBinaryCode
#print axioms LeanC.Native.floatBinaryCode_type
#print axioms LeanC.Native.ScalarRunIn.floatBinary
#print axioms LeanC.Native.lower_binary_float
#print axioms LeanC.CExpr.ComputesScalar.floatBinary
#print axioms LeanC.CExpr.ComputesScalar.float_parts
#print axioms LeanC.CExpr.ComputesScalar.float_charges
#print axioms LeanC.CExpr.ComputesScalar.combineFloat
#print axioms LeanC.CExpr.ComputesScalar.floatArithmetic
#print axioms LeanC.CExpr.ComputesScalar.floatCompare
#print axioms LeanC.CExpr.ComputesScalar.floatDivide
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.large
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.largeReady
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.registry
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.registered
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.high
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.sum
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.less
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.precision
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.ready
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.admission
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.program
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.checked
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.quotient
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.unordered
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nan
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanNotInteger
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanReady
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanProgram
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanChecked
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.delivered
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanCode
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.order
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.runs
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.nanRuns
#print axioms Examples.NativeScalar.Registry.Floating.Pairs.delivery_iff

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Clight.FloatModel LeanC.CExpr.ComputesScalar

/-- Compare both common-format casts against the source charge, call
accounting, linkage and target temporary layout for arbitrary operands. -/
theorem mixed_float_operands {globals} {ctx : ScopedDraft globals} {I : Type v}
    {src dst : BinaryFloatFormat} {d : ScalarDecl} {x y : I → FloatObservation} {a b}
    (op : BinaryFloat (commonFloatFormat src dst) d)
    (l : CExpr.ComputesScalar ctx (.floating src) x a)
    (r : CExpr.ComputesScalar ctx (.floating dst) y b) (n : Nat) (p : CProgram.{v}) :
    let fmt := commonFloatFormat src dst
    let term := op.source (.cast a (.floatFormat src fmt)) (.cast b (.floatFormat dst fmt))
    let pair := combineFloat op l r
    exprTimeFn term n = exprTimeFn a n + exprTimeFn b n + 3 ∧
    exprMemFn term n = max (exprMemFn a n) (exprMemFn b n) ∧
    (pair.Prepared ↔ Nonempty I ∧ CExpr.ResourceProof (ctx.forActivation 0) term ∧
      l.Accounted ∧ r.Accounted) ∧
    (pair.Linked p ↔ l.Linked p ∧ r.Linked p) ∧
    pair.slots = l.slots ++ r.slots ∧ pair.dispatches = l.dispatches ++ r.dispatches ∧
    pair.steps = l.steps + r.steps ∧ pair.peak = max l.peak r.peak := by
  intro fmt term pair
  refine ⟨?_,(float_charges op _ _ n).2,?_,Iff.rfl,rfl,rfl,rfl,rfl⟩
  · unfold term
    erw [(float_charges op _ _ n).1]
    simp only [exprTimeFn]
    omega
  · exact ⟨fun h => ⟨h.domain,h.resources,h.accounted⟩,
      fun h => ⟨h.1,h.2.1,h.2.2⟩⟩

end LeanCPortCheck
#print axioms LeanCPortCheck.mixed_float_operands

namespace LeanCPortCheck
open LeanC LeanC.Native LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open LeanC.CExpr.ComputesScalar
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Regrouping two checked leaves and their common-format operation as
one checked expression preserves admission and the whole Clight function. -/
theorem direct_float_pair {globals} (ctx : ScopedDraft globals) {I : Type v}
    {src dst : BinaryFloatFormat} {d : ScalarDecl} {x y : I → FloatObservation}
    (op : BinaryFloat (commonFloatFormat src dst) d)
    (a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) (.floating src) x)
    (b : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) (.floating dst) y) :
    let fmt := commonFloatFormat src dst
    let l := a.floatCast fmt
    let r := b.floatCast fmt
    let whole : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) d
        (fun i => op.value (changeFormat src fmt (x i)) (changeFormat dst fmt (y i))) :=
      ⟨op.term l.term r.term,fun i => (op.agrees (l.evaluates i) (r.evaluates i)).2⟩
    let parts := combineFloat op (scalar (ctx := ctx) a) (scalar b)
    (parts.Prepared ↔ whole.Prepared (ctx.forActivation 0)) ∧
      ∀ h : parts.Prepared, h.fn = Parameters.returnExpr [] (scalarExprType d) (lowerScalarExpr whole.term) := by
  cases op <;>
    exact ⟨⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.domain,h.resources,⟨trivial,trivial⟩⟩⟩,fun _ => rfl⟩

/-- The same comparison covers arbitrary integer declarations, including
character bytes, for both floating destinations. -/
theorem direct_integer_cast {globals} (ctx : ScopedDraft globals) {I : Type v}
    {k : IntegerDecl} {x : I → Int} (dst : BinaryFloatFormat)
    (a : CheckedScalarExpr (ScopedDraft globals) (fun _ : I => fun _ => none) (.integer k) x) :
    let parts := toFloat dst (scalar (ctx := ctx) a)
    let whole := a.toFloat dst
    (parts.Prepared ↔ whole.Prepared (ctx.forActivation 0)) ∧
      ∀ h : parts.Prepared, h.fn =
        Parameters.returnExpr [] (scalarExprType (.floating dst)) (lowerScalarExpr whole.term) :=
  ⟨⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.domain,h.resources,trivial⟩⟩,fun _ => rfl⟩

/-- The integer interface recovers the old grammar for any original
integer leaf, without a client proof of the grammar test. -/
theorem direct_integer_leaf {globals} (ctx : ScopedDraft globals) {I : Type v}
    {k : IntKind} {x : I → Int}
    (a : CheckedInteger (ScopedDraft globals) (fun _ : I => fun _ => none) (.fixed k) x)
    (h : (CExpr.ComputesScalar.pure (ctx := ctx) a).Prepared) :
    ∃ b : CheckedInteger (ScopedDraft globals) (fun _ : I => fun _ => none) (.fixed k) x,
      b.term.expr = a.term.expr ∧
        h.fn = Parameters.returnExpr [] (intType k) (lowerInteger b.term.tree) :=
  h.noCalls a.term.no_calls

end LeanCPortCheck
#print axioms LeanC.CExpr.ComputesScalar.scalar
#print axioms LeanC.CExpr.ComputesScalar.literal
#print axioms LeanC.CExpr.ComputesScalar.toFloat
#print axioms LeanC.CExpr.ComputesScalar.scalar_prepared_iff
#print axioms LeanC.CExpr.ComputesScalar.Prepared.inlineReturn
#print axioms LeanC.CExpr.ComputesScalar.Prepared.scalarReturn
#print axioms LeanC.CExpr.ComputesScalar.scalarReturn_eq
#print axioms LeanC.CExpr.ComputesScalar.integerTree
#print axioms Examples.NativeScalar.Registry.Floating.Direct.prior
#print axioms Examples.NativeScalar.Registry.Floating.Direct.installed
#print axioms Examples.NativeScalar.Registry.Floating.Direct.limits
#print axioms Examples.NativeScalar.Registry.Floating.Direct.half
#print axioms Examples.NativeScalar.Registry.Floating.Direct.compareHalf
#print axioms Examples.NativeScalar.Registry.Floating.Direct.combine
#print axioms Examples.NativeScalar.Registry.Floating.Direct.seed
#print axioms Examples.NativeScalar.Registry.Floating.Direct.calling
#print axioms Examples.NativeScalar.Registry.Floating.Direct.direct
#print axioms Examples.NativeScalar.Registry.Floating.Direct.callingReady
#print axioms Examples.NativeScalar.Registry.Floating.Direct.directReady
#print axioms Examples.NativeScalar.Registry.Floating.Direct.calling_iff
#print axioms Examples.NativeScalar.Registry.Floating.Direct.direct_iff
#print axioms Examples.NativeScalar.Registry.Floating.Direct.callingProgram
#print axioms Examples.NativeScalar.Registry.Floating.Direct.directProgram
#print axioms Examples.NativeScalar.Registry.Floating.Direct.callingChecked
#print axioms Examples.NativeScalar.Registry.Floating.Direct.directChecked
#print axioms Examples.NativeScalar.Registry.Floating.Direct.callingCode
#print axioms Examples.NativeScalar.Registry.Floating.Direct.directCode
#print axioms Examples.NativeScalar.Registry.Floating.Direct.calls
#print axioms Examples.NativeScalar.Registry.Floating.Direct.callingRuns
#print axioms Examples.NativeScalar.Registry.Floating.Direct.directRuns
#print axioms Examples.NativeScalar.Registry.Floating.Direct.delivery_iff
#print axioms LeanCPortCheck.direct_float_pair
#print axioms LeanCPortCheck.direct_integer_cast
#print axioms LeanCPortCheck.direct_integer_leaf

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Native LeanC.Native.IntegerCall LeanC.Native.Parameters
open LeanC.Clight.IntegerModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- For every integer kind, reading one parameter through either
interface fixes the same prototype, original expression, admission
and complete Clight function, including its parameter frame. -/
theorem same_integer_parameter {I : Type u} (k : IntKind) (vs : I → ParamValues [k])
    (ctx : ScopedDraft (parameterTypes [k])) :
    let ds := [ScalarDecl.integer (.fixed k)]
    let vals : I → ScalarDecl.Arguments ds := fun i j =>
      match j with | ⟨0,_⟩ => vs i 0
    let original := (argument vs 0).scalar
    let mixed := CheckedScalarExpr.parameter (ds := ds) vals 0
    parameters [k] = ScalarDecl.parameters ds ∧ original.term.expr = mixed.term.expr ∧
      (original.Prepared ctx.forReturn ↔ mixed.Prepared ctx.forReturn) ∧
      ∀ h : original.Prepared ctx.forReturn, ∀ p : mixed.Prepared ctx.forReturn,
        (deliverScalar original h).val = (deliverParameters mixed p).val :=
  ⟨rfl,rfl,⟨fun h => ⟨h.resources,h.domain⟩,fun h => ⟨h.resources,h.domain⟩⟩,fun _ _ => rfl⟩

/-- A parameter can be returned unchanged at either precision. The proof
includes every payload, signed zero and subnormal. -/
theorem float_parameter_bits (fmt : BinaryFloatFormat) (bits : BitVec fmt.width)
    (xi : ExternalCalls) (g : genv) (m : mem) (n : Nat) :
    let ds := [ScalarDecl.floating fmt]
    let inputs : BitVec fmt.width → ScalarDecl.Arguments ds := fun b j =>
      match j with | ⟨0,_⟩ => b
    let b := CheckedScalarExpr.parameter (ds := ds) inputs 0
    let fn := (deliverParameters b b.prepareReturnConstant).val
    Returns standard (costsFor (Heap.stride (.floating fmt))) n xi g (.Internal fn)
      [floatValue fmt bits] m (fun tr v after => tr = E0 ∧ v = floatValue fmt bits ∧
        Mem.unchanged_on (fun p _ => Mem.valid_block m p) m after) := by
  intro ds inputs b fn k hk
  have run := (deliverParameters b b.prepareReturnConstant).property.returns bits xi g m n k hk
  have actual : actuals (frameBindings id (inputs bits) 0) = [floatValue fmt bits] := by
    change [floatValue fmt (BitVec.ofInt fmt.width (bits.toNat : Int))] = _
    rw [BitVec.ofInt_natCast,BitVec.ofNat_toNat,BitVec.setWidth_eq]
  rw [actual] at run
  apply Total.weaken run
  rintro xs last ⟨⟨v,after,done,quiet,⟨value,rep,read⟩,_,same⟩,bound⟩
  have eq : bits = value := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  exact ⟨⟨v,after,done,quiet,by rw [eq]; exact observe_float.mp read,same⟩,bound⟩

end LeanCPortCheck
#print axioms LeanC.Clight.ScalarDecl.Input
#print axioms LeanC.Clight.ScalarDecl.inputValue
#print axioms LeanC.Clight.ScalarDecl.Arguments
#print axioms LeanC.Clight.ScalarTerm.parameter
#print axioms LeanC.Clight.ScalarTerm.EvaluatesIn.parameter
#print axioms LeanC.Clight.ScalarTerm.EvaluatesIn.unique
#print axioms LeanC.Clight.CheckedInteger.inFrame
#print axioms LeanC.Clight.CheckedFloat.inFrame
#print axioms LeanC.Clight.CheckedScalarExpr.evaluates_iff
#print axioms LeanC.Clight.ScalarDecl.parameters
#print axioms LeanC.Clight.ScalarDecl.Body
#print axioms LeanC.Clight.CheckedScalarExpr.parameter
#print axioms LeanC.Clight.CheckedScalarExpr.prepareReturnConstant
#print axioms LeanC.Clight.CheckedScalarExpr.return_iff
#print axioms LeanC.Clight.CheckedScalarExpr.return_fits_iff
#print axioms LeanC.Clight.CheckedScalarExpr.return_costs
#print axioms LeanC.CVarScope.ofScalars
#print axioms LeanC.Native.scalar_expr_exact_in
#print axioms LeanC.Native.localPlace
#print axioms LeanC.Native.Parameters.Binding.input
#print axioms LeanC.Native.Parameters.Binding.input_formal
#print axioms LeanC.Native.Parameters.frameBindings
#print axioms LeanC.Native.Parameters.frameLocals
#print axioms LeanC.Native.Parameters.frameSize
#print axioms LeanC.Native.Parameters.frame_formals
#print axioms LeanC.Native.Parameters.frame_types
#print axioms LeanC.Native.Parameters.frame_names
#print axioms LeanC.Native.Parameters.frame_size
#print axioms LeanC.Native.Parameters.frame_member
#print axioms LeanC.Native.Parameters.read_input
#print axioms LeanC.Native.Parameters.scalar_signature
#print axioms LeanC.Native.Parameters.return_cast
#print axioms LeanC.Native.Parameters.scalar_frame
#print axioms LeanC.Native.IntegerCall.ParameterImplementation
#print axioms LeanC.Native.IntegerCall.deliverParameters
#print axioms LeanC.Native.IntegerCall.ParameterImplementation.returns
#print axioms LeanC.Native.IntegerCall.parameter_delivery_iff
#print axioms LeanC.Native.IntegerCall.parameter_limits
#print axioms Examples.NativeScalar.MixedFrame.decls
#print axioms Examples.NativeScalar.MixedFrame.Inputs
#print axioms Examples.NativeScalar.MixedFrame.tuple
#print axioms Examples.NativeScalar.MixedFrame.result
#print axioms Examples.NativeScalar.MixedFrame.body
#print axioms Examples.NativeScalar.MixedFrame.limits
#print axioms Examples.NativeScalar.MixedFrame.ready
#print axioms Examples.NativeScalar.MixedFrame.constant
#print axioms Examples.NativeScalar.MixedFrame.admission
#print axioms Examples.NativeScalar.MixedFrame.finite
#print axioms Examples.NativeScalar.MixedFrame.unordered
#print axioms Examples.NativeScalar.MixedFrame.delivered
#print axioms Examples.NativeScalar.MixedFrame.signature
#print axioms Examples.NativeScalar.MixedFrame.delivery_iff
#print axioms Examples.NativeScalar.MixedFrame.executes
#print axioms LeanCPortCheck.same_integer_parameter
#print axioms LeanCPortCheck.float_parameter_bits

namespace LeanCPortCheck
open LeanC LeanC.Clight LeanC.Native LeanC.Native.IntegerCall
open LeanC.Clight.IntegerModel LeanC.Clight.FloatModel LeanC.CExpr.ComputesScalar
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Binding an existing scalar observation at its declared type is
lossless for all representable inputs, including every NaN payload. -/
theorem parameter_roundtrip (d : ScalarDecl) (x : d.Input) :
    d.asInput (d.inputValue x) = x := by
  cases d with
  | integer => exact Subtype.ext (convert_preserves x.property)
  | floating fmt =>
    change BitVec fmt.width at x
    have range : InRange (floatBitsKind fmt) x.toNat := by
      cases fmt <;> exact ⟨Int.natCast_nonneg _,Int.ofNat_lt.mpr x.isLt⟩
    change BitVec.ofInt fmt.width (convertInt (floatBitsKind fmt)
      (encodeClass fmt (decodeBits fmt x.toNat))) = x
    rw [encode_decode,convert_preserves range,BitVec.ofInt_natCast,BitVec.ofNat_toNat,BitVec.setWidth_eq]

/-- Each position in the prototype reads its declared variable. There is no second numbering scheme for floating parameters. -/
theorem parameter_slot {I : Type u} (ds : List ScalarDecl) (vs : I → ScalarDecl.Arguments ds)
    (j : Fin ds.length) :
    let a := CheckedScalarExpr.parameter (ds := ds) vs j
    lowerScalarExprWith slot a.term = localPlace (tempId j.val) (scalarExprType (ds.get j)) ∧
      ∀ i, (ds.get j).asInput ((ds.get j).inputValue (vs i j)) = vs i j :=
  ⟨rfl,fun _ => parameter_roundtrip _ _⟩

/-- The call sites in a delivered entry are precisely those of its
operands, in order, followed by the call at the selected registry slot. -/
theorem mixed_call_sites {p : CProgram.{v}} {ctx : ScopedDraft ((programFuncs p).map CFunc.signature)}
    {I J : Type v} {ds : List ScalarDecl} {vs : J → ScalarDecl.Arguments ds}
    {d : ScalarDecl} {out : J → d.Value} {budget : ScopedDraft (ds.map ScalarDecl.type)}
    (pos : Nat) (b : ScalarDecl.Body ds d vs out) (ok : b.Prepared budget.forReturn)
    (args : (j : Fin ds.length) → ScalarActual ctx I (ds.get j))
    (input : I → J) (actual : ∀ i, vs (input i) = scalarOperands (ds := ds) args i)
    (found : programFindFunc p pos = some (.withParameters b ok)) :
    let use := applyParametersAt (p := p) (caller := ctx) pos b ok args input actual found
    ∀ checked : use.Prepared, directCalls checked.fn.fn_body =
      some ((List.ofFn fun j => (args j).2.2.dispatches).flatten ++ ([Static.poolId 0 pos] : List CompCert4Lean.Common.AST.ident)) := by
  intro use checked
  exact checked.call_sites

end LeanCPortCheck
#print axioms LeanC.Clight.ScalarDecl.asInput
#print axioms LeanC.Native.IntegerCall.fixedDecl
#print axioms LeanC.Native.IntegerCall.PreparedReturn
#print axioms LeanC.Native.IntegerCall.PreparedReturn.integer
#print axioms LeanC.Native.IntegerCall.PreparedReturn.scalar
#print axioms LeanC.Native.IntegerCall.PreparedReturn.cost
#print axioms LeanC.Native.IntegerCall.PreparedReturn.definition
#print axioms LeanC.Native.IntegerCall.PreparedReturn.executable
#print axioms LeanC.Native.IntegerCall.PreparedReturn.contract
#print axioms LeanC.Native.IntegerCall.PreparedReturn.fn
#print axioms LeanC.Native.IntegerCall.PreparedReturn.signature
#print axioms LeanC.Native.IntegerCall.PreparedReturn.returns
#print axioms LeanC.CFunc.withParameters
#print axioms LeanC.CFunc.Executable.parameters
#print axioms LeanC.CExpr.ComputesScalar.ScalarActual
#print axioms LeanC.CExpr.ComputesScalar.argument
#print axioms LeanC.CExpr.ComputesScalar.scalarOperands
#print axioms LeanC.CExpr.ComputesScalar.applyParametersAt
#print axioms LeanC.CExpr.ComputesScalar.applyTupleAt
#print axioms LeanC.CProgram.ScalarRegistry.appendReturn
#print axioms LeanC.CProgram.ScalarRegistry.appendParameters
#print axioms LeanC.CProgram.ScalarRegistry.parametersAdmission
#print axioms LeanC.CProgram.ScalarRegistry.registeredReturn
#print axioms LeanC.CProgram.ScalarRegistry.resolveReturn
#print axioms LeanC.CProgram.ScalarRegistry.parametersAt
#print axioms LeanC.CProgram.ScalarRegistry.appendParameters_eq
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.start
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.startReady
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.before
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.beforeReady
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.registry
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.registered
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.limits
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.seed
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.args
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.comparison
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.values
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.ready
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.admission
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.entry
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.program
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.checked
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.costs
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.delivered
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.installedBody
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.order
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.runs
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.exits
#print axioms Examples.NativeScalar.Registry.Floating.Mixed.delivery_iff
#print axioms LeanCPortCheck.parameter_roundtrip
#print axioms LeanCPortCheck.parameter_slot
#print axioms LeanCPortCheck.mixed_call_sites
#print axioms LeanC.Native.Parameters.Binding.mode
#print axioms LeanC.Native.Parameters.Binding.size
#print axioms LeanC.Native.Parameters.Binding.roundtrip
#print axioms LeanC.Native.Parameters.Frame.entry_preserves
#print axioms LeanC.Native.Parameters.Frame.read_after_store
#print axioms LeanC.Native.Parameters.Frame.release_store
#print axioms LeanC.Native.Parameters.Frame.enterBody
#print axioms LeanC.Native.Parameters.exitBody
#print axioms LeanC.Native.Parameters.Frame.storeReturns
#print axioms LeanC.Native.IntegerCall.invocationReleased
#print axioms LeanC.Native.IntegerCall.function_resolves
#print axioms LeanC.Native.IntegerCall.function_initialized
#print axioms LeanC.Native.Heap.Realizes.kept
#print axioms LeanC.Native.Heap.Agrees.kept
#print axioms LeanC.Native.Heap.WriteThrough.operations
#print axioms LeanC.Native.Heap.WriteThrough.activation
#print axioms LeanC.Native.Heap.WriteThrough.bounds
#print axioms LeanC.Native.Heap.WriteThrough.priced
#print axioms LeanC.Native.Heap.WriteThrough.prepare
#print axioms LeanC.Native.Heap.WriteThrough.prepareConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.validAfter
#print axioms LeanC.Native.Heap.WriteThrough.Effect.initialized
#print axioms LeanC.Native.Heap.WriteThrough.Effect.outside
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.assign
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.covered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.reload
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.storeReload
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.targetBounds
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.run
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.arguments
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ready
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.evaluated
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.executeArgs
#print axioms Examples.WriteThrough.ready
#print axioms Examples.WriteThrough.pair
#print axioms Examples.WriteThrough.written
#print axioms Examples.WriteThrough.permitted
#print axioms Examples.WriteThrough.admitted_iff
#print axioms Examples.WriteThrough.denied
#print axioms Examples.WriteThrough.counted_iff
#print axioms Examples.WriteThrough.underpriced
#print axioms Examples.WriteThrough.call
#print axioms Examples.WriteThrough.result
#print axioms Examples.WriteThrough.identical
#print axioms Examples.WriteThrough.return_and_reload
#print axioms LeanC.ScopedDraft.forParameters
#print axioms LeanC.Clight.ScalarDecl.fromStorage
#print axioms LeanC.Native.Parameters.Binding.storage_datum
#print axioms LeanC.Native.Parameters.Binding.argument_datum
#print axioms LeanC.Native.IntegerCall.PreparedReturn.returnsIn
#print axioms LeanC.Native.IntegerCall.PreparedReturn.call
#print axioms LeanC.Native.IntegerCall.pairImage
#print axioms LeanC.Native.IntegerCall.pair_resolves
#print axioms LeanC.Native.IntegerCall.pair_initialized
#print axioms LeanC.Native.Heap.WriteThrough.Effect.preserved
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ordered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.inputs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.operands
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.application
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.application_costs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.consume
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.consumeConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.source
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.costs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.fits_iff
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.prices
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.writer_price
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.consumer_price
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.limiting_iff
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.values
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.target
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.separate
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.symbols
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.linked
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.resolves
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.initialized
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.fromImage
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.args
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.original
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.assign
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.admitted
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.covered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.bounds
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.Execution
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.implements
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.deliver
#print axioms Examples.WriteThrough.sum
#print axioms Examples.WriteThrough.applied
#print axioms Examples.WriteThrough.nested_iff
#print axioms Examples.WriteThrough.insufficient
#print axioms Examples.WriteThrough.observations_iff
#print axioms Examples.WriteThrough.missing_consumer
#print axioms Examples.WriteThrough.nested
#print axioms Examples.WriteThrough.delivered_iff
#print axioms Examples.WriteThrough.extra_iff
#print axioms Examples.WriteThrough.answer
#print axioms Examples.WriteThrough.all_inputs
#print axioms LeanC.Native.Control.no_calls
#print axioms LeanC.Native.Heap.Pointer.no_calls
#print axioms LeanC.Native.Heap.Pointer.freshAt
#print axioms LeanC.Native.Heap.Pointer.PreparedRead.assignAt
#print axioms LeanC.Native.Heap.Pointer.emit_no_calls
#print axioms LeanC.CExpr.ComputesScalar.calls_seq
#print axioms LeanC.CExpr.ComputesScalar.calls_choose
#print axioms LeanC.CExpr.ComputesScalar.control_calls
#print axioms LeanC.Native.Heap.WriteThrough.Actuals
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.locals
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.computed
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.Valid
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.invoke
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.costs
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.read_costs
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.call_sites
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.apart
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.defined
#print axioms LeanC.Native.Heap.WriteThrough.compute
#print axioms LeanC.Native.Heap.WriteThrough.computeConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.readAfter
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.call_sites
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.usage_of_path
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.selected_usage
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.registers
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.wrap
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.saved_slot
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.Selection
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.selection
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.code
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.single_call
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.base_cost
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.dispatches
#print axioms Examples.WriteThrough.Computed.actuals
#print axioms Examples.WriteThrough.Computed.stored
#print axioms Examples.WriteThrough.Computed.ready
#print axioms Examples.WriteThrough.Computed.applied
#print axioms Examples.WriteThrough.Computed.initialized
#print axioms Examples.WriteThrough.Computed.limits
#print axioms Examples.WriteThrough.Computed.denied
#print axioms Examples.WriteThrough.Computed.stale
#print axioms Examples.WriteThrough.Computed.selected
#print axioms Examples.WriteThrough.Computed.observation_limit
#print axioms Examples.WriteThrough.Computed.delivered
#print axioms Examples.WriteThrough.Computed.available
#print axioms Examples.WriteThrough.Computed.monitored_iff
#print axioms Examples.WriteThrough.Computed.sites
#print axioms Examples.WriteThrough.Computed.all_inputs
#print axioms LeanC.Native.Heap.WriteThrough.Actuals.usage_of_path
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.againConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.resultAt
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.codeAt
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.single_call_at
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.assignAt
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.argumentAt
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.keepsReady
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.keepsSlot
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.next
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.remaining
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.known
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.observed
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.costs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.selected_usage
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.fits_iff
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.limiting_iff
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.entry
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.realize
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.fromImage
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.advance
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.arguments
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.ready
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.ordered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.beginAt
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.covered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.sequence
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.dispatches
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.targetBounds
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.run
#print axioms Examples.WriteThrough.Computed.Successive.pair
#print axioms Examples.WriteThrough.Computed.Successive.second_value
#print axioms Examples.WriteThrough.Computed.Successive.remaining
#print axioms Examples.WriteThrough.Computed.Successive.observed
#print axioms Examples.WriteThrough.Computed.Successive.limits
#print axioms Examples.WriteThrough.Computed.Successive.denied
#print axioms Examples.WriteThrough.Computed.Successive.counted_iff
#print axioms Examples.WriteThrough.Computed.Successive.underpriced
#print axioms Examples.WriteThrough.Computed.Successive.delivered
#print axioms Examples.WriteThrough.Computed.Successive.sites
#print axioms Examples.WriteThrough.Computed.Successive.available
#print axioms Examples.WriteThrough.Computed.Successive.monitored_iff
#print axioms Examples.WriteThrough.Computed.Successive.all_inputs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.term
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.work
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.stored
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.range
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.costs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.Pair
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.Pair.sequence
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.Pair.rebase
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.inputsFor
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.consumePairConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.both
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.sites
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.usage_of_operands
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.tail
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.inputs
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.consumeConstant
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.call_sites
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.selected_call_usage
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.steps
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.calls
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.Effects
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.Effects.preserved
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.entry
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Second.realize
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.ThenWrite.initialized
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.types
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.argsReady
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.ordered
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.extraCost
#print axioms LeanC.Native.Heap.WriteThrough.Prepared.Applied.same_code
#print axioms Examples.WriteThrough.Computed.selected_address
#print axioms Examples.WriteThrough.Computed.Successive.applied
#print axioms Examples.WriteThrough.Computed.Successive.saved
#print axioms Examples.WriteThrough.Computed.Successive.stale
#print axioms Examples.WriteThrough.Computed.Successive.nested_iff
#print axioms Examples.WriteThrough.Computed.Successive.selected
#print axioms Examples.WriteThrough.Computed.Successive.nested_denied
#print axioms Examples.WriteThrough.Computed.Successive.nested_counted_iff
#print axioms Examples.WriteThrough.Computed.Successive.missing_consumer
#print axioms Examples.WriteThrough.Computed.Successive.combined
#print axioms Examples.WriteThrough.Computed.Successive.combined_sites
#print axioms Examples.WriteThrough.Computed.Successive.combined_iff
#print axioms Examples.WriteThrough.Computed.Successive.combined_counted
#print axioms Examples.WriteThrough.Computed.Successive.combinedAnswer
#print axioms Examples.WriteThrough.Computed.Successive.combined_inputs
#print axioms LeanC.Clight.SelectionFrom
#print axioms LeanC.Clight.LocalSelection.field
#print axioms LeanC.Native.indirectPlace
#print axioms LeanC.Native.Heap.Pointer.loadCode
#print axioms LeanC.Native.Parameters.Binding.address
#print axioms LeanC.Native.Parameters.storeAndReturn
#print axioms LeanC.Native.Aggregate.FieldRoot.constant
#print axioms LeanC.Native.Aggregate.FieldRoot.reprice
#print axioms LeanC.Native.Aggregate.FieldRoot.resolves
#print axioms LeanC.Native.Aggregate.FieldRoot.localView
#print axioms LeanC.Native.Aggregate.FieldRoot.lowered
#print axioms LeanC.Native.Aggregate.FieldRoot.compile
#print axioms LeanC.Native.Aggregate.FieldRoot.location
#print axioms LeanC.Native.Aggregate.FieldLayout.locate_from
#print axioms LeanC.Native.Aggregate.DeclaredPath.layoutProgram
#print axioms LeanC.Native.Aggregate.DeclaredPath.visible
#print axioms LeanC.Native.Aggregate.Packed.Writer.point_eq
#print axioms LeanC.Native.Aggregate.Packed.Writer.admits
#print axioms LeanC.Native.Aggregate.Packed.Writer.view
#print axioms LeanC.Native.Aggregate.Packed.Writer.operations
#print axioms LeanC.Native.Aggregate.Packed.Writer.activation
#print axioms LeanC.Native.Aggregate.Packed.Writer.costs
#print axioms LeanC.Native.Aggregate.Packed.Writer.prepare
#print axioms LeanC.Native.Aggregate.Packed.Writer.prepareConstant
#print axioms LeanC.Native.Aggregate.Packed.Writer.priced
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.reload
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.fits_iff
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.limiting_iff
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.place
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.definition
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.location
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.calleeReturns
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.single_call
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.assign
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.covered
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.deliver
#print axioms LeanC.Native.Aggregate.Packed.Writer.Prepared.implements
#print axioms Examples.NativeComposite.selectionFrom
#print axioms Examples.PackedWriter.writer
#print axioms Examples.PackedWriter.admitted
#print axioms Examples.PackedWriter.limits_iff
#print axioms Examples.PackedWriter.observation_limit
#print axioms Examples.PackedWriter.position
#print axioms Examples.PackedWriter.answer
#print axioms Examples.PackedWriter.neighbor
#print axioms Examples.PackedWriter.calls
#print axioms Examples.PackedWriter.run
#print axioms LeanC.Native.Resource.KeepsCall
#print axioms LeanC.Native.Heap.WriteThrough.operands
#print axioms LeanC.Native.Heap.WriteThrough.invokeAt
#print axioms LeanC.Native.Heap.WriteThrough.Result
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.sound
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.calls
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.destinations
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.destination_count
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.sites
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.costs
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.attained
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.prepare
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.prepareConstant
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.fits_iff
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.limiting_iff
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.inside
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.sound
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.firstSlot
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.resultSlot
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.slots_apart
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.budget
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.peak
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Effects
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Effects.outside
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Outcome.observe
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Outcome.address
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Outcome.advance
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.definition
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.image
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.fromImage
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.assign
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.covered
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.deliver
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.occurrences
#print axioms LeanC.Native.Heap.WriteThrough.Evaluation.Admitted.implements
#print axioms Examples.WriteThrough.Effects.mark
#print axioms Examples.WriteThrough.Effects.destination
#print axioms Examples.WriteThrough.Effects.observed
#print axioms Examples.WriteThrough.Effects.lookup
#print axioms Examples.WriteThrough.Effects.fresh
#print axioms Examples.WriteThrough.Effects.load
#print axioms Examples.WriteThrough.Effects.overwrite
#print axioms Examples.WriteThrough.Effects.tree
#print axioms Examples.WriteThrough.Effects.admitted
#print axioms Examples.WriteThrough.Effects.final_reads
#print axioms Examples.WriteThrough.Effects.limits
#print axioms Examples.WriteThrough.Effects.counted
#print axioms Examples.WriteThrough.Effects.no_prior_read
#print axioms Examples.WriteThrough.Effects.cannot_reselect
#print axioms Examples.WriteThrough.Effects.missing_price
#print axioms Examples.WriteThrough.Effects.stores
#print axioms Examples.WriteThrough.Effects.overlap
#print axioms Examples.WriteThrough.Effects.occurrences
#print axioms Examples.WriteThrough.Effects.delivery_iff
#print axioms Examples.WriteThrough.Effects.counted_iff
#print axioms Examples.WriteThrough.Effects.run

#print axioms LeanC.Native.lossless_narrow_iff
#print axioms Examples.BytePromotion.clight_results
#print axioms Examples.BytePromotion.no_lossless_cast
