/- Check the assumptions of the native lowering and its allocation client. -/
import Examples.NativeShortCircuit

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
#print axioms LeanC.Native.Control.certifyFor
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
