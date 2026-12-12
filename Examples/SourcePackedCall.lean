import Examples.SourceCallStore
import LeanC.PackedCall

namespace Examples.PackedCall
open LeanC LeanC.Clight LeanC.Clight.ObjectModel LeanC.Native LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeComposite Examples.NativeUpdates Examples.NativeResources.Field Examples.MemberCall

/-- A five-bit field in a nested struct inside a union. The old carrier
and the argument are independent inputs. -/
abbrev carrierBefore (i : Input) := raw i.1
abbrev answer (i : Input) := (-low i) % 32

theorem update : selectedField.PreparedCallUpdate limits carrierBefore (.integer rhs.term)
    bindings (fun i => i.2.val) negateRef negate :=
  selectedField.prepareCallUpdateConstant carrierBefore (fun i => initialized i.1) call

theorem checked : update.resources.ThenRead :=
  update.resources.seqConstant (CExpr.constantResources selectedField.constant)

theorem plain : writeReady.resources.ThenRead :=
  writeReady.resources.seqConstant (CExpr.constantResources selectedField.constant)

theorem answer_eq (i : Input) : windowValue false 5 (-low i) = answer i := by
  change (-low i - 0).fmod 32 + 0 = _
  rw [Int.sub_zero, Int.fmod_eq_emod_of_nonneg _ (by decide), Int.add_zero]

theorem result (i : Input) :
    selectedField.observe (selectedField.updated carrierBefore (fun i => -low i) i) =
      some (answer i) := by
  rw [← answer_eq]
  exact (update.reload checked.second).read i

abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Fits (work cells : Nat) :=
  ∃ h : selectedField.PreparedCallUpdate (budget work cells) carrierBefore (.integer rhs.term)
      bindings (fun i => i.2.val) negateRef negate, h.resources.ThenRead

/-- The threshold follows from both actual expression trees. The single
parameter cell is available again once the call has returned. -/
theorem fits_iff (work cells : Nat) : Fits work cells ↔ 16 ≤ work ∧ 1 ≤ cells := by
  constructor
  · rintro ⟨_,both⟩
    exact both.accepted.2 0
  · rintro ⟨w,c⟩
    have arg : Control.Prepared (budget work cells) (.integer rhs.term) bindings
        (fun i => i.2.val) :=
      ⟨.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩,
        call.arg.domain,call.arg.defined⟩
    have invoked := IntegerCall.prepare arg negateRef negate
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have stored := selectedField.prepareCallUpdate carrierBefore update.initialized invoked
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    exact ⟨stored,stored.resources.seq
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩)
      ⟨trivial,fun _ => ⟨w,c⟩⟩⟩

end Examples.PackedCall
