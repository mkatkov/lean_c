import Examples.SourceCallStore
import LeanC.DoubleCallStore

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.IntegerCall
open LeanC.Native.Heap.Pointer

namespace Examples.DoubleCall
open Examples.NativeHeap Examples.NativeOffset Examples.HeapCall

/-- The two functions return n and -n. Both branches of the construction
reuse the same source contracts. -/
theorem pair : Together endAddress.call backToStart.call :=
  endAddress.call.together backToStart.call

theorem sum : pair.Binary (.ring .sumOp rfl) (fun _ => 0) := by
  apply pair.binaryConstant
  intro i
  change ringAt .sumOp .s64 i.val (-i.val) = some 0
  rw [ringAt,convert_preserves (show InRange .s64 i.val from (param.evaluates i).range),
    convert_preserves (show InRange .s64 (-i.val) from (negate.evaluates i).range)]
  change finishInt .s64 (i.val + -i.val) = some 0
  rw [Int.add_right_neg]
  rfl

theorem differentBodies : ¬ Compatible negateRef param negateRef negate := by
  rintro (ne | ⟨_,_,eq,_⟩)
  · exact ne rfl
  · cases eq

theorem store : backToStart.StoreCall unknown endAddress.call :=
  backToStart.prepareStoreCallConstant pair writeFirst.valid

theorem shared : backToStart.StoreCall unknown backToStart.call :=
  backToStart.prepareStoreCallConstant (backToStart.call.together backToStart.call) writeFirst.valid

theorem both : store.resources.ThenRead :=
  store.resources.seqConstant again.second

theorem saved (i : Input) :
    Heap.write (unknown i) (handle i) (first i) (convertInt .u16 i.val)
      (handle i).id (first i).val = some (convertInt .u16 i.val) :=
  (store.reload both.second).known i


abbrev Fits (work cells : Nat) :=
  ∃ h : CallOffset (budget work cells) past handle (fun _ => 0) (fun n => n.val.toNat)
      (fun n => (first n).val) (.integer count.term) bindings (fun n => n.val) negateRef negate,
    ∃ value : IntegerCall.Prepared (budget work cells) (.integer count.term) bindings
        (fun n => n.val) lengthRef param,
      ∃ op : h.StoreCall unknown value, op.resources.ThenRead

/-- The store costs 19, the reload 12. Each of the three calls frees
its parameter before the next call. The existing heap is an input. -/
theorem fits_iff (work cells : Nat) : Fits work cells ↔ 31 ≤ work ∧ 1 ≤ cells := by
  constructor
  · rintro ⟨_,_,_,checked⟩
    exact checked.accepted.2 0
  · rintro ⟨w,c⟩
    have arg : Control.Prepared (budget work cells) (.integer count.term) bindings
        (fun n => n.val) :=
      ⟨.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,Nat.zero_le _⟩⟩,
        call.arg.domain,call.arg.defined⟩
    have data := IntegerCall.prepare arg lengthRef param
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have offset := IntegerCall.prepare arg negateRef negate
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have dest := CallOffset.prepare pastReady.defined offset backToStart.step backToStart.inside
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (Nat.le_of_ble_eq_true rfl) w,c⟩⟩)
    have put := dest.prepareStoreCall (data.together offset) writeFirst.valid
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 19 ≤ 31 by decide) w,c⟩⟩)
    exact ⟨dest,data,put,put.resources.seq
      (.derive ⟨trivial,fun _ => ⟨Nat.le_trans (show 12 ≤ 31 by decide) w,c⟩⟩)
      ⟨trivial,fun _ => ⟨w,c⟩⟩⟩

end Examples.DoubleCall
