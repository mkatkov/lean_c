import LeanC.AllocationConstruction
import Examples.SourcePointers

namespace Examples.NativeAdmission
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open Examples.NativeHeap (element)

abbrev Input := {x : Int // InRange .s64 x} × {x : Int // InRange .s32 x}
abbrev slots := [CInt64Type, CInt32Type, CPointerType element.type]
def bindings (i : Input) : IntegerBindings
  | 0 => some (.s64, i.1.val)
  | 1 => some (.s32, i.2.val)
  | _ => none

def count : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun i => i.1.val) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun i => i.1.property)
def reply : CheckedInteger (ScopedDraft slots) bindings (.fixed .s32) (fun i => i.2.val) :=
  .temp _ ⟨1,rfl⟩ (fun _ => rfl) (fun i => i.2.property)
def zero : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 0) := .literal .s64 0
def positive := CheckedInteger.compare .greaterThan count zero

def check := Control.land (.integer positive.term) (.integer reply.term)
def decision (i : Input) : Int := if 0 < i.1.val ∧ i.2.val ≠ 0 then 1 else 0
def tests (i : Input) : Nat := if 0 < i.1.val then 2 else 1

theorem checked (i : Input) : Control.EvalIn (bindings i) check (decision i) (tests i) := by
  have left := Control.EvalIn.checked positive i
  change Control.EvalIn _ _ (compareAt .greaterThan .s64 i.1.val 0) 0 at left
  rw [compareAt, convert_preserves i.1.property,
    convert_preserves (show InRange .s64 0 from by decide)] at left
  change Control.EvalIn _ _ (if decide (0 < i.1.val) then 1 else 0) 0 at left
  by_cases h : 0 < i.1.val
  · simp only [h, decide_true, ite_true] at left
    simp only [decision, tests, h, true_and, ite_true]
    exact .andRight left (by decide) (.checked reply i)
  · simp only [h, decide_false, Bool.false_eq_true, ite_false] at left
    simp only [decision, tests, h, false_and, ite_false]
    exact .andSkip left

def response (i : Input) : CAllocatorReply := fun _ _ => decide (i.2.val ≠ 0)
def request (i : Input) : CAllocationRequest ScalarDecl := ⟨element,i.1.val⟩

def base : CVarRef (ScopedDraft slots) (CPointerType element.type) := ⟨2,rfl⟩

theorem admission : Heap.Decision check bindings decision element (fun i => i.1.val) response := by
  refine ⟨⟨⟨⟨0,by decide⟩,⟨0,by decide⟩⟩⟩,fun i => ⟨_,checked i⟩,?_⟩
  intro i
  have range := i.1.property
  change -9223372036854775808 ≤ i.1.val ∧ i.1.val < 9223372036854775808 at range
  unfold decision Heap.Admitted response
  change _ ↔ 0 < i.1.val ∧ i.1.val.toNat * 2 ≤ 18446744073709551615 ∧ decide (i.2.val ≠ 0) = true
  simp only [decide_eq_true_eq]
  split <;> omega

abbrev requested (i : Input) := i.1.val.toNat

theorem fresh : Heap.PreparedFresh (Heap.freshLimits slots) check decision element count
    response requested id := admission.fresh count

abbrev constant := ((ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)).requiring
  (.memory MemoryComplexity_O1)

/-- An unrestricted linear capacity cannot meet a constant memory requirement. -/
theorem growing_rejected : ¬ Heap.PreparedFresh constant check decision element count
    response requested id := by
  intro q
  exact Heap.Usage.not_constant (s := Heap.Usage.freshSpace check count.term)
    (fun n => (Heap.Usage.fresh_space check count.term n).1)
    (Heap.Usage.freshWork check count.term) q.accepted.2

/-- Refused inputs can request any number of cells. Only accepted
requests have to stay within the fixed bound of 32. -/
abbrev Capped := {i : Input // i.2.val ≠ 0 → i.1.val ≤ 32}

def cappedCount : CheckedInteger (ScopedDraft slots) (fun i : Capped => bindings i.val)
    (.fixed .s64) (fun i => i.val.1.val) :=
  ⟨count.term,fun i => count.evaluates i.val⟩

theorem capped : Heap.PreparedFresh constant check (fun i : Capped => decision i.val)
    element cappedCount (fun i => response i.val) (fun i => requested i.val) (fun _ => 32) := by
  have gate : Heap.Decision check (fun i : Capped => bindings i.val) (fun i => decision i.val)
      element (fun i => i.val.1.val) (fun i => response i.val) :=
    ⟨⟨⟨⟨⟨1,by decide⟩,⟨1,by decide⟩⟩,by decide⟩⟩,
      fun i => admission.run i.val,fun i => admission.decides i.val⟩
  apply gate.prepareFresh constant cappedCount _ (fun _ => 32) _ (by exact sourceCosts)
  intro i
  change (if decision i.val = 0 then 0 else i.val.1.val.toNat) ≤ 32
  split
  · exact Nat.zero_le _
  · rename_i on
    have yes : i.val.2.val ≠ 0 := of_decide_eq_true ((gate.decides i).mp on).2.2
    have le := i.property yes
    omega

theorem release : Heap.PreparedRelease constant base := Heap.prepareRelease constant base

end Examples.NativeAdmission

namespace Examples.NativeResize
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open Examples.NativeHeap (element)
open Examples.NativeAdmission (slots Input bindings check decision count response admission requested base)

def old : CheckedInteger (ScopedDraft slots) bindings (.fixed .s64) (fun _ => 1) := .literal .s64 1

theorem resize : Heap.PreparedResize (Heap.resizeLimits slots) check decision base old element count
    response requested id :=
  admission.resize base old count (fun _ => Examples.NativeHeap.prepared ⟨1,by decide⟩)

theorem growing_rejected :
    ¬ Heap.PreparedResize (Examples.NativeAdmission.constant) check decision base old element count
      response requested id := by
  intro q
  exact Heap.Usage.not_constant (s := Heap.Usage.resizeSpace check old.term count.term)
    (fun n => (Heap.Usage.resize_space check old.term count.term n).1)
    (Heap.Usage.resizeWork check old.term count.term element) q.accepted.2

end Examples.NativeResize
