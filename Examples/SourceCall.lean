import Examples.SourceArrayField
import LeanC.CallIndex

namespace Examples.SourceCall
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Aggregate LeanC.Native.IntegerCall
open Examples.NativeArrayField

def reverseRef : Callee slots .u8 .s64 := ⟨2,rfl⟩

def clipped (i : Input) : Int := (index i).val
def reversed (i : Input) : Fin 3 := ⟨2 - (index i).val,by omega⟩

/-- Pass a guarded I32 through a U8 parameter and return a signed I64. -/
def arg : Body .u8 .u8 clipped (fun i => convertInt .u8 (clipped i)) :=
  .temp _ ⟨0,rfl⟩ (fun _ => rfl) (fun _ => convert_range _ _)

def reverseBody : Body .u8 .s64 clipped (fun i => (reversed i).val) := by
  let diff := CheckedInteger.ring .differenceOp (.literal .s64 2) arg (by
    intro i _
    unfold clipped
    generalize index i = j
    revert j
    decide)
  refine ⟨diff.term,fun i => ?_⟩
  have run := diff.evaluates i
  have same : CheckedInteger.arithmeticResult .s64
      (CheckedInteger.mathResult .differenceOp .s64 2 (convertInt .u8 (clipped i))) =
      (reversed i).val := by
    simp only [clipped,reversed]
    generalize index i = j
    revert j
    decide
  rw [← same]
  exact run

theorem callReady : Prepared limits guardIndex bindings clipped reverseRef reverseBody :=
  prepareConstant guardIndex (fun i => ⟨_,selected i⟩) reverseRef reverseBody

theorem ready (vs : Values) :
    selectedArray.PreparedCall limits (fun _ j => some (data vs j)) guardIndex
      bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i)) :=
  selectedArray.prepareCallConstant callReady (fun _ => rfl) (ArrayAccess.reads (fun _ => data_valid vs))


abbrev budget (work cells : Nat) :=
  (ScopedDraft.empty slots).requiring (fun t m => ∀ n, t.val n ≤ work ∧ m.val n ≤ cells)

abbrev Allowed (vs : Values) (work cells : Nat) :=
  selectedArray.PreparedCall (budget work cells) (fun _ j => some (data vs j)) guardIndex
    bindings clipped reverseRef reverseBody reversed (fun i => data vs (reversed i))

theorem fits_iff (vs : Values) (work cells : Nat) :
    Allowed vs work cells ↔ 18 ≤ work ∧ 1 ≤ cells := by
  constructor
  · intro h
    exact h.resources.accepted.2 0
  · rintro ⟨w,c⟩
    refine ⟨⟨⟨.derive ⟨trivial,fun _ => ⟨?_,?_⟩⟩,inferInstance,fun i => ⟨_,selected i⟩⟩,
      .derive ⟨trivial,fun _ => ⟨?_,c⟩⟩⟩,fun _ => rfl,(ready vs).read,
      .derive ⟨trivial,fun _ => ⟨w,c⟩⟩⟩
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w
    · exact Nat.zero_le _
    · exact Nat.le_trans (by exact Nat.le_of_ble_eq_true rfl) w

end Examples.SourceCall
