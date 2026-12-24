import LeanC.Contract.ByteTransfer
import Tests.TestArgumentBinding

/-! The same initial heap contains [7,3,3], a second allocation with an
unknown third byte, and a twin. Transfer evidence uses the live references. -/
namespace Tests.ByteTransfer
open LeanC LeanC.ByteTransfer LeanC.Native.Heap LeanC.LibcDifference
open Tests.ArgumentBinding

def right := move original 1 (by decide) valid frontSlice
def left := move original 0 (by decide) valid backSlice
def between := copy other 0 (by decide) valid frontSlice (Or.inl (by decide))
def allOnes := ByteTransfer.fill data other 1 2 (by decide) (-1)

theorem overlap : ¬ Disjoint original 1 original 0 2 ∧
    ¬ SafeOrder original 1 original 0 2 false ∧
    SafeOrder original 1 original 0 2 true := by
  refine ⟨?_,fun bad => ?_,move_safe original 1 original 0 2⟩
  · unfold Disjoint
    decide
  · have wrong : true = false := forward_iff.mp bad
    contradiction

/-- A forward copy of the first two bytes to positions 1 and 2 would
read 7 for its second store. The required snapshot contains 3 there. -/
theorem forwardCorrupts :
    let changed := write data original ⟨1,by decide⟩ 7
    read? data original 0 = some 7 ∧ read? changed original 1 = some 7 ∧
      (write changed original ⟨2,by decide⟩ 7) original.id 2 ≠ right.final original.id 2 := by
  decide +kernel

theorem rightward :
    right.backward = true ∧
    right.event ⟨0,by decide⟩ = ((original.id,2),3) ∧
    right.event ⟨1,by decide⟩ = ((original.id,1),7) ∧
    right.final original.id 0 = some 7 ∧ right.final original.id 1 = some 7 ∧
    right.final original.id 2 = some 3 :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

theorem leftward :
    left.backward = false ∧ left.event ⟨0,by decide⟩ = ((original.id,0),3) ∧
      left.event ⟨1,by decide⟩ = ((original.id,1),3) ∧
      left.final original.id 0 = some 3 ∧ left.final original.id 1 = some 3 ∧
      left.final original.id 2 = some 3 :=
  ⟨rfl,rfl,rfl,rfl,rfl,rfl⟩

/-- No previous read of the destination is needed. Conversion of -1 to
unsigned byte is part of the fill semantics. -/
theorem initialized :
    data other.id 2 = none ∧ allOnes.final other.id 2 = some 255 ∧
    allOnes.final other.id 0 = data other.id 0 ∧
    allOnes.final original.id 1 = data original.id 1 :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem otherAllocation :
    between.final other.id 0 = some 7 ∧ between.final other.id 1 = some 3 ∧
    between.final other.id 2 = none ∧ between.final original.id 0 = some 7 :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem selfMove :
    let same := move original 0 (by decide) valid frontSlice
    same.backward = false ∧ same.final = data := by
  intro same
  refine ⟨rfl,?_⟩
  funext g j
  unfold Plan.final
  split
  · rename_i inside
    have sameId := inside.1
    subst g
    have pos := inside.2.2
    have cases : j = 0 ∨ j = 1 := by omega
    rcases cases with rfl | rfl <;> rfl
  · rfl

theorem emptyAtEnd :
    let p := move original 3 (by decide) valid emptySlice
    p.final = data ∧ ¬ ∃ i, (p.event i).1 = (original.id,3) := by
  intro p
  exact ⟨(p.end_eq (p.initial valid)).symm,fun ⟨i,_⟩ => Fin.elim0 i⟩

end Tests.ByteTransfer
