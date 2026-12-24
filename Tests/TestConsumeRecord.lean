import LeanC.Contract.ConsumeRecord
import Tests.TestArgumentBinding

namespace Tests.ConsumeRecord
open LeanC LeanC.Native.Heap LeanC.LibcScan LeanC.ConsumeRecord
open LeanC.LibcDifference Tests.ArgumentBinding

def allBytes : Bytes 3 := fun i => if i.val = 0 then 7 else 3
theorem entire : Slice data original 0 allBytes :=
  ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ | ⟨2,_⟩ => rfl⟩

def shifted := (movePlan valid entire 0).final
def compacted := (clearPlan entire 0 shifted).final

theorem prefixRemoved : Post data original 0 allBytes 7 2 compacted :=
  hit valid entire (i := 0) (by decide +kernel) (mid := shifted) rfl rfl

theorem bytes :
    compacted original.id 0 = some 3 ∧ compacted original.id 1 = some 3 ∧
    compacted original.id 2 = some 0 ∧ compacted other.id 2 = none :=
  ⟨rfl,rfl,rfl,prefixRemoved.frame other.id 2 (.inl (by decide))⟩

theorem absent : Post data original 0 allBytes 42 3 data :=
  miss valid entire (by decide +kernel)

theorem empty : Post data original 3 (n := 0) Fin.elim0 7 0 data :=
  miss valid emptySlice (by decide +kernel)

/-- No move iterations when the match ends the slice. The byte after
the slice survives even though it contains the same delimiter. -/
theorem endsAtMatch :
    let mid := (movePlan valid frontSlice 1).final
    let after := (clearPlan frontSlice 1 mid).final
    Post data original 0 front 3 0 after ∧ after original.id 0 = some 0 ∧
      after original.id 1 = some 0 ∧ after original.id 2 = some 3 := by
  intro mid after
  exact ⟨hit valid frontSlice (i := 1) (by decide +kernel) (mid := mid) rfl rfl,rfl,rfl,rfl⟩

theorem subSlice :
    let mid := (movePlan valid backSlice 0).final
    let after := (clearPlan backSlice 0 mid).final
    Post data original 1 back 3 1 after ∧ after original.id 0 = some 7 ∧
      after original.id 1 = some 3 ∧ after original.id 2 = some 0 := by
  intro mid after
  exact ⟨hit valid backSlice (i := 0) (by decide +kernel) (mid := mid) rfl rfl,rfl,rfl,rfl⟩

theorem laterMatchRejected (after : Contents) : ¬ Post data original 0 allBytes 3 0 after := by
  intro post
  have bad := (post.length_iff 2).mp rfl
  have correct : memchr allBytes 3 = some 1 := by decide +kernel
  rw [correct] at bad
  exact (by decide : (1 : Fin 3) ≠ 2) (Option.some.inj bad)

theorem skippedClearRejected : ¬ Post data original 0 allBytes 7 2 shifted := by
  intro post
  have bad := post.contents.2 2
  rw [show memchr allBytes 7 = some 0 by decide +kernel] at bad
  exact (by decide : (3 : Int) ≠ 0) (Option.some.inj bad)

/-- Applying the clear to the original heap loses the move's first store. -/
theorem staleClearRejected :
    ¬ Post data original 0 allBytes 7 2 (clearPlan entire 0 data).final := by
  intro post
  have bad := post.contents.2 0
  rw [show memchr allBytes 7 = some 0 by decide +kernel] at bad
  exact (by decide : (7 : Int) ≠ 3) (Option.some.inj bad)

end Tests.ConsumeRecord
