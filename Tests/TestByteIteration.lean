import LeanC.Contract.ByteIteration
import Tests.TestByteTransfer

namespace Tests.ByteIteration
open LeanC LeanC.Contracts LeanC.IterationCost LeanC.ByteTransfer
open Tests.ArgumentBinding Tests.ByteTransfer

def linear (scope : List Type) :=
  (ScopedDraft.empty scope).requiring
    (SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1)

theorem admitted (backward : Bool) (n : Nat) :
    Admitted (linear ByteOffset.scope) (ByteOffset.dst backward) (ByteOffset.src backward) n := by
  apply Admitted.linear
  · exact ⟨fun _ => .derive trivial,trivial,trivial⟩
  · exact ⟨BigO.const_le_one _ (K := if backward then 15 else 9)
      (fun k => by cases backward <;> exact Nat.le_refl _),
      BigO.const_le_one _ (K := 0) (fun k => by cases backward <;> exact Nat.le_refl _)⟩

theorem fillPaid (n : Nat) :
    Admitted (linear LibcBuffer.scope) fillDst LibcMemchr.needle.expr n := by
  apply Admitted.linear
  · exact ⟨fun _ => .derive trivial,trivial,trivial⟩
  · exact ⟨BigO.const_le_one _ (K := 7) (fun _ => Nat.le_refl _),
      BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)⟩

theorem reverseRun :
    Iteration.Steps (copyBody original 1 original 0 2 true) 0 data right.final
      [((original.id,2),3),((original.id,1),7)] :=
  Checked.execute right (checkCopy (by decide) valid frontSlice
    (move_safe original 1 original 0 2) (admitted _ _)) valid

theorem disjointRun :
    Iteration.Steps (copyBody other 0 original 0 2 false) 0 data between.final
      [((other.id,0),7),((other.id,1),3)] :=
  Checked.execute between (checkCopy (by decide) valid frontSlice
    (Disjoint.safe (Or.inl (by decide)) false) (admitted _ _)) valid

theorem fillRun :
    Iteration.Steps (fillBody other 1 2 (-1)) 0 data allOnes.final
      [((other.id,1),255),((other.id,2),255)] :=
  Checked.execute allOnes (checkFill (by decide) (by decide) (fillPaid _)) valid

theorem emptyRun : Iteration.Steps (fillBody original 3 0 7) 0 data data [] := by
  let p := ByteTransfer.fill data original 3 0 (by decide) 7
  have eq : p.final = data := by
    funext g j
    simp [Plan.final]
  have run := Checked.execute p (checkFill (by decide) (by decide) (fillPaid _)) valid
  rwa [eq,List.ofFn_zero] at run

/-- A forward budget only covers 24 steps. Reading both operands in
reverse requires two extra subtractions per offset and the live count. -/
theorem rejectForwardPrice : ¬ Admitted ((linear ByteOffset.scope).requiring
    (fun t _ => t.val 2 ≤ 24)) (ByteOffset.dst true) (ByteOffset.src true) 2 :=
  fun h => (by decide : ¬ 36 ≤ 24) h.accepted.2

end Tests.ByteIteration
