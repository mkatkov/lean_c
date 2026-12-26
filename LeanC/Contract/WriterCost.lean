import LeanC.Contract.MemoryWriter

/-! Joint complexity of the actual writer activations. All three
formals are live while the body runs. The return has its own step. -/
namespace LeanC.MemoryWriter
open LeanC.ByteTransfer

def linear (scope : List Type) :=
  (ScopedDraft.empty scope).requiring
    (SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1)

private theorem bodyCap (op : MemoryWriter) (n : Nat) :
    op.bodyWork.val n ≤ 6 + n * 25 ∧ op.bodyCells.val n ≤ 2 := by
  cases op with
  | fill =>
    rw [MemoryWriter.bodyWork,MemoryWriter.bodyCells,IterationCost.work_eq,IterationCost.cells_eq]
    change 2 + n*9 ≤ _ ∧ 1 + (if n = 0 then 0 else 0) ≤ 2
    split <;> omega
  | copy =>
    rw [MemoryWriter.bodyWork,MemoryWriter.bodyCells,IterationCost.work_eq,IterationCost.cells_eq]
    change 2 + n*11 ≤ _ ∧ 1 + (if n = 0 then 0 else 0) ≤ 2
    split <;> omega
  | move => exact LeanC.MoveDirection.bounds n

theorem cap (op : MemoryWriter) (n : Nat) :
    op.work.val n ≤ 7 + 25*n ∧ op.cells.val n ≤ 5 := by
  have := bodyCap op n
  have slots : op.formals.length = 3 := by cases op <;> rfl
  change op.bodyWork.val n + 1 ≤ _ ∧ op.bodyCells.val n + op.formals.length ≤ _
  omega

theorem complexity (op : MemoryWriter) :
    SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1 op.work op.cells := by
  refine ⟨⟨32,0,fun n _ => ?_⟩,BigO.const_le_one _ (K := 5) (fun n => (cap op n).2)⟩
  change op.work.val n ≤ 32 * max (n^1) 1
  have := (cap op n).1
  rw [Nat.pow_one]
  omega

theorem transferAdmitted (b : Bool) (n : Nat) :
    IterationCost.Admitted (linear ByteOffset.scope) (ByteOffset.dst b) (ByteOffset.src b) n := by
  apply IterationCost.Admitted.linear
  · exact ⟨fun _ => .derive trivial,trivial,trivial⟩
  · exact ⟨BigO.const_le_one _ (K := if b then 15 else 9)
      (fun _ => by cases b <;> exact Nat.le_refl _),
      BigO.const_le_one _ (K := 0) (fun _ => by cases b <;> exact Nat.le_refl _)⟩

theorem fillAdmitted (n : Nat) :
    IterationCost.Admitted (linear LibcBuffer.scope) fillDst LibcMemchr.needle.expr n := by
  apply IterationCost.Admitted.linear
  · exact ⟨fun _ => .derive trivial,trivial,trivial⟩
  · exact ⟨BigO.const_le_one _ (K := 7) (fun _ => Nat.le_refl _),
      BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)⟩

theorem moveAdmitted (n : Nat) : MoveDirection.Admitted (linear ByteOffset.scope) n := by
  refine ⟨⟨fun _ => .derive ⟨trivial,?_,?_⟩,⟨trivial,?_⟩,trivial⟩,
    fun b => transferAdmitted b n,⟨trivial,MoveDirection.complexity⟩,trivial⟩
  · exact BigO.trans (BigO.const_le_one _ (K := 5) (fun _ => Nat.le_refl _)) (bigO_one_le_poly 1)
  · exact BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)
  · apply SourceRequirement.downward MoveDirection.complexity
    intro k
    exact ⟨Nat.le_add_right _ _,Nat.le_trans (Nat.le_max_left _ _) (Nat.le_add_right _ _)⟩

theorem linearReady (op : MemoryWriter) : op.Ready (fun _ => linear op.scope) := by
  refine ⟨?_,fun _ => ⟨⟨trivial,complexity op⟩,trivial⟩⟩
  cases op with
  | fill => exact fillAdmitted
  | copy => exact transferAdmitted false
  | move => exact moveAdmitted

end LeanC.MemoryWriter
