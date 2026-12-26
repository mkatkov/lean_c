import LeanC.Contract.WriterCost
import LeanC.Traversal

/-! Pure source admission of memory readers. The same proof supplies
both registry construction and clients using the published relation. -/
namespace LeanC.MemoryLibrary
open LeanC.BoundedScan
open LeanC.MemoryWriter (linear)

def requirement := SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1

theorem classify {t : StepCost} {s : CellCost}
    (bound : ∀ n, t.val n ≤ 16+25*n ∧ s.val n ≤ 5) : requirement t s := by
  refine ⟨⟨41,0,fun n _ => ?_⟩,BigO.const_le_one _ (K := 5) (fun n => (bound n).2)⟩
  change t.val n ≤ 41 * max (n ^ 1) 1
  rw [Nat.pow_one]
  have := (bound n).1
  omega

private theorem scanCap (op : Traversal) (n : Nat) :
    (scanWork op.expr).val n ≤ 3 + n*12 ∧ (scanCells op.expr).val n ≤ 1 :=
  ⟨Nat.add_le_add_left (forNTimeAux_le (body := fun _ => iterWork op.expr) (K := 12)
    (fun _ _ => by cases op; exact (by decide : 10 ≤ 12); exact Nat.le_refl _) n n) 3,
   Nat.add_le_add_left (forNMemAux_le (body := fun _ => iterCells op.expr) (K := 0)
    (fun _ _ => by cases op <;> exact Nat.le_refl _) n n) 1⟩

theorem traversalCap (op : Traversal) (n : Nat) :
    op.work.val n ≤ 7+25*n ∧ op.cells.val n ≤ 5 := by
  have := scanCap op n
  have saved : op.saved ≤ 1 := by cases op <;> decide
  have arity : op.formals.length = 3 := by cases op <;> rfl
  change (scanWork op.expr).val n + 1 ≤ _ ∧ (scanCells op.expr).val n + op.saved + op.formals.length ≤ _
  omega

private theorem admissible (op : Traversal) {t : StepCost} {s : CellCost}
    (bound : ∀ n, t.val n ≤ 12+25*n ∧ s.val n ≤ 1) :
    (op.context (linear op.scope)).requiresCost t s := by
  have yes (a b : Nat) (u : a ≤ 1) (v : b ≤ 4) :
      (linear op.scope).requiresCost ⟨fun n => t.val n + a⟩ ⟨fun n => s.val n + b⟩ :=
    ⟨trivial,classify (fun n => by have := bound n; dsimp; omega)⟩
  cases op with
  | search => exact ⟨yes 0 0 (by decide) (by decide),yes 1 3 (by decide) (by decide)⟩
  | compare =>
    exact ⟨⟨yes 0 0 (by decide) (by decide),yes 1 3 (by decide) (by decide)⟩,
      yes 0 1 (by decide) (by decide),yes 1 4 (by decide) (by decide)⟩

theorem readReady (op : Traversal) : op.Ready (fun _ => linear op.scope) := by
  intro n
  refine ⟨fun _ => .derive ?_ ?_,admissible op (fun k => ?_),?_⟩
  · apply (ScopedDraft.standardAdmits_iff _ _).mpr
    apply admissible
    intro k
    cases op
    · change 7 ≤ _ ∧ 0 ≤ 1
      omega
    · change 9 ≤ _ ∧ 0 ≤ 1
      omega
  · cases op <;> exact ⟨trivial,trivial⟩
  · have := scanCap op k
    omega
  · cases op <;> exact ⟨trivial,trivial⟩

end LeanC.MemoryLibrary
