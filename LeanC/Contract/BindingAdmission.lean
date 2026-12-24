import LeanC.Contract.Binding

/-! A sufficient admission rule when a whole bound covers the parts.
For other requirements, Body.Paid keeps each individual obligation. -/
namespace LeanC.LocalBinding
open LeanC.CExpr

/-- This law is required on the actual context, including the return.
A resource which permits only certain totals may lack this property. -/
def IncludesParts {base : List Type} (ctx : ScopedDraft base) : Prop :=
  ∀ l r : SourceCosts, ctx.requiresResources (SourceCosts.seq l r) →
    ctx.requiresResources l ∧ ctx.requiresResources r

namespace Locals
variable {base s t : List Type} {β : Type} [IsCType β]

theorem admittedOf (p : Locals s t) (z : CExpr (ScopedDraft t) β)
    {ctx : ScopedDraft base} (parts : IncludesParts ctx)
    (enough : ∀ (w : StepCost) (m : CellCost),
      (∀ n, w.val n ≤ (p.work (z.resource CExpr.work)).val n ∧
        m.val n ≤ (p.cells (z.resource scratch)).val n) → ctx.requiresCost w m)
    (paid : ctx.requiresResources (p.bill z)) :
    p.Admitted ctx z := by
  induction p with
  | done =>
    exact CExpr.ResourceProof.derive (enough _ _ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩)) paid
  | save e size rest ih =>
    obtain ⟨head,tail⟩ := parts (e.operationCharges none) (rest.bill z) paid
    refine ⟨.derive (enough _ _ (fun _ => ⟨Nat.le_add_right _ _,Nat.le_max_left _ _⟩)) head,
      ih z ?_ tail,enough _ _ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩),paid⟩
    intro w m bound
    exact enough _ _ (fun n => ⟨Nat.le_trans (bound n).1 (Nat.le_add_left _ _),
      Nat.le_trans (bound n).2 (Nat.le_max_right _ _)⟩)

end Locals

namespace Body
variable {gs ts : List Type} {α β : Type} [IsCType α] [IsCType β] (b : Body gs ts α β)

/-- Include all saved cells and the formal frame before checking the
joint requirement. The input-size map at each occurrence is unchanged. -/
theorem paidOfWhole {ctx : ScopedDraft (Scope gs ts)}
    (enough : ∀ (w : StepCost) (m : CellCost),
      (∀ n, w.val n ≤ b.work.val n ∧ m.val n ≤ b.cells.val n) → ctx.requiresCost w m)
    (parts : IncludesParts (b.context ctx))
    (additional : (b.context ctx).requiresResources b.blockCharges) :
    b.Paid ctx := by
  have part (w : StepCost) (m : CellCost)
      (sub : ∀ n, w.val n ≤ b.blockWork.val n ∧ m.val n ≤ b.blockCells.val n) :
      (b.context ctx).requiresCost w m := by
    refine ⟨⟨enough _ _ ?_,enough _ _ ?_⟩,enough _ _ ?_,enough _ _ ?_⟩
    all_goals
      intro n
      obtain ⟨a,d⟩ := sub n
      have ret (t : StepCost) : (returnTime t).val n = t.val n + 1 := rfl
      simp only [work,cells,ret]
      constructor <;> omega
  obtain ⟨head,tail⟩ := parts (b.first.operationCharges none) (b.more.bill b.second) additional
  refine ⟨.derive (part _ _ (fun _ => ⟨Nat.le_add_right _ _,Nat.le_max_left _ _⟩)) head,
    b.more.admittedOf b.second parts ?_ tail,
    part _ _ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩),additional⟩
  intro w m bound
  exact part _ _ (fun n => ⟨Nat.le_trans (bound n).1 (Nat.le_add_left _ _),
    Nat.le_trans (bound n).2 (Nat.le_max_right _ _)⟩)

end Body
end LeanC.LocalBinding
