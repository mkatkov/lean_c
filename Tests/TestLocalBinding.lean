import LeanC.Contract.Binding
import LeanC.Program

namespace LeanC.LocalBinding
namespace Body
variable {gs ts : List Type} {α β : Type} [IsCType α] [IsCType β] (b : Body gs ts α β)

def limitsAt (sizes : Nat → Prop) (t m : Nat) : SourceRequirement :=
  fun w s => ∀ n, sizes n → w.val n ≤ t ∧ s.val n ≤ m

/-- The full activation dominates each operand. A joint requirement
can use that fact when it accepts every smaller charge. Keep additional
requirements individually, both with and without the enclosing return. -/
theorem paidOf {ctx : ScopedDraft (Scope gs ts)}
    (enough : ∀ (w : StepCost) (s : CellCost),
      (∀ n, w.val n ≤ b.work.val n ∧ s.val n ≤ b.cells.val n) → ctx.requiresCost w s)
    (one : (ctx.forActivation ts.length).requiresResources (b.first.operationCharges none))
    (two : (ctx.forActivation ts.length).requiresResources (b.second.operationCharges none))
    (both : (ctx.forActivation ts.length).requiresResources (b.first.seqCharges b.second)) :
    b.more.count = 0 → b.Paid ctx := by
  intro short
  rcases b with ⟨params,first,more,second⟩
  cases more
  case save e size rest =>
    change 1 + rest.count = 0 at short
    omega
  let b := Body.mk params first .done second
  change ∀ w : StepCost, ∀ s : CellCost,
    (∀ n, w.val n ≤ (returnTime (b.first.seqWork b.second)).val n ∧
      s.val n ≤ (b.first.seqCells b.second).val n + 1 + ts.length) → _ at enough
  have part (w : StepCost) (s : CellCost)
      (sub : ∀ n, w.val n ≤ (b.first.seqWork b.second).val n ∧
        s.val n ≤ (b.first.seqCells b.second).val n) :
      ((ctx.forActivation ts.length).keeping 1).requiresCost w s := by
    refine ⟨⟨enough _ _ ?_,enough _ _ ?_⟩,enough _ _ ?_,enough _ _ ?_⟩
    all_goals
      intro n
      obtain ⟨a,d⟩ := sub n
      have ret (t : StepCost) : (returnTime t).val n = t.val n + 1 := rfl
      simp only [ret]
      constructor <;> omega
  apply pair_iff.mpr
  exact ⟨.derive (part _ _ (fun _ => ⟨Nat.le_add_right _ _,Nat.le_max_left _ _⟩)) one,
    CExpr.ResourceProof.derive (part _ _ (fun _ => ⟨Nat.le_add_left _ _,Nat.le_max_right _ _⟩)) two,
    part _ _ (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩),both⟩

theorem paidAt {sizes : Nat → Prop} {t m : Nat} {ctx : ScopedDraft (Scope gs ts)}
    (limit : ctx.requiresCost = fun w s => True ∧ limitsAt sizes t m w s)
    (fit : limitsAt sizes t m b.work b.cells)
    (one : (ctx.forActivation ts.length).requiresResources (b.first.operationCharges none))
    (two : (ctx.forActivation ts.length).requiresResources (b.second.operationCharges none))
    (both : (ctx.forActivation ts.length).requiresResources (b.first.seqCharges b.second))
    (short : b.more.count = 0 := by rfl) : b.Paid ctx := by
  refine b.paidOf ?_ one two both short
  intro w s bound
  rw [limit]
  exact ⟨trivial,fun n h =>
    ⟨Nat.le_trans (bound n).1 (fit n h).1,Nat.le_trans (bound n).2 (fit n h).2⟩⟩

end Body

end LeanC.LocalBinding
