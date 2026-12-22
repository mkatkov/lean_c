import LeanC.CostSpec

/-! Compare two cost functions measured at the same sizes. The implementation
proof supplies a pointwise bound in the target units. No target semantics or
new source charges are needed to transport a growth bound. -/
namespace TestCostTransport
open LeanC

/-- Exactly when every source growth bound transfers. LeanC's BigO
compares against at least one, so this also covers zero source work. -/
theorem growth_iff (source target : Nat → Nat) :
    (∀ g, BigO source g → BigO target g) ↔
    ∃ a b : Nat, ∀ n, target n ≤ a * source n + b := by
  constructor
  · intro transfer
    obtain ⟨k,h⟩ := (transfer source (BigO.refl _)).uniform
    refine ⟨k,k,fun n => Nat.le_trans (h n) ?_⟩
    rw [← Nat.mul_succ]
    exact Nat.mul_le_mul_left _ (by omega)
  · rintro ⟨a,b,h⟩ g growth
    apply BigO.trans _ growth
    refine ⟨a+b,0,fun n _ => Nat.le_trans (h n) ?_⟩
    rw [Nat.add_mul]
    exact Nat.add_le_add (Nat.mul_le_mul_left _ (Nat.le_max_left _ _))
      (by simpa using Nat.mul_le_mul_left b (Nat.le_max_right (source n) 1))

/-- The same rule applies to different resource types on the same axis.
The exact functions in the two models remain distinct. -/
theorem transport {R S : Type} [HasCost R] [HasCost S] {axis : ResourceAxis}
    {C : Type} [HasQuantRep axis C] {r : R} {s : S} {a b : Nat}
    (bound : ∀ n, HasCost.cost s n ≤ a * HasCost.cost r n + b)
    (source : costInClass (axis := axis) R C r)
    (target : HasCost.supports (R := S) axis = true := by rfl) :
    costInClass (axis := axis) S C s :=
  costInClass_iff.mpr ⟨target, (growth_iff _ _).mpr ⟨a,b,bound⟩ _ (costInClass_iff.mp source).2⟩

/-- The smallest uniform additive allowance for summing two independently
bounded runs. This says nothing about overhead shared by a fused run. -/
theorem pair_iff (a b allowance : Nat) :
    (∀ (x y : StepCost) (n p q : Nat),
      p ≤ a * x.val n + b → q ≤ a * y.val n + b →
      p + q ≤ a * (CResource.seqCombine x y).val n + allowance) ↔
    b + b ≤ allowance := by
  constructor
  · intro h
    simpa using (show b + b ≤ a * (0 + 0) + allowance from
      h ⟨fun _ => 0⟩ ⟨fun _ => 0⟩ 0 b b (by simp) (by simp))
  · intro cap x y n p q hp hq
    change p + q ≤ a * (x.val n + y.val n) + allowance
    rw [Nat.mul_add]
    omega

end TestCostTransport
