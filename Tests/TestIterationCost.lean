import LeanC.Contract.IterationCost
import Examples.SourceCall

/-! Cost admission is independent of provider resolution. These examples
check two call sites, one in each operand of an assignment. -/
namespace LeanC.TestIterationCost
open IterationCost
open Examples.CopyIndex (counts countLaw)

abbrev Nullary (α : Type) [IsCType α] :=
  CFunctionType (CVarScope.nil : CVarScope ([] : List Type)) false α
abbrev scope := [Nullary (CPointerType CInt32Type),Nullary CInt32Type]
abbrev Expr := CExpr (ScopedDraft scope) CInt32Type

def dst : Expr :=
  .deref (.invoke (⟨0,rfl⟩ : CVarRef _ (Nullary (CPointerType CInt32Type)))
    (fun i => Fin.elim0 i) (fun _ => 2) (fun _ => 2))

def read (t : Nat → Nat) : Expr :=
  .invoke (⟨1,rfl⟩ : CVarRef _ (Nullary CInt32Type))
    (fun i => Fin.elim0 i) t (fun _ => 3)

def src := read (fun _ => 5)

/-- The price of the second call depends on the input size, even
though the two calls reuse their scratch under the same live cursor. -/
theorem variable_price (n : Nat) :
    (work dst (read id)).val n = 2 + n * (1 + (4 + (n + 1 + 1) + 1)) ∧
    (cells dst (read id)).val n = 1 + (if n = 0 then 0 else 3) := by
  rw [work_eq,cells_eq]
  exact ⟨rfl,rfl⟩

theorem quadratic : SourceRequirement.complexity (TimeComplexity_poly 2) MemoryComplexity_O1
    (work dst (read id)) (cells dst (read id)) := by
  apply polynomial (k := 1)
  refine ⟨⟨7,1,fun n hn => ?_⟩,BigO.const_le_one _ (K := 3) (fun _ => Nat.le_refl _)⟩
  change 4 + (n + 1 + 1) ≤ 7 * max (n ^ 1) 1
  rw [Nat.pow_one]
  omega

/-- Repeating a linear-cost call cannot meet a linear-time requirement. -/
theorem reject_linear (n : Nat) :
    ¬ Admitted ((ScopedDraft.empty scope).requiring
      (SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1))
      dst (read id) n := by
  intro h
  have lower : BigO (gpoly 2) (work dst (read id)).val := by
    refine ⟨1,0,fun k _ => ?_⟩
    rw [gpoly,Nat.pow_two,Nat.one_mul,(variable_price k).1]
    exact Nat.le_trans (Nat.mul_le_mul_left k (by omega : k ≤ 1 + (4 + (k + 1 + 1) + 1)))
      (Nat.le_trans (Nat.le_add_left _ _) (Nat.le_max_left _ _))
  have bad := lower.trans (show BigO _ (gpoly 1) from h.accepted.2.1)
  rw [show gpoly 1 = fun k => k by funext k; exact Nat.pow_one _] at bad
  exact not_bigO_sq_le_linear bad

def cap (n t m : Nat) :=
  (ScopedDraft.empty scope).requiring (fun w s => w.val n ≤ t ∧ s.val n ≤ m)

theorem empty : Admitted (cap 0 2 1) dst src 0 :=
  ⟨fun h => False.elim ((Nat.lt_irrefl 0) h),⟨trivial,Nat.le_refl _,Nat.le_refl _⟩,trivial⟩

theorem two : Admitted (cap 2 28 4) dst src 2 :=
  ⟨fun _ => .derive ⟨trivial,by decide,by decide⟩,⟨trivial,Nat.le_refl _,Nat.le_refl _⟩,trivial⟩

example : ¬ Admitted (cap 2 27 4) dst src 2 :=
  fun h => (by decide : ¬ 28 ≤ 27) h.accepted.2.1

example : ¬ Admitted (cap 2 28 3) dst src 2 :=
  fun h => (by decide : ¬ 4 ≤ 3) h.accepted.2.2

theorem paths : (usage dst src 2).Fits 28 4 := usage_fits dst src 2

def prices : SourceCharges ExactCount :=
  { counts (fun _ _ => ⟨2⟩) with binary := fun _ _ _ _ => ⟨1⟩ }

def limited (k : Nat) := (cap 2 28 4).limiting prices countLaw ⟨k⟩

theorem priced : Admitted (limited 22) dst src 2 :=
  Admitted.limiting_iff.mpr ⟨two,fun _ => (by decide : 7 ≤ 22),Nat.le_refl _⟩

example : ¬ Admitted (limited 21) dst src 2 :=
  fun h => (by decide : ¬ 22 ≤ 21) h.additional.2

example : (IterationCost.paths dst src 2 countLaw prices).Fits ⟨22⟩ :=
  priced.paths

theorem classified : Admitted ((limited 22).requiring
    (SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1)) dst src 2 :=
  priced.linear ⟨BigO.const_le_one _ (K := 11) (fun _ => Nat.le_refl _),
    BigO.const_le_one _ (K := 3) (fun _ => Nat.le_refl _)⟩

end LeanC.TestIterationCost
