import LeanC.Contract.Complexity
import Examples.ComplexityLinear

/-! Specialize the generic joint requirement to a user-defined linear class. -/
namespace Tests.JointComplexity
open LeanC LeanC.SourceRequirement
variable {w : StepCost} {m : CellCost}

abbrev linearConstant : SourceRequirement := complexity TimeComplexity_linear MemoryComplexity_O1

/-- Even a nonmonotone size map is safe here. Uniformity covers any
small callee sizes that recur at arbitrarily large caller sizes. -/
theorem resized {size : Nat → Nat} (linear : BigO size id) (ok : linearConstant w m) :
    linearConstant ⟨w.val ∘ size⟩ ⟨m.val ∘ size⟩ := by
  have reindex {f g : Nat → Nat} (h : BigO f g) : BigO (f ∘ size) (g ∘ size) := by
    obtain ⟨c,bound⟩ := h.uniform
    exact ⟨c,0,fun n _ => bound (size n)⟩
  exact ⟨(reindex (show BigO w.val id from ok.1)).trans linear,
    reindex (show BigO m.val (fun _ => 1) from ok.2)⟩

/-- A growth declaration alone cannot price a call. Even at one fixed
size, the hidden constant may exceed any proposed memory allowance. -/
theorem noCellCap (n cap : Nat) :
    ∃ w m, linearConstant w m ∧ cap < m.val n := by
  refine ⟨⟨id⟩,⟨fun _ => cap + 1⟩,⟨BigO.refl id,?_⟩,Nat.lt_succ_self _⟩
  exact BigO.const_le_one _ (K := cap+1) (fun _ => Nat.le_refl _)

end Tests.JointComplexity
