import Tests.TestLibraryLink

/-! Two independently checked registries may disagree on the cost of
their union even if their bindings are compatible. -/
namespace TestLibraryAdmission
open LeanC TestProgram TestLibraryLink.Trial

/-- Retain the demo's original program requirements when adding a cap. -/
def limited (cap : Nat) : CProgram.{0} :=
  {demoProg with requiresCost := fun t m =>
    demoProg.requiresCost t m ∧ ∀ n, t.val n ≤ cap}

theorem admitted (cap : Nat) (fits : 2 ≤ cap) : (limited cap).ScalarRegistry :=
  ((limited cap).prepareExpressions (.signed demoReady)
    (cost := ⟨demoProof.cost,fun _ => fits⟩)).registry

/-- The library never calls the host. Even so, its program-wide cap
must cover the four-unit forwarding entry in the combined registry. -/
theorem combined_iff (cap : Nat) (fits : 2 ≤ cap) :
    (beforeMove.appendLibrary (limited cap)).ScalarRegistry ↔ 4 ≤ cap := by
  rw [both.1.appendLibrary_iff (admitted cap fits)]
  constructor
  · exact fun h => h.2.2.2 0
  · intro large
    exact ⟨fun _ used => False.elim (List.not_mem_nil used),by exact sourceCosts,
      by exact sourceCosts,fun _ => large⟩

theorem separate_only :
    beforeMove.ScalarRegistry ∧ (limited 2).ScalarRegistry ∧
      ¬ (beforeMove.appendLibrary (limited 2)).ScalarRegistry :=
  ⟨both.1,admitted 2 (by decide),fun h => (by decide : ¬ 4 ≤ 2)
    ((combined_iff 2 (by decide)).mp h)⟩

/-- The imported code already refers to the same helper as the host.
The two definitions at the referenced slot are literally equal. -/
theorem shared_binding : (beforeMove.appendLibrary beforeMove).ScalarRegistry := by
  apply (both.1.appendLibrary_iff both.1).mpr
  refine ⟨?_,by exact sourceCosts,by exact sourceCosts⟩
  intro site used
  obtain ⟨_,found,_⟩ := both.1.spec.callsResolve site used
  exact (CProgram.host_lookup _ found).trans found.symm

end TestLibraryAdmission
