import LeanC.LibraryTables
import Tests.TestStatefulBinding
import Tests.TestProgram

/-! Two indistinguishable initializers do not determine whether the
writers share mutable storage. Composition must preserve positions. -/
namespace TestMutableLibrary
open LeanC LeanC.Clight LeanC.Native.Static LeanC.CProgram Examples.CopyIndex

abbrev localOwner (_ : Nat) : Nat := 0

theorem single : registry.Tables [lit] localOwner :=
  TestStatefulBinding.first.verified.tables registry.requiresCost
    ⟨trivial,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩

abbrev both := registry.appendLibrary registry
abbrev independent := Tables.appendOwner registry localOwner localOwner

theorem joined : both.Tables [lit,lit] independent := by
  apply (single.appendLibrary_iff single).mpr
  apply (registered.appendLibrary_iff registered).mpr
  refine ⟨fun _ used => False.elim (List.not_mem_nil used),?_⟩
  change registry.requiresCost _ _ ∧ registry.requiresCost _ _
  simp only [Nat.max_self]
  exact ⟨registered.cost,registered.cost⟩

/-- Two copies of one registry use two pools of three cells.
The function envelope alone cannot detect the second object. -/
theorem disjoint :
    programFindFunc both 0 = some definition ∧ programFindFunc both 1 = some definition ∧
    independent 0 < independent 1 ∧
    programPoolCells both = 6 ∧ programWorstMem both 0 = 3 :=
  ⟨rfl,rfl,single.separate (i := 0) (body := twice) (ready := twice_ready.admitted) rfl localOwner 0,
    rfl,rfl⟩

/-- Choosing slot zero again is compatible with both function bodies,
the whole registry and every initializer. It loses independence. -/
theorem ambiguous :
    both.Tables [lit,lit] localOwner ∧ localOwner 0 = localOwner 1 ∧
      independent 0 ≠ independent 1 := by
  refine ⟨⟨joined.spec,rfl,rfl,?_⟩,rfl,Nat.ne_of_lt disjoint.2.2.1⟩
  intro slot table u o b need ok found
  have known := joined.lookup found
  have present : table ∈ [lit,lit] := List.mem_of_getElem? known
  have eq : table = lit := by simpa using present
  rw [eq]
  rfl

/-- The scalar host contributes one definition and no data. Shifting
both kinds of references by the function count would lose this table. -/
theorem unequal_offsets :
    let p := TestProgram.demoProg.appendLibrary registry
    let owner := Tables.appendOwner TestProgram.demoProg localOwner localOwner
    p.Tables [lit] owner ∧ programFindFunc p 1 = some definition ∧
      owner 1 = 0 ∧ ¬ p.Tables [lit] id := by
  intro p owner
  have host : TestProgram.demoProg.Tables [] localOwner := by
    refine ⟨TestProgram.demoProof,rfl,rfl,?_⟩
    intro j t u o b need ok found
    have member : CFunc.withSteps b ok ∈ [TestProgram.demoFunc] := List.mem_of_getElem? found
    cases List.mem_singleton.mp member
  refine ⟨(host.appendLibrary_iff single).mpr ?_,rfl,rfl,fun stale => ?_⟩
  · apply (host.spec.appendLibrary_iff registered).mpr
    exact ⟨fun _ used => False.elim (List.not_mem_nil used),
      by exact sourceCosts, ⟨trivial,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩⟩⟩
  · have impossible := stale.lookup (slot := 1) (body := twice) (ready := twice_ready.admitted) rfl
    cases impossible

end TestMutableLibrary
