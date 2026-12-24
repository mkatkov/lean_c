import LeanC.Contract

/-! One joint requirement on the two mandatory source measurements.
The actual charges remain available for concrete caller budgets. -/
namespace LeanC.SourceRequirement
open LeanC.Contracts

def complexity (T M : Type) [HasQuantRep .time T] [HasQuantRep .memory M] :
    SourceRequirement := fun w m =>
  SourceRequirement.time T w m ∧ SourceRequirement.memory M w m

variable {T M : Type} [HasQuantRep .time T] [HasQuantRep .memory M]
    {w w' : StepCost} {m m' : CellCost}

/-- The two certificates use the very measurements checked by the clause. -/
theorem certificates :
    complexity T M w m ↔
      Nonempty (CostSpec StepCost .time T w) ∧ Nonempty (CostSpec CellCost .memory M m) :=
  ⟨fun h => ⟨⟨⟨_,rfl,h.1⟩⟩,⟨⟨_,rfl,h.2⟩⟩⟩,
    fun ⟨⟨t⟩,⟨s⟩⟩ => ⟨t.toCostInClass,s.toCostInClass⟩⟩

private theorem smaller {f g h : Nat → Nat} (le : ∀ n, f n ≤ g n) (ok : BigO g h) :
    BigO f h := by
  obtain ⟨c,N,bound⟩ := ok
  exact ⟨c,N,fun n hn => Nat.le_trans (le n) (bound n hn)⟩

theorem downward (ok : complexity T M w m)
    (le : ∀ n, w'.val n ≤ w.val n ∧ m'.val n ≤ m.val n) :
    complexity T M w' m' :=
  ⟨smaller (fun n => (le n).1) ok.1,smaller (fun n => (le n).2) ok.2⟩

/-- A provider may charge less than its published upper bounds. -/
theorem fromContract {I O S L H} {c : Contract I O S L H} {writes runs}
    (provider : Holds c writes runs w m)
    (published : complexity T M ⟨c.time⟩ ⟨c.memory⟩) :
    complexity T M w m :=
  downward published provider.bounds

/-- For a fixed sequence using reusable scratch, each class is preserved.
Live slots and size changes must already be included in the operands. -/
theorem sequence (a : complexity T M w m) (b : complexity T M w' m') :
    complexity T M (CResource.seqCombine w w') (CResource.seqCombine m m') := by
  have twice (g : Nat → Nat) : BigO (fun n => g n + g n) g := by
    refine ⟨2,0,fun n _ => ?_⟩
    rw [Nat.two_mul]
    exact Nat.add_le_add (Nat.le_max_left _ _) (Nat.le_max_left _ _)
  have add {f f' g : Nat → Nat} (h : BigO f g) (h' : BigO f' g) :
      BigO (fun n => f n + f' n) g := (h.add h').trans (twice g)
  have peak {f f' g : Nat → Nat} (h : BigO f g) (h' : BigO f' g) :
      BigO (fun n => max (f n) (f' n)) g := by
    simpa only [Nat.max_self] using h.max_bound h'
  exact ⟨add a.1 b.1,peak a.2 b.2⟩

/-- Reserve live cells in addition to reusable scratch. -/
theorem keeping (slots : Nat) (a : complexity T M w m) :
    complexity T M w ⟨fun n => m.val n + slots⟩ := by
  obtain ⟨c,N,h⟩ := (costInClass_iff.mp (show costInClass (axis := .memory) CellCost M m from a.2)).2
  refine ⟨a.1,c+slots,N,fun n hn => ?_⟩
  rw [Nat.add_mul]
  exact Nat.add_le_add (h n hn) (Nat.le_mul_of_pos_right _ (Nat.le_max_right _ _))

/-- Classify both projections of the same verified behavior, retaining
all installed context obligations and the original numerical bounds. -/
theorem requiring_iff {scope I O S L H} {ctx : ScopedDraft scope}
    {c : Contract I O S L H} {writes runs} {charges : SourceCosts} :
    CContext.Satisfies (ctx.requiring (complexity T M)) c writes runs w m charges ↔
      CContext.Satisfies ctx c writes runs w m charges ∧ complexity T M w m :=
  ⟨fun h => ⟨⟨h.toHolds,h.accepted.1,h.additional⟩,h.accepted.2⟩,
    fun ⟨h,ok⟩ => ⟨h.toHolds,⟨h.accepted,ok⟩,h.additional⟩⟩

end LeanC.SourceRequirement
