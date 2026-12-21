import Tests.TestPointerSubstitution

/-! Can one caller budget cover every replacement admitted under a pointer
specification? Price the fixed right operand and writer with the original
traversal. Only the price allowed for the pointer is an upper bound. -/
namespace TestPointerBudget
open LeanC LeanC.Contracts.Pointer LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough

open TestPointerSubstitution Examples.WriteThrough Examples.WriteThrough.Effects Examples.NativeHeap
open Examples.CopyIndex (countLaw)

def budget (work cells limit : Nat) := (cap work cells).limiting
  (prices fn Computed.observations) countLaw ⟨limit⟩

/-- The six semantic and standard cost clauses need a separate price
guarantee for the additional model. Keep the same right operand. -/
def Uniform (work cells limit : Nat) :=
  ∀ {p : CExpr (ScopedDraft scope) (CPointerType element.type)} {mid pos}
    (ptr : Computes p before mid (.address pos)),
    ptr.Admitted (cap 23 2) → Checks (ctx := cap 23 2) spec ptr →
    countLaw.covers (p.operationCharges none (prices fn Computed.observations)) ⟨8⟩ →
    ∃ out, ∃ call : Computes (invokeAt fn p argument) before (post out) (.number payload),
      call.Admitted (budget work cells limit) ∧ More changed out ∧
      ∀ i, call.destinations i = ptr.destinations i ++ overwrite.destinations i ++ [(dest i).val]

theorem fits (work cells limit : Nat) :
    Uniform work cells limit ↔ 46 ≤ work ∧ 2 ≤ cells ∧ 16 ≤ limit := by
  constructor
  · intro all
    have ready := replacement.prepare (cap 23 2) admitted.rootReady admitted.valid
    obtain ⟨_,_,h,_⟩ := all replacement ready other (Nat.le_refl _)
    exact ⟨(h.resources.accepted.2 0).1,(h.resources.accepted.2 0).2,h.resources.additional.2⟩
  · rintro ⟨w,s,l⟩ p mid pos ptr ready checked price
    have paid : CExpr.ResourceProof (cap work cells) (invokeAt fn p argument) :=
      invocation_resources checked argument (fun _ => work) (fun _ => cells) (fun _ => ⟨w,s⟩)
    obtain ⟨out,call,h,more,logs⟩ := substitute dest overwrite join ptr ready checked paid trivial
    exact ⟨out,call,limit_invocation Computed.observations countLaw ⟨8⟩ ⟨limit⟩ h price l,more,logs⟩

theorem instances :
    Uniform 46 2 16 ∧ ¬ Uniform 35 2 16 ∧ ¬ Uniform 46 2 12 ∧
    destination.Admitted (cap 23 2) ∧ Checks (ctx := cap 23 2) spec destination ∧
    countLaw.covers (address.operationCharges none (prices fn Computed.observations)) ⟨8⟩ ∧
    replacement.Admitted (cap 23 2) ∧ Checks (ctx := cap 23 2) spec replacement ∧
    countLaw.covers (alternative.operationCharges none (prices fn Computed.observations)) ⟨8⟩ := by
  refine ⟨(fits _ _ _).mpr (by decide),fun h => (by decide : ¬ 46 ≤ 35) ((fits _ _ _).mp h).1,
    fun h => (by decide : ¬ 16 ≤ 12) ((fits _ _ _).mp h).2.2,
    destination.prepare _ admitted.rootReady admitted.valid,original,?_,
    replacement.prepare _ admitted.rootReady admitted.valid,other,Nat.le_refl _⟩
  exact (by decide : 4 ≤ 8)

end TestPointerBudget
