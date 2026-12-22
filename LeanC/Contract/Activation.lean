import LeanC.Contract

/-! Lift a body contract to a return with live formal parameters. The
observable runs stay fixed. The enclosing rule supplies the prototype
and the interpretation of the result. -/
namespace LeanC
open Contracts

/-- A return keeps its parameters live. Global declarations in scope
are not parameter cells. The enclosing constructor fixes the arity. -/
@[instance_reducible] def ScopedDraft.forActivation {ts : List Type} (ctx : ScopedDraft ts)
    (arity : Nat) : ScopedDraft ts :=
  {ctx.requiring (fun t m => ctx.requiresCost (returnTime t) ⟨fun n => m.val n + arity⟩) with
    requiresResources := fun costs =>
      ctx.requiresResources costs ∧ ctx.requiresResources (SourceCosts.activation costs arity)}


variable {scope ts : List Type} {I O S L H : Type} {ctx : ScopedDraft scope}
    {c : Contract I O S L H} {writes : H → L → Prop} {runs : Behavior I O S H}
    {work : StepCost} {space : CellCost} {charges : SourceCosts}

/-- Check a computation both alone and with its enclosing live scratch.
The enclosing constructor determines which slots must survive. -/
def ScopedDraft.keeping (ctx : ScopedDraft scope) (slots : Nat) :=
  ctx.requiring (fun w m => ctx.requiresCost w ⟨fun n => m.val n + slots⟩)

def Contracts.Contract.keeping (c : Contract I O S L H) (slots : Nat) :=
  { c with memory := fun n => c.memory n + slots }

theorem CContext.Satisfies.keeping {slots : Nat}
    (h : Satisfies (ctx.keeping slots) c writes runs work space charges) :
    Satisfies ctx (c.keeping slots) writes runs work ⟨fun n => space.val n + slots⟩ charges :=
  ⟨{h.toHolds with bounds := fun n =>
    ⟨(h.bounds n).1,Nat.add_le_add_right (h.bounds n).2 slots⟩},h.accepted.2,h.additional⟩

def Contracts.Contract.activation (c : Contract I O S L H) (_params : CVarScope ts) :=
  { c.keeping ts.length with time := (returnTime ⟨c.time⟩).val }

/-- Derive all three charges at the same activation. Arbitrary semantic
extensions remain valid because the observation relation is unchanged.
There is no constancy premise on the body's bounds. -/
theorem CContext.Satisfies.activation (params : CVarScope ts)
    (h : Satisfies (ctx.forActivation ts.length) c writes runs work space charges) :
    Satisfies ctx (c.activation params) writes runs (returnTime work)
      ⟨fun n => space.val n + ts.length⟩ (SourceCosts.activation charges ts.length) :=
  ⟨{h.toHolds with bounds := fun n =>
    ⟨Nat.add_le_add_right (h.bounds n).1 1,Nat.add_le_add_right (h.bounds n).2 ts.length⟩},
    h.accepted.2,h.additional.2⟩

end LeanC
