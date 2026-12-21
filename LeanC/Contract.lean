import LeanC.ExprUsage

/-! Source contracts for expressions and functions. A behavior is the set
of runs on the admitted domain. The source rules must supply the behavior,
its coverage and the derived costs for the same computation. -/
namespace LeanC
namespace Contracts

structure Run (I O S H : Type) where
  input : I
  initial : S
  result : O
  final : S
  history : H

abbrev Behavior (I O S H : Type) := Run I O S H → Prop
abbrev Clause (I O S H : Type) := Behavior I O S H → Prop

structure Contract (I O S L H : Type) where
  requires : I → S → Prop
  ensures : I → S → O → S → Prop
  modifies : I → S → L → Prop
  history : Run I O S H → Prop
  time : Nat → Nat
  memory : Nat → Nat
  extensions : List (Clause I O S H) := []

variable {I O S L H : Type}

/-- A clause survives restriction to any subset of the original runs. -/
def Hereditary (q : Clause I O S H) :=
  ∀ large small, (∀ e, small e → large e) → q large → q small

def Contract.extend (c : Contract I O S L H) (q : Clause I O S H) :=
  {c with extensions := q :: c.extensions}

/-- A semantic obligation on completed runs. Definedness and termination
come from the admitting source judgment. Unreachable subdomains are
allowed here, while a published definition needs an inhabited domain. -/
structure Holds (c : Contract I O S L H) (writes : H → L → Prop)
    (runs : Behavior I O S H) (work : StepCost) (space : CellCost) : Prop where
  covers : ∀ i s, c.requires i s → ∃ r, runs r ∧ r.input = i ∧ r.initial = s
  allowed : ∀ r, runs r → c.requires r.input r.initial
  ensures : ∀ r, runs r → c.ensures r.input r.initial r.result r.final
  modifies : ∀ r, runs r → ∀ j, writes r.history j → c.modifies r.input r.initial j
  history : ∀ r, runs r → c.history r
  bounds : ∀ n, work.val n ≤ c.time n ∧ space.val n ≤ c.memory n
  extensions : ∀ q ∈ c.extensions, q runs

theorem extend_iff {c : Contract I O S L H} {writes : H → L → Prop}
    {runs : Behavior I O S H} {work : StepCost} {space : CellCost} {q : Clause I O S H} :
    Holds (c.extend q) writes runs work space ↔ Holds c writes runs work space ∧ q runs := by
  constructor
  · intro h
    exact ⟨{h with extensions := fun p hp => h.extensions p (.tail q hp)},h.extensions q (.head _)⟩
  · rintro ⟨h,hq⟩
    refine {h with extensions := ?_}
    intro p hp
    rcases List.mem_cons.mp hp with rfl | hp
    · exact hq
    · exact h.extensions _ hp

end Contracts

open Contracts

/-- The active LeanC context checks the same charges as the contract.
Source constructors instantiate all observations and charges from the term.
This judgment alone says nothing about executability. -/
structure CContext.Satisfies {scope : List Type} {I O S L H : Type}
    (ctx : ScopedDraft scope) (c : Contract I O S L H) (writes : H → L → Prop)
    (runs : Behavior I O S H) (work : StepCost) (space : CellCost) (charges : SourceCosts)
    : Prop extends Holds c writes runs work space where
  accepted : ctx.requiresCost work space
  additional : ctx.requiresResources charges

namespace CContext
variable {scope : List Type} {ctx : ScopedDraft scope} {I O S L H : Type}
    {c : Contract I O S L H} {writes : H → L → Prop} {runs : Behavior I O S H}
    {work : StepCost} {space : CellCost} {charges : SourceCosts}

/-- Extending the semantic contract preserves every installed limit. -/
theorem satisfies_extend_iff {q : Clause I O S H} :
    Satisfies ctx (c.extend q) writes runs work space charges ↔
      Satisfies ctx c writes runs work space charges ∧ q runs := by
  constructor
  · intro h
    obtain ⟨base,extra⟩ := extend_iff.mp h.toHolds
    exact ⟨⟨base,h.accepted,h.additional⟩,extra⟩
  · rintro ⟨h,extra⟩
    exact ⟨extend_iff.mpr ⟨h.toHolds,extra⟩,h.accepted,h.additional⟩

/-- Each new quantitative limit is imposed on the original computation.
Internal calls still require the separate coverage proof in their source rule. -/
theorem satisfies_limiting_iff {R : Type} [CResourceType R] [CResource R]
    (prices : SourceCharges R) (law : SourceLaw R) (limit : R) :
    Satisfies (ctx.limiting prices law limit) c writes runs work space charges ↔
      Satisfies ctx c writes runs work space charges ∧ law.covers (charges prices) limit :=
  ⟨fun h => ⟨⟨h.toHolds,h.accepted,h.additional.1⟩,h.additional.2⟩,
   fun ⟨h,ok⟩ => ⟨h.toHolds,h.accepted,h.additional,ok⟩⟩

theorem satisfies_expr_iff {α : Type} [IsCType α] {e : CExpr (ScopedDraft scope) α} :
    Satisfies ctx c writes runs (e.resource CExpr.work) (e.resource CExpr.scratch)
      (e.operationCharges none) ↔
    CExpr.ResourceProof ctx e ∧
      Holds c writes runs (e.resource CExpr.work) (e.resource CExpr.scratch) :=
  ⟨fun h => ⟨.derive h.accepted h.additional,h.toHolds⟩,
   fun ⟨paid,h⟩ => ⟨h,paid.accepted,paid.additional⟩⟩

end CContext
end LeanC
