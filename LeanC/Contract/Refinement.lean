import LeanC.Contract.Observation

/-! A provider may advertise a stronger contract than the caller needs.
Substitution preserves the original runs, writes and derived bounds. The
family's publication rule still ties those runs to the selected body. -/
namespace LeanC.Contracts

variable {I O S L H : Type} {a b c : Contract I O S L H} {writes : H → L → Prop}
    {runs : Behavior I O S H} {work : StepCost} {space : CellCost}

/-- Every realization of the offered contract meets the required one.
Both judgments refer to the whole published domain. A call selecting a
subset of inputs must separately justify its extensions on that subset. -/
def Contract.Refines (offered required : Contract I O S L H) (writes : H → L → Prop) : Prop :=
  ∀ {rs t m}, Holds offered writes rs t m → Holds required writes rs t m

theorem Holds.refine (h : Holds a writes runs work space) (rel : a.Refines b writes) :
    Holds b writes runs work space := rel h

namespace Contract.Refines

theorem refl (a : Contract I O S L H) (writes : H → L → Prop) : a.Refines a writes :=
  fun h => h

theorem trans (ab : a.Refines b writes) (bc : b.Refines c writes) : a.Refines c writes :=
  fun h => bc (ab h)

/-- A sufficient rule using all six ordinary clauses and explicit
entailment of any requested extensions on the provider's actual runs. -/
theorem of_permits
    (covers : ∀ i s, b.requires i s → a.requires i s)
    (permits : ∀ r, a.permits writes r → b.permits writes r)
    (bounds : ∀ n, a.time n ≤ b.time n ∧ a.memory n ≤ b.memory n)
    (extra : ∀ {rs t m}, Holds a writes rs t m → ∀ q ∈ b.extensions, q rs) :
    a.Refines b writes := by
  intro rs t m h
  have allowed := fun r hr => permits r (h.permitted r hr)
  exact ⟨fun i s pre => h.covers i s (covers i s pre),fun r hr => (allowed r hr).1,
    fun r hr => (allowed r hr).2.1,fun r hr => (allowed r hr).2.2.1,
    fun r hr => (allowed r hr).2.2.2,fun n =>
      ⟨Nat.le_trans (h.bounds n).1 (bounds n).1,Nat.le_trans (h.bounds n).2 (bounds n).2⟩,
    extra h⟩

/-- Exact coverage rules out pretending that a provider on an empty
domain satisfies a nonempty import, or silently discarding runs. -/
theorem domain (rel : a.Refines b writes) (h : Holds a writes runs work space) (i : I) (s : S) :
    a.requires i s ↔ b.requires i s := by
  have k := rel h
  constructor
  · intro pre
    obtain ⟨r,hr,rfl,rfl⟩ := h.covers i s pre
    exact k.allowed r hr
  · intro pre
    obtain ⟨r,hr,rfl,rfl⟩ := k.covers i s pre
    exact h.allowed r hr

end Contract.Refines
end LeanC.Contracts

namespace LeanC.CContext
open Contracts

/-- The context keeps the very same cost and additional resource proofs. -/
theorem Satisfies.refine {scope I O S L H} {ctx : ScopedDraft scope}
    {a b : Contract I O S L H} {writes : H → L → Prop} {runs : Behavior I O S H}
    {work space charges} (h : Satisfies ctx a writes runs work space charges)
    (rel : a.Refines b writes) : Satisfies ctx b writes runs work space charges :=
  ⟨h.toHolds.refine rel,h.accepted,h.additional⟩

end LeanC.CContext
