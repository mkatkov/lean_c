import LeanC.OperationSequence
import LeanC.Native.Coverage

namespace LeanC.Native.Resource.Certified
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (Eapp)
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {α β : Type} [IsCType α] [IsCType β] {I : Type u} {size : I → Nat}
    {a : CExpr (ScopedDraft scope) α} {b : CExpr (ScopedDraft scope) β}
    {left right : Option (StoreRhs scope)}
    {origin : CExpr (ScopedDraft scope) α → statement → Prop}
    {nextOrigin : CExpr (ScopedDraft scope) β → statement → Prop}
    {before ready : Entry I} {p q : I → temp_env → mem → Post}

/-- Keep the actual intermediate state and the two parts of the trace.
The second computation uses the memory left by the first one. -/
def sequencePost (p q : I → temp_env → mem → Post) (i : I) (le : temp_env) (m : mem) : Post :=
  fun tr last after => ∃ t u mid changed,
    tr = Eapp t u ∧ p i le m t mid changed ∧ q i mid changed u last after

/-- Sequencing has to respect the original extension obligations.
The proof can use any predicate on histories, including a zero-event
requirement. A larger composed estimate is insufficient on its own. -/
def KeepsLimits {rs : List Type} (extras : Rules rs) (store : RStore rs) : Prop :=
  ∀ n s xs t, extras.Holds (sequenceCost extras store store store) n s xs t →
    extras.Holds store n s xs t

/-- To deliver a sequence, check the combined source requirements and
prove the first postcondition establishes the second entry condition.
This rules out vacuous composition of two independently covered programs. -/
def sequence (checked : CExpr.SequenceProof ctx a left b right)
    (first : Certified ctx extras a origin size before p left)
    (second : Certified ctx extras b nextOrigin size ready q right)
    (covered : first.Covered)
    (join : ∀ i xi ge e le m, before i xi ge e le m →
      ∀ tr mid changed, p i le m tr mid changed → ready i xi ge e mid changed)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :
    {code : statement //
      CExpr.SequenceProof ctx a left b right ∧ first.Covered ∧
      origin a first.code ∧ nextOrigin b second.code ∧
      code = .Ssequence first.code second.code ∧
      ∀ i xi ge fn k e le m, before i xi ge e le m →
        Executes (required extras)
          (withExtras (sequenceCost standard oneStepCosts
            (withExtras first.bounds .nil) (withExtras second.bounds .nil)) ctx.store)
          (size i) xi ge fn k e le m code (sequencePost p q i le m)} := by
  refine ⟨.Ssequence first.code second.code,checked,covered,first.original,second.original,rfl,?_⟩
  intro i xi ge fn k e le m beginAt
  have combined : Executes (required extras)
      (sequenceCost (required extras) (withExtras oneStepCosts ctx.store)
        (withExtras first.bounds ctx.store) (withExtras second.bounds ctx.store))
      (size i) xi ge fn k e le m (.Ssequence first.code second.code) (sequencePost p q i le m) := by
    apply Executes.seq (tick _) (first.execute i xi ge fn _ e le m beginAt)
    intro tr mid changed result
    apply Total.weaken (second.execute i xi ge fn k e mid changed
      (join i xi ge e le m beginAt tr mid changed result))
    rintro xs last ⟨⟨le',after,done,post⟩,cost⟩
    exact ⟨⟨le',after,done,_,_,mid,changed,rfl,result,post⟩,cost⟩
  apply Total.weaken combined
  rintro xs t ⟨post,time,space,extra⟩
  exact ⟨post,time,space,keeps _ _ _ _ extra⟩

/-- Recover the exact postcondition of a certificate when composing it. -/
abbrev effects (_c : Certified ctx extras a origin size before p left) := p

/-- Carry an additional assumption into a sequence without changing
the code, costs or effects. The client of this rule must still prove
coverage of the stronger entry condition. -/
def withEntry (c : Certified ctx extras a origin size before p left) (extra : Entry I) :
    Certified ctx extras a origin size
      (fun i xi ge e le m => before i xi ge e le m ∧ extra i xi ge e le m) p left :=
  ⟨c.resources,c.code,c.bounds,c.original,fun i xi ge fn k e le m h =>
    c.execute i xi ge fn k e le m h.1⟩

def withLinks (c : Certified ctx extras a origin size before p left) (links : genv → env → Prop) :=
  c.withEntry (fun _ _ ge e _ _ => links ge e)

end LeanC.Native.Resource.Certified
