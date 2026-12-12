import LeanC.Native.Argument
import LeanC.Native.OperationSequence

namespace LeanC.Native.Resource.Argument
open LeanC.Clight LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {d : ScalarDecl} {size : I → Nat} {extras : Rules ctx.rs}

def KeepsLimits (arg : Argument ctx extras size d) : Prop :=
  ∀ n s xs t, extras.Holds (sequenceCost extras ctx.store arg.extra ctx.store) n s xs t →
    extras.Holds ctx.store n s xs t

/-- Execute a certified operand once, then consume the saved value. The
continuation proof consumes the actual intermediate memory, temporaries,
value and Clight conversion. Both parts of the trace remain available. -/
def thenUse {α : Type} [IsCType α] {operation : Option (StoreRhs scope)} (arg : Argument ctx extras size d)
    (dst : CExpr (ScopedDraft scope) α)
    (resources : CExpr.ResourceProof ctx dst operation)
    (use : expr → statement) (bounds : RStore [StepCost, Storage])
    (origin : CExpr (ScopedDraft scope) α → (expr → statement) → Prop)
    (original : origin dst use)
    (before : Entry I) (value : I → Int) (post : I → temp_env → mem → Post)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : arg.KeepsLimits)
    (finish : ∀ i xi ge fn k e le m, before i xi ge e le m →
      ∀ tr mid changed x, arg.post i le m tr mid changed x →
      scalarRange d.kind x → ∀ raw, ExactValue ge e mid changed (.Etempvar arg.slot arg.register) raw →
      Cop.sem_cast raw arg.register (scalarExprType d) changed = some (scalarDatum d.kind x) →
      x = value i ∧ Executes (required extras) (withExtras bounds ctx.store) (size i)
        xi ge fn k e mid changed (use (.Etempvar arg.slot arg.register)) (post i mid changed)) :
    Certified ctx extras dst (write := operation)
      (fun src code => arg.origin arg.source arg.code ∧ origin src use ∧
        code = .Ssequence arg.code (use (.Etempvar arg.slot arg.register)))
      size (fun i xi ge e le m => arg.pre i xi ge e le m ∧ before i xi ge e le m)
      (Certified.sequencePost (fun i le m tr mid changed =>
        arg.post i le m tr mid changed (value i)) post) := by
  refine ⟨resources,_,sequenceCost standard oneStepCosts arg.base bounds,
    ⟨arg.original,original,rfl⟩,?_⟩
  rintro i xi ge fn k e le m ⟨ready,init⟩
  let put := use (.Etempvar arg.slot arg.register)
  have run : Executes (required extras)
      (withExtras (sequenceCost standard oneStepCosts arg.base bounds)
        (sequenceCost extras ctx.store arg.extra ctx.store))
      (size i) xi ge fn k e le m (.Ssequence arg.code put)
      (Certified.sequencePost (fun i le m tr mid changed =>
        arg.post i le m tr mid changed (value i)) post i le m) := by
    rw [sequence_split]
    apply Executes.seq (tick _) (arg.execute i xi ge fn _ e le m ready)
    rintro tr mid changed ⟨x,out⟩
    obtain ⟨range,raw,held,cast⟩ := arg.convert _ _ _ _ _ _ _ out
    obtain ⟨rfl,step⟩ := finish i xi ge fn k e le m init tr mid changed x out range raw
      (temp_exact arg.register held) (cast changed)
    apply Total.weaken step
    rintro xs last ⟨⟨le',after,done,written⟩,cost⟩
    exact ⟨⟨le',after,done,_,_,mid,changed,rfl,out,written⟩,cost⟩
  apply Total.weaken run
  rintro xs last ⟨result,time,space,extra⟩
  exact ⟨result,time,space,keeps _ _ _ _ extra⟩

end LeanC.Native.Resource.Argument
