import LeanC.Native.Arguments
import LeanC.Native.OperationSequence

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {d : ScalarDecl} {size : I → Nat} {extras : Rules ctx.rs}

namespace Arguments
variable {ts : List Type} {params : CVarScope ts}

def KeepsLimits (as : Arguments ctx extras size params) :=
  ∀ n s xs t, extras.Holds (as.extra ctx.store) n s xs t → extras.Holds ctx.store n s xs t

/-- Use the result of an ordered list of operands in a consumer. For each
possible outcome the consumer starts in the exact state left by that run.
The two postconditions share this state and their traces concatenate. -/
theorem thenUse (as : Arguments ctx extras size params) {i xi ge fn k e le m}
    {code : statement} {bounds : RStore [StepCost, Storage]}
    {result post : I → temp_env → mem → Post}
    (tick : Tick (required extras) (withExtras oneStepCosts ctx.store) (size i))
    (ready : as.Ready i xi ge e le m) (limits : as.KeepsLimits)
    (finish : ∀ tr mid changed vs, as.Eval i le m tr mid changed vs →
      result i le m tr mid changed ∧ Executes (required extras) (withExtras bounds ctx.store)
        (size i) xi ge fn k e mid changed code (post i mid changed)) :
    Executes (required extras) (withExtras (as.bounds bounds) ctx.store)
      (size i) xi ge fn k e le m (as.wrap code) (Certified.sequencePost result post i le m) := by
  have run : Executes (required extras) (withExtras (as.bounds bounds) (as.extra ctx.store))
      (size i) xi ge fn k e le m (as.wrap code) (Certified.sequencePost result post i le m) := by
    apply as.execute (base := bounds) (more := ctx.store) tick ready
    intro tr mid changed vs ev
    obtain ⟨observed,next⟩ := finish tr mid changed vs ev
    apply Total.weaken next
    rintro xs last ⟨⟨le',after,done,written⟩,cost⟩
    exact ⟨⟨le',after,done,_,_,mid,changed,rfl,observed,written⟩,cost⟩
  apply Total.weaken run
  rintro xs last ⟨out,time,space,extra⟩
  exact ⟨out,time,space,limits _ _ _ _ extra⟩

end Arguments

namespace Argument

def KeepsLimits (arg : Argument ctx extras size d) : Prop :=
  (Arguments.cons arg .nil).KeepsLimits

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
  let args := Arguments.cons arg .nil
  refine ⟨resources,args.wrap (use (.Etempvar arg.slot arg.register)),args.bounds bounds,
    ⟨arg.original,original,rfl⟩,?_⟩
  rintro i xi ge fn k e le m ⟨ready,init⟩
  apply args.thenUse (bounds := bounds)
    (code := use (.Etempvar arg.slot arg.register)) (tick _) (arg.ready_one ready) keeps
  intro tr mid changed vs ev
  obtain ⟨x,out,_⟩ := arg.eval_one ev
  obtain ⟨range,raw,held,cast⟩ := arg.convert _ _ _ _ _ _ _ out
  obtain ⟨rfl,step⟩ := finish i xi ge fn k e le m init tr mid changed x out range raw
    (temp_exact arg.register held) (cast changed)
  exact ⟨out,step⟩

end Argument
end LeanC.Native.Resource
