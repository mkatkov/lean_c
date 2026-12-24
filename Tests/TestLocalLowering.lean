import LeanC.Native.ForwardBinding

/-! The target rule exposes exactly the value returned by the first
statement, in the resulting memory and the designated temporary. -/
namespace Tests.LocalLowering
open LeanC LeanC.Native LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Common.Memory
open CompCert4Lean.Common.Events (Eapp)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

export LeanC.Native.Resource.Saved (bind)

/-- A common observation for the read-only experiments. The Lean evaluator
must succeed. Every target path must terminate silently with the same I32.
Source load histories and memory preservation have separate proofs. -/
def Agrees (result : Option Int) (dst : ident) (cost : RStore [StepCost,Storage])
    (size : Nat) (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont)
    (e : env) (le : temp_env) (m : mem) (code : statement) :=
  ∃ z, result = some z ∧ Executes standard cost size xi ge fn k e le m code
    (fun tr out _ => tr = CompCert4Lean.Common.Events.E0 ∧
      PTree.get dst out = some (intValue .s32 z))

theorem agrees {result : Option Int} {z : Int} {dst : ident} {post : Post}
    {cost : RStore [StepCost,Storage]} {size : Nat} {xi : ExternalCalls} {ge : genv}
    {fn : function} {k : cont} {e : env} {le : temp_env} {m : mem} {code : statement}
    (value : result = some z)
    (run : Executes standard cost size xi ge fn k e le m code post)
    (observe : ∀ tr out after, post tr out after → tr = CompCert4Lean.Common.Events.E0 ∧
      PTree.get dst out = some (intValue .s32 z)) :
    Agrees result dst cost size xi ge fn k e le m code := by
  refine ⟨z,value,Total.weaken run ?_⟩
  rintro xs last ⟨⟨out,after,eq,done⟩,bound⟩
  exact ⟨⟨out,after,eq,observe _ _ _ done⟩,bound⟩

end Tests.LocalLowering
