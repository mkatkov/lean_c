import Tests.TestProviderCaller
import LeanC.Native.StaticConstruction

/-! Check the result of the caller on the actual linked Clight programs.
The source admission fixes the binding, expression and entry before lowering. -/
namespace Tests.ProviderBehavior
open LeanC LeanC.Clight LeanC.Native LeanC.Contracts.Scalar CExpr.ComputesScalar
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def Exits (code : program) (z : Int) :=
  ∀ (xi : ExternalCalls) tr r,
    (∃ s n last, initial_state code s ∧ starN (step1 xi) (globalenv code) n s tr last ∧
      final_state last r) ↔ tr = E0 ∧ r = word z

/-- The actual code is fixed by the installed registry and entry proof. -/
def Delivered (right : Bool) (z : Int) : Prop :=
  let tree := entry right
  ∃ (ready : tree.Prepared)
    (joined : ((provider right).addEntry (.withComputed tree ready)).ScalarRegistry)
    (code : program), joined.ImplementsInteger ready code ∧ Exits code z

/-- Every permitted provider yields the requested postcondition. The
signed exit is the widening of that same result. -/
theorem deliver {right : Bool} {c : Spec params byte} (use : Caller right false c) :
    ∃ z, c.ensures (scalarOperands (ds := params) (operands right false) ()) () z () ∧
      Delivered right (IntegerModel.convertInt .s32 z) := by
  obtain ⟨post,ready,joined,_⟩ := install use
  let out := joined.deliverInteger ready (CProgram.ScalarRegistry.installed _ _)
  exact ⟨_,post,ready,joined,out.val,out.property,fun xi tr r => out.property.returns_iff () xi tr r⟩

/-- The same expression on (1,2) exits with one or two under the two
correctly paired imports. Asking the latter for the former's behavior
blocks source admission. -/
theorem distinguished :
    (raw false false).expression = (raw true false).expression ∧
    Delivered false 1 ∧ Delivered true 2 ∧ ¬ Caller true false promise := by
  obtain ⟨first,rejected,other,_⟩ := substitutions false
  obtain ⟨x,hx,runLeft⟩ := deliver first
  obtain ⟨y,hy,runRight⟩ := deliver other
  change x = (1 : Int) at hx
  change y = (2 : Int) at hy
  subst x y
  exact ⟨(same_expression false).1,runLeft,runRight,rejected⟩

end Tests.ProviderBehavior
