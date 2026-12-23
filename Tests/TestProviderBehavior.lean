import Tests.TestImportBindings

/-! Does changing the provider at a fixed slot preserve the caller's promise?
Reuse the two certified byte projections. Exact publication must distinguish
them even when both registries resolve the same call and quote the same price. -/
namespace Tests.ProviderBehavior
open LeanC LeanC.Clight LeanC.Contracts.Scalar TestImportBindings

abbrev byte := TestContractRegistry.Narrowing.byte
abbrev params := [byte,byte]

def promise : Spec params byte := contract false
def second : Spec params byte := contract true

def provider (right : Bool) : CProgram.{0} :=
  { mods := [⟨[(verifiedPair right).definition],[]⟩], main := 0, pool := [] }

abbrev good := provider false
abbrev bad := provider true

theorem registry (right : Bool) : (provider right).ScalarRegistry :=
  (verifiedPair right).registry (fun _ _ => True) trivial

theorem goodRegistry : good.ScalarRegistry := registry false
theorem badRegistry : bad.ScalarRegistry := registry true

theorem accepts : Published good 0 promise := (verifiedPair false).publish rfl
theorem badPublishes : Published bad 0 second := (verifiedPair true).publish rfl

/-- This excludes every attempted publication at the slot. The actual provider
is total on the pair (1,2), which requires different results in the two specs. -/
theorem rejects : ¬ Published bad 0 promise := by
  intro claimed
  obtain ⟨_,left,right⟩ := (claimed.compatible badPublishes distinct).2 trivial
  exact (by decide : (1 : Int) ≠ 2) (Eq.trans (Eq.symm left) right)

/-- Both providers are legitimate substitutions for a weaker promise. -/
def either : Spec params byte :=
  {promise with ensures := fun xs _ z _ => z = (xs 0).val ∨ z = (xs 1).val}

/-- The signature and both entire cost functions are identical. -/
def site : CallSite :=
  ⟨0,(verifiedPair false).definition.signature,fun _ => 2,fun _ => 2⟩

theorem resolves (right : Bool) :
    callResolves (provider right) site.slot site.signature site.declaredTime site.declaredMem := by
  cases right <;> exact ⟨_,rfl,rfl,rfl,rfl⟩

/-- A source model may price individual variables differently. Every model
charging the two formal reads equally quotes the same activation price,
including the return of the full parameter frame. -/
theorem equal_price {R : Type} [CResourceType R] [CResource R]
    (model : SourceCharges R)
    (uniform : model.variableAt [byte.type,byte.type] 0 = model.variableAt [byte.type,byte.type] 1)
    (n : Nat) (scope : List Type) :
    (goodRegistry.spec.prices model n).invoke scope site =
    (badRegistry.spec.prices model n).invoke scope site :=
  congrArg (fun v => CResource.seqCombine v (model.returning 2)) uniform

end Tests.ProviderBehavior
