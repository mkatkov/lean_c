import Tests.TestLocalByte

/-! Recover the original checked caller and its exact provider from
two positions of a single scalar registry. This proof is source-only. -/
namespace Tests.LocalByte
open LeanC LeanC.Clight LeanC.Contracts
open TestImportBindings (Pair projection verifiedPair select)
open Tests.ProviderBehavior
open Examples.CopyIndex (leafCounts countLaw)

variable {out : Byte → Int} {right : Bool} {use : Consumer right out}
    {c : Scalar.Spec params byte} {t m cap : Nat}

def binding (right : Bool) (use : Consumer right out) (c : Scalar.Spec params byte) :
    CFunc.BoundCall.{0} where
  ds := params
  I := Pair
  inputs := id
  k := .u8
  result := select right
  range xs := (answer right xs).property
  limits := CExpr.constantLimits formals
  provider := projection right
  ready := (verifiedPair right).prepared
  globals := globals right
  ref := (show callResolves (provider right) 0 (CFunctionType ps false CUInt8Type)
    (fun _ => 2) (fun _ => 2) from resolves right).ref
  value xs := out (answer right xs)
  continuation := (use (saved right)).atInputs (answer right)
  spec := spec right use c

theorem sameBody (right : Bool) (use : Consumer right out) (c : Scalar.Spec params byte) :
    (binding right use c).body = body right use := by
  cases right <;> rfl

/-- The independently evaluated behavior is exactly the registered graph.
Equality here transports even contract extensions on whole sets of runs. -/
theorem sameRuns (right : Bool) (use : Consumer right out) (c : Scalar.Spec params byte) :
    (binding right use c).runs = runs right use := by
  funext r
  apply propext
  constructor
  · rintro ⟨xs,rfl⟩
    exact eval_eq right use xs
  · rcases r with ⟨xs,⟨⟩,z,⟨⟩,⟨⟩⟩
    intro h
    change eval right use xs = some z at h
    obtain rfl := Option.some.inj (h.symm.trans (eval_eq ..))
    exact ⟨xs,rfl⟩

namespace Checked
variable (checked : Checked right use c t m cap)

include checked in
theorem prepared : (binding right use c).Prepared (budget right t m cap) := by
  refine ⟨?_,?_,?_⟩
  · rw [sameBody]
    exact checked.paid
  · exact checked.covered 0
  · rw [sameBody,sameRuns]
    exact checked.source.toHolds

def definition := CFunc.withBinding (binding right use c).body (.scalar (binding right use c) checked.prepared)
def program := (provider right).addFunction checked.definition

theorem registry : checked.program.ScalarRegistry :=
  (ProviderBehavior.registry right).appendBinding _ checked.prepared rfl trivial

theorem found : programFindFunc checked.program 1 = some checked.definition := rfl

theorem providerFound : programFindFunc checked.program 0 = some (verifiedPair right).definition :=
  (CFunc.Binding.scalar_links (programFindFunc checked.program) _ checked.prepared).mp
    (checked.registry.spec.linked _ (List.mem_of_getElem? checked.found))

theorem stored :
    checked.definition.Executable ∧ checked.definition.parameters = formals ∧
    checked.definition.calls = [site] ∧ checked.definition.nested = [] ∧
    checked.definition.declaredTime = (body right use).work.val ∧
    checked.definition.declaredMem = (body right use).cells.val := by
  have savedBody := sameBody right use c
  refine ⟨checked.registry.spec.definition checked.found,rfl,?_,?_,?_,?_⟩
  · change (binding right use c).body.calls = _
    rw [savedBody]
    exact inventory right use
  · change (binding right use c).body.nested = _
    rw [savedBody]
    change exprNested (call right) ++ exprNested (use (saved right)).term.expr = []
    rw [exprNested_empty _ (use (saved right)).term.no_calls]
    rfl
  · exact congrArg (fun b => b.work.val) savedBody
  · exact congrArg (fun b => b.cells.val) savedBody

/-- Lookup recovers the independently evaluated contract at the declared
bounds. The contextual charges use the original quotation. -/
theorem recover {f : CFunc.{0}} (foundAt : programFindFunc checked.program 1 = some f) :
    CContext.Satisfies (budget right t m cap) (spec right use c)
      (fun _ _ => False) (runs right use) ⟨f.declaredTime⟩ ⟨f.declaredMem⟩
      (body right use).charges := by
  obtain rfl := programFindFunc_unique foundAt checked.found
  have original := checked.prepared.source
  rw [sameRuns,sameBody] at original
  rw [checked.stored.2.2.2.2.1,checked.stored.2.2.2.2.2]
  exact original

end Checked

/-- The quoted activation includes the callee return. Pricing the raw
invocation with a zero default for unknown imports loses that unit. -/
theorem pricing (right : Bool) (h : Checked right twice c t m cap) (n : Nat) :
    ((h.registry.spec.prices leafCounts n).invoke (scope right)
      ⟨1,h.definition.signature,h.definition.declaredTime,h.definition.declaredMem⟩).val = 3 ∧
    ((body right twice).charges leafCounts).val = 2 := by
  rw [h.registry.spec.lookupPrice _ _ h.found h.stored.1]
  unfold Checked.definition
  rw [h.registry.spec.bindingPrice leafCounts n h.found]
  cases right <;> exact ⟨rfl,rfl⟩

/-- Even bypassing the publication helper and allowing arbitrary budgets,
the second projection cannot establish the first caller's postcondition. -/
theorem rejects_wrong_result (ctx : ScopedDraft (scope true)) :
    ¬ (binding true twice promise).Prepared ctx := by
  intro ready
  obtain ⟨x,hx,wrong⟩ := ready.correct.ensures _ ⟨TestImportBindings.distinct,rfl⟩
  change x.val = 1 at hx
  change (4 : Int) = x.val + x.val at wrong
  omega

/-- Even if we keep the original checked caller and substitute another
well-typed provider, its link cannot be justified by the price alone. -/
theorem rejects_rebinding :
    let h := substitution.1
    ¬ ProgramMeetsSpec (bad.addFunction h.definition) := by
  intro h registry
  have found : programFindFunc (bad.addFunction h.definition) 1 = some h.definition := rfl
  have wrong : programFindFunc bad 0 = some (verifiedPair false).definition :=
    (CFunc.Binding.scalar_links (programFindFunc (bad.addFunction h.definition)) _ h.prepared).mp
      (registry.linked _ (List.mem_of_getElem? found))
  exact rejects ((verifiedPair false).publish wrong)

end Tests.LocalByte
