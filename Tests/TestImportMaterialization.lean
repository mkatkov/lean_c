import Tests.TestImportBuilder
import LeanC.Native.StaticConstruction

/-! Deliver the actual client used in the scaling experiment. The source
entry already carries its registry, input, call and budget proofs. -/
namespace TestMultiImport.Entry
open LeanC LeanC.Native LeanC.Native.Static LeanC.CExpr.ComputesScalar
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : CProgram.{0}} {slots : List Nat} {bound : Nat} {result : Int}
    (client : Entry p slots bound result)

def deliver := client.reg.deliverInteger client.ready (CProgram.ScalarRegistry.installed _ _)

theorem exits (xi : ExternalCalls) (tr r) :
    let code := client.deliver.val
    (∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
      tr = E0 ∧ r = word result := by
  intro code
  exact (client.deliver.property.returns_iff () xi tr r).trans (by rw [client.value])

/-- Read calls from the delivered main. Multiplicity matters here, since
several keys can denote a single provider. Arguments run before dispatch,
whereas the source inventory lists the outermost call first. -/
theorem inventory :
    let code := client.deliver.val
    (code.prog_main, .Gfun (.Internal client.ready.fn)) ∈ code.prog_defs ∧
    ∃ ids, directCalls client.ready.fn.fn_body = some ids ∧ ids.Perm (slots.map (poolId 0)) := by
  intro code
  obtain ⟨ids,sites,perm,_⟩ := client.ready.call_inventory
  refine ⟨client.reg.atSlot client.deliver.property.main,ids,sites,?_⟩
  rw [← client.calls]
  erw [List.map_map]
  exact perm

end TestMultiImport.Entry
