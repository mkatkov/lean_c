import Tests.TestLibraryAdmission
import LeanC.Native.StaticConstruction

/-! Delivery uses the same scalar implementation proof as an ordinary
program. No call-site reasoning about Clight is needed. -/
namespace TestLibraryDelivery
open LeanC LeanC.Native TestLibraryLink.Trial TestLibraryAdmission
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- An admitted extension keeps a computed signed entry and its original
result on all inputs. The implementation still includes the whole registry. -/
theorem extension {p lib : CProgram.{u}} {slots} {ctx : ScopedDraft slots}
    {I : Type u} {x : I → Int} {e : CExpr (ScopedDraft slots) CInt32Type}
    {proof : CExpr.ComputesInt ctx .s32 x e} {ready : proof.Prepared}
    (found : programFindFunc p p.main = some (.withComputed proof ready))
    (joined : (p.appendLibrary lib).ScalarRegistry) (i : I) (xi : ExternalCalls) (tr r) :
    (∃ s n last, initial_state joined.linked s ∧
      starN (step1 xi) (globalenv joined.linked) n s tr last ∧ final_state last r) ↔
    tr = E0 ∧ r = word (x i) :=
  (joined.deliverInteger ready (CProgram.host_lookup lib found)).property.returns_iff i xi tr r

/-- Appending a library at its exact cap and installing the forwarding
entry at a different position both preserve the result seven. -/
theorem exits (xi : ExternalCalls) (tr r) :
    let joined := (combined_iff 4 (by decide)).mpr (by decide)
    let code := both.2.1.linked
    ((∃ s n last, initial_state joined.linked s ∧
      starN (step1 xi) (globalenv joined.linked) n s tr last ∧ final_state last r) ↔
      tr = E0 ∧ r = word 7) ∧
    ((∃ s n last, initial_state code s ∧
      starN (step1 xi) (globalenv code) n s tr last ∧ final_state last r) ↔
      tr = E0 ∧ r = word 7) := by
  intro joined code
  exact ⟨extension (ready := original) rfl joined () xi tr r,
    (both.2.1.deliverInteger moved).property.returns_iff () xi tr r⟩

end TestLibraryDelivery
