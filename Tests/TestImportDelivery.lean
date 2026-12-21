import Tests.TestImportProviders
import LeanC.Native.StaticConstruction

/-! All program obligations precede delivery. The same entry proof
handles every choice of implementations and repeated occurrences. -/
namespace TestImportDelivery
open LeanC LeanC.Clight LeanC.Native LeanC.Contracts.Scalar
open TestContractRegistry.Narrowing (byte)
open TestMultiImport TestImportProviders
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- One witness fixes the source expression, its dependencies and costs,
the installed entry and the implementation proof on the delivered code. -/
def Delivered {K : Type} (p : CProgram.{0}) (slot : K → Nat) (uses : List K) (result : Int) : Prop :=
  let bound := 3 + 4 * uses.length
  ∃ (x : Unit → Int) (e : CExpr (ScopedDraft ((programFuncs p).map CFunc.signature)) CInt32Type)
    (tree : CExpr.ComputesInt (budget p bound) .s32 x e) (ready : tree.Prepared)
    (reg : (p.addEntry (.withComputed tree ready)).ScalarRegistry) (code : program),
    Imports (p.addEntry (.withComputed tree ready)) (fun _ => ⟨[byte],byte,identitySpec⟩) slot ∧
    x () = result ∧ (exprCalls e).map CallSite.slot = uses.map slot ∧
    (∀ n, CFunc.returnWork e n ≤ bound ∧ exprMemFn e n ≤ 1) ∧
    reg.ImplementsInteger ready code ∧
    ∀ (xi : ExternalCalls) tr r,
      (∃ s n last, initial_state code s ∧ starN (step1 xi) (globalenv code) n s tr last ∧
        final_state last r) ↔ tr = E0 ∧ r = word result

theorem deliver {p : CProgram.{0}} {K : Type} {slot : K → Nat}
    (reg : p.ScalarRegistry)
    (imports : Imports p (fun _ : K => ⟨[byte],byte,identitySpec⟩) slot)
    (z : Int) (fits : IntegerModel.InRange .s32 z) (uses : List K)
    (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0)
    (cap : ∀ t m, limits (3 + 4 * uses.length) t m →
      p.requiresCost ⟨fun n => max (programWorstTime p n) (t.val n)⟩
        ⟨fun n => max (programWorstMem p n) (m.val n)⟩) :
    Delivered p slot uses (IntegerModel.convertInt .s32 (IntegerModel.convertInt .u8 z)) := by
  obtain ⟨x,e,tree,ready,joined,value,calls,cost⟩ := installChain reg imports z fits uses valid cap
  let out := joined.deliverInteger ready (CProgram.ScalarRegistry.installed _ _)
  refine ⟨x,e,tree,ready,joined,out.val,imports.mono (CProgram.ScalarRegistry.preserved _),
    value,calls,cost,out.property,fun xi tr r => ?_⟩
  rw [← value]
  exact out.property.returns_iff () xi tr r

/-- Each of the two providers independently chooses the identity or the
extra cast. The client may order, repeat or share the two bindings. -/
theorem replacements {K : Type} (a b : Bool) (pick : K → Bool) (uses : List K)
    (z : Int) (fits : IntegerModel.InRange .s32 z) (valid : uses ≠ [] → IntegerModel.convertInt .u8 z ≠ 0) :
    Delivered (providers a b (3 + 4 * uses.length)) (position ∘ pick) uses
      (IntegerModel.convertInt .s32 (IntegerModel.convertInt .u8 z)) :=
  deliver (checked a b (Nat.le_add_right _ _)) ((bindings a b _).reindex pick)
    z fits uses valid (accepts a b (Nat.le_add_right _ _))

theorem signed_one (a b : Bool) :
    Delivered (providers a b 11) position [true,false] 1 :=
  replacements a b id [true,false] 257 (by decide) (fun _ => by decide)

/-- The narrowing still happens without an invocation. No function
requires the converted operand to be positive on this path. -/
theorem empty_chain :
    Delivered (providers false true 3) position [] 0 :=
  replacements false true id [] 256 (by decide) (fun nonempty => (nonempty rfl).elim)

end TestImportDelivery
