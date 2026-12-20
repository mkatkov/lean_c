import Examples.AllocationOperands
import LeanC.Native

namespace Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def countCode := certifyScalar (CheckedScalar.ofI32 count) count_resources
def byteCode := certifyScalar (CheckedScalar.ofI32 payload).narrow byte_resources

theorem inputs_match (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) :
    Matches (bindings n).lookup le := by
  intro i z h
  change (if i = 0 then some (n.val : Int) else none) = some z at h
  split at h
  · subst i
    cases h
    exact init
  · contradiction

/-- For a given input, these two expressions always yield the count and
the exact byte to store, in any memory and with any other temporaries. -/
theorem operands_exact (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (ge : genv) (e : env) m :
    typeof countCode.val = scalarType .signedInt ∧
    typeof byteCode.val = scalarType .unsignedByte ∧
    Exact ge e le m countCode.val n.val ∧
    Exact ge e le m byteCode.val (n.val % 127 : Nat) := by
  have matching := (inputs_match n init).inScope [CInt32Type]
  refine ⟨countCode.property.type_correct, byteCode.property.type_correct,
    ((countCode.property.evaluate n) matching ge e m).2, ?_⟩
  have byte := ((byteCode.property.evaluate n) matching ge e m).2
  have bound := Nat.mod_lt n.val (by decide : 0 < 127)
  rw [Int.emod_eq_of_lt (Int.natCast_nonneg _) (by omega)] at byte
  exact byte

/-- This is the step placing the payload into a temporary, before the store. -/
theorem byte_step (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (ge : genv) (e : env) m
    (xi : ExternalCalls) f dst k tr next :
    step1 xi ge (.State f (.Sset dst byteCode.val) k e le m) tr next ↔
      tr = E0 ∧ next = .State f .Sskip k e
        (PTree.set dst (represent (n.val % 127 : Nat)) le) m :=
  (operands_exact n init ge e m).2.2.2.step_set xi f dst k tr next

def byteDelivery := (byteCode.property.covered (fun _ => 32) .nil).deliver

/-- The delivered statement is exactly the byte assignment proved above. -/
theorem byte_delivered : byteDelivery.val = .Sset (tempId 1) byteCode.val := rfl

end Examples.ClightAllocation

namespace Examples.BytePromotion
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def sumBytes : CheckedScalar DraftCtx (fun (_ : Unit) _ => none) .signedInt (fun _ => 256) :=
  (CheckedScalar.byteLit 255).add (CheckedScalar.byteLit 1)

def promoted := certifyScalar (ctx := emptyDraft) sumBytes sourceResources
def wrapped := certifyScalar (ctx := emptyDraft) sumBytes.narrow sourceResources

/-- The same operands give signed 256 before the cast and unsigned byte 0
after it, in every Clight environment and memory. -/
theorem clight_results (ge : genv) (e : env) (le : temp_env) m :
    typeof promoted.val = scalarType .signedInt ∧ Exact ge e le m promoted.val 256 ∧
    typeof wrapped.val = scalarType .unsignedByte ∧ Exact ge e le m wrapped.val 0 := by
  have init : Matches (CheckedScalar.inScope [] (fun _ => none)) le := by
    intro i x found
    simp [CheckedScalar.inScope] at found
  exact ⟨promoted.property.type_correct, (promoted.property.evaluate () init ge e m).2,
    wrapped.property.type_correct, (wrapped.property.evaluate () init ge e m).2⟩

/-- No choice of resource context can certify the byte result as 256. -/
theorem no_lossless_cast (ctx : DraftCtx) :
    ¬ ∃ code, ScalarCorrect (k := .unsignedByte) ctx sumBytes.narrow.expr
      (fun (_ : Unit) _ => none) (fun _ => 256) code := by
  intro cert
  exact (by decide : ¬ (256 : Int) ≤ 255) (((lossless_narrow_iff ctx sumBytes).mp cert).2.2 ()).2

end Examples.BytePromotion
