import Examples.NativeControl
import LeanC.Native.FloatControl

namespace Examples.NativeScalar
open Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Native LeanC.Clight.IntegerModel LeanC.Clight.FloatModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The actual exported code produces exactly 0.5 for even inputs and
1.0 for odd inputs, independently of the initial memory. -/
theorem mixed_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) ge e m :
    ExactValue ge e le m checked.prepareConstant.lower (floatValue .binary64 (expected n)) := by
  obtain ⟨bits, rep, run⟩ := checked.prepareConstant.correct.evaluate n
  have eq : expected n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  rw [eq]
  exact run init ge e m

open LeanC.Native.Resource
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps

/-- The source theorem supplies all obligations for code production. -/
def guardedAssignment := guardReady.assign (fun _ => 64) .nil

def guardedBits (n : Input) : BitVec BinaryFloatFormat.binary64.width :=
  if n.val % 2 = 0 then 0x4000000000000000 else 0x3ff0000000000000

/-- All U64 inputs produce exactly 2.0 for even n or 1.0 for odd n. -/
theorem guarded_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le)
    xi ge fn k e m :
    Total xi ge (.State fn guardedAssignment.code k e le m) fun xs last =>
      events xs = E0 ∧ last = .State fn .Sskip k e
        (PTree.set (tempId 1) (floatValue .binary64 (guardedBits n)) le) m := by
  apply (guardedAssignment.guarantees n xi ge fn k e le m (IntegerBindings.restrict init _)).weaken
  intro xs last run
  obtain ⟨out,after,rfl,⟨silent,rfl,v,obs,rfl⟩,_⟩ := run.1
  have sourceBits : guardedValue n = .bitPattern (guardedBits n).toNat := by
    unfold guardedValue guardedBits
    split <;> rfl
  change ScalarResult (.floating .binary64) (.floatResult (guardedValue n)) v at obs
  rw [sourceBits] at obs
  obtain ⟨bits,rep,read⟩ := obs
  have eq : guardedBits n = bits := BitVec.eq_of_toNat_eq (Int.ofNat_inj.mp rep)
  rw [eq,← observe_float.mp read]
  exact ⟨silent,rfl⟩

/-- Delivery needs only the source construction. Its result is the
expression whose bits are specified by `mixed_exact`. -/
def mixedDelivery := (CFunc.Body.scalar checked.prepareConstant).deliver (fun _ => 64) .nil

theorem mixed_delivered :
    mixedDelivery.val = .Sset (tempId 1) (certifyScalarExpr checked checked.prepareConstant).val :=
  rfl

theorem guarded_stored :
    ((CFunc.Body.floating guardReady).deliver (fun _ => 64) .nil).val = guardedAssignment.code :=
  rfl

end Examples.NativeScalar
