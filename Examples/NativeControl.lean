import Examples.SourceObjects
import Examples.NativeAllocation
import LeanC.Native.Control

namespace Examples.NativeControl
open Examples.ClightAllocation
open LeanC LeanC.Clight LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- Reuse the source proof for the entire input domain. -/
def guardedDelivery := guardedBody.deliver (fun _ => 32) .nil

theorem guarded_stored :
    guardedDelivery.val = (divisionReady.covered (fun _ => 32) .nil).deliver.val := rfl

theorem unguarded_no_code (ctx : Scope) (f : Input → Int) :
    ¬ ∃ code, I32Correct ctx quotient.toExpr bindings f code := by
  rintro ⟨_,h⟩
  exact unguarded_rejected ctx f h.defined

theorem fresh (n : Input) : Control.Fresh (tempId 1) (bindings n) := by
  intro i z h
  change (if i = 0 then some (n.val : Int) else none) = some z at h
  split at h
  · subst i; decide
  · contradiction

/-- Two transitions at zero, three otherwise. The original temporary, memory
and continuation are preserved, and every run of that length agrees. -/
theorem guarded_exact (n : Input) {le : temp_env}
    (init : PTree.get (tempId 0) le = some (represent n.val)) (xi : ExternalCalls)
    (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge (tests n + 1)
      (.State fn guardedDelivery.val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (represent (result n)) le) m := by
  have cert := divisionReady.correct
  have run := cert.execute (guarded_source n) (fresh n) (inputs_match n init)
  exact (run.2.2.2 xi ge fn k e m).exact tr last

end Examples.NativeControl

namespace Examples.NativeControl.Wide
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Smallstep (starN)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem fresh (n : Input) : Control.FreshFor (tempId 1) (bindings n) := by
  intro i kind x h
  unfold bindings at h
  split at h
  · subst i; decide
  · contradiction

def exported := (prepared.covered (fun _ => 64) .nil).deliver

/-- Every nonzero U64, including 2^32, keeps its high bits in the result.
Zero selects the conversion of signed -1. Both paths take two transitions. -/
theorem selected_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env) m tr last :
    starN (step1 xi) ge 2 (.State fn exported.val k e le m) tr last ↔
      tr = E0 ∧ last = .State fn .Sskip k e (PTree.set (tempId 1) (intValue .u64 (result n)) le) m :=
  (prepared.correct.executeIn (selected n) (fresh n) init).2.2.2 xi ge fn k e m |>.exact tr last

def guardedCode := (wideDivisionReady.covered (fun _ => 64) .nil).deliver

/-- The high word alone controls the branch. The short-circuited operand
is a signed 64-bit division with a zero denominator. -/
def high : CheckedInteger Scope bindings (.fixed .s64) (fun _ => 4294967296) := .literal _ _
def skipped := Control.lor (.integer high.term)
  (.integer (.division .quotient .s64 rfl high.term (.literal .s64 0 (by decide))))
theorem skipped_source (n : Input) : Control.EvalIn (bindings n) skipped 1 1 :=
  .orSkip (.checked high n) (by decide)

def byte : CheckedInteger Scope bindings (.fixed .u8) (fun _ => 255) := .literal _ _
def promoted := Control.select (.integer input.term) (.integer byte.term) (.integer byte.term)

theorem byte_result (n : Input) : Control.EvalIn (bindings n) promoted 255 1 := by
  have arg := Control.EvalIn.checked input n
  by_cases zero : n.val = 0
  · rw [zero] at arg
    exact .selectNo arg (.checked byte n)
  · exact .selectYes arg zero (.checked byte n)

theorem promotedReady : Control.Prepared (CExpr.constantLimits [CUInt64Type])
    promoted bindings (fun _ => 255) :=
  promoted.prepareConstant fun i => ⟨1,byte_result i⟩

theorem promoted_exact (n : Input) {le : temp_env} (init : IntegerMatches (bindings n) le) :
    Control.Result (bindings n) .s32 255 1 (tempId 1) promotedReady.lower le :=
  promotedReady.correct.executeIn (byte_result n) (fresh n) init

end Examples.NativeControl.Wide

namespace Examples.BodyAdmission
open LeanC LeanC.Native
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def delivered := safeBody.deliver (fun _ => 0) .nil

theorem skipped_exact {le : temp_env} :
    Control.Result (fun _ => none) .s32 0 1 (tempId 0) delivered.val le := by
  have h : Control.EvalIn (fun _ => none) skipped 0 1 :=
    .andSkip (.i32 (src := I32Bindings.empty) (.literal rfl) (by intro _ _ e; cases e))
  exact ready.correct.executeIn h (by intro _ _ _ e; cases e) (by intro _ _ _ e; cases e)

end Examples.BodyAdmission
