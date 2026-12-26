import Examples.ProcedureComposition
import LeanC.Native.RegisteredProcedure

/-! Recover the two new functions from the same linked library.
The caller requests right-associated behavior from the left-associated
implementation. Its costs still refer to the actual call tree. -/
namespace Examples.ProcedureComposition
open LeanC LeanC.Native LeanC.Native.Heap
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem recovered :
    checkedImport thriceRegistered.linked (Static.poolId 0 6) Native.RecordClient.prototype =
      some (Native.ProcedureSequence.definition repeatSites) ∧
    checkedImport thriceRegistered.linked (Static.poolId 0 7) Native.RecordClient.prototype =
      some (Native.ProcedureSequence.definition extendSites) :=
  ⟨thriceRegistered.checkedProcedure twiceProof (CProgram.ScalarRegistry.preserved _ twiceAt),
    thriceRegistered.checkedProcedure thriceProof thriceAt⟩

open LeanC.ProcedureSequence in
def required := record.seq (record.seq record)

theorem refines : thriceProof.semantics.Implements required := by
  intro h dn n start ref xs r actual
  open LeanC.ProcedureSequence in
    change (record.seq (record.seq record)).runs ref start xs r
  rw [← LeanC.ProcedureSequence.Semantics.seq_assoc]
  open LeanC.ProcedureSequence in
    change (((record.adapt (Procedure.Argument.forward repeatSites.globals)).seq
      (record.adapt (Procedure.Argument.forward repeatSites.globals))).adapt
      (Procedure.Argument.forward extendSites.globals) |>.seq
        (record.adapt (Procedure.Argument.forward extendSites.globals))).runs ref start xs r at actual
  simpa only [LeanC.ProcedureSequence.Semantics.adapt_forward] using actual

theorem callable :
    Native.ProcedureSequence.Consumes (route := .count) (globalenv thriceRegistered.linked)
      (Native.ProcedureSequence.definition extendSites) {thriceProof.spec with op := required} :=
  thriceRegistered.consumesAs thriceProof thriceAt refines

theorem bounds (n : Nat) :
    thriceProof.spec.time.val n = 72*n+380 ∧ thriceProof.spec.peak.val n = 84 := by
  let a := Native.ProcedureSequence.record
  change ((a.seq a repeatSites).seq a extendSites).time.val n = _ ∧
    ((a.seq a repeatSites).seq a extendSites).peak.val n = _
  simp only [Native.ProcedureSequence.Spec.seq_time,Native.ProcedureSequence.Spec.seq_peak]
  have work : a.time.val n = 24*n+114 := rfl
  have cells : a.peak.val n = 44 := rfl
  omega

end Examples.ProcedureComposition
