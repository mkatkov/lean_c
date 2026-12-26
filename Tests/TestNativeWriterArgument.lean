import Tests.TestWriterArgument
import LeanC.Native.RegisteredProcedure

namespace Tests.WriterArgument
open LeanC Examples.WriterArgument Tests.ArgumentBinding

theorem linkedMiss : registry.ReturnsResult proof (slot := 6) original 0 3 7 data filled 3 :=
  registry.procedureAtRun proof lookup changed

theorem linkedHit : registry.ReturnsResult proof (slot := 6) original 0 3 3 data compacted 2 :=
  registry.procedureAtRun proof lookup hitFirst

theorem bounds (n : Nat) : proof.spec.time.val n = 30*n+152 ∧ proof.spec.peak.val n = 64 := by
  let a := Native.ProcedureSequence.fill
  let b := Native.ProcedureSequence.record
  change (a.seq b sites).time.val n = _ ∧ (a.seq b sites).peak.val n = _
  rw [Native.ProcedureSequence.Spec.seq_time,Native.ProcedureSequence.Spec.seq_peak]
  change n*6+6+13 + (24*n+114) + 19 = _ ∧ 20 + max 20 44 = _
  omega

end Tests.WriterArgument
