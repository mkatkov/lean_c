import Tests.TestBoundProcedure
import LeanC.Native.RegisteredProcedure

/-! The registered implementation returns one byte of live data.
Reusing the original size for the second delimiter would return two. -/
namespace Tests.BoundProcedure
open LeanC LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
open Examples.BoundProcedure Tests.ArgumentBinding Tests.ConsumeRecord
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem linked :
    ∃ first m, Genv.init_mem (Static.image registry.linked) = some first ∧
      checkedImport registry.linked (Static.poolId 0 6) Native.RecordClient.prototype =
        some (Native.ProcedureSequence.definition sites) ∧
      let ids := frameBlock first.nextblock
      Realizes heap ids m ∧ Agrees heap data ids m ∧
      ∀ xi : ExternalCalls,
        Returns standard (costs proof.spec.time proof.spec.peak CResource.zero) 3 xi
          (globalenv registry.linked) (.Internal proof.lower)
          [ptrValue LibcBuffer.byte (ids original.id) 0,intValue .s32 1,intValue .u64 3] m
          (ProcedureFrame.Result original 0 3 ids m fun y len => y = finalHeap ∧ len = 1) :=
  registry.procedureAtRun proof lookup changed

end Tests.BoundProcedure
