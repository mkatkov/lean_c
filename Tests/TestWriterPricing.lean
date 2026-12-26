import Examples.WriterArgument
import Tests.TestProcedurePublication
import LeanC.Contract.ProcedurePricing

namespace Tests.WriterArgument
open LeanC LeanC.LibcLimits
open LeanC.RecordClient (procedure)
open Examples.WriterArgument
open Examples.CopyIndex (countLaw)
open Tests.ProcedurePublication (exactPrice fillPrice)

def site : CallSite := ⟨6,RecordClient.signature,body.work.val,body.cells.val⟩

/-- The caller pays for the stores, the whole consumer and both dispatches.
Even an empty input reaches both providers and the consumer's search. -/
theorem registeredPrice (slots : List Type) (n cap : Nat) :
    ((registry.spec.prices loads n).invoke slots site).val ≤ cap ↔
      (if n = 0 then 3 else 4*n+4) ≤ cap := by
  have quote : (registry.spec.prices loads n).invoke slots site = body.price n loads :=
    registry.spec.lookupPrice loads n lookup .procedure slots
  rw [quote]
  have mono (k : Fin (n+1)) :
      (procedure.price k.val loads).val ≤ (procedure.price n loads).val := by
    rw [exactPrice,exactPrice]
    split <;> split <;> omega
  refine (sites.full_iff countLaw MemoryWriter.fill.procedure procedure loads n
    (fun _ _ _ x y => Nat.max_le.mpr ⟨x,y⟩) mono ⟨cap⟩).trans ?_
  change 0+(0+(0+((MemoryWriter.fill.price n loads).val+1))) +
      (0+(0+(0+((procedure.price n loads).val+1)))) + 0 ≤ cap ↔ _
  rw [fillPrice,exactPrice]
  split <;> omega

end Tests.WriterArgument
