import Examples.BoundProcedure
import Tests.TestProcedureArguments
import LeanC.Contract.ProcedurePricing

/-! The saved input is 1. After removing 7, the returned count is 2.
The second delimiter is therefore 1 XOR 2 = 3. Reusing either the first
delimiter or the original count would miss both remaining bytes. -/
namespace Tests.BoundProcedure
open LeanC LeanC.Native.Heap LeanC.Procedure LeanC.ProcedureSequence
open LeanC.ConsumeRecord (Post hit movePlan clearPlan)
open LeanC.RecordClient (procedure)
open Examples.BoundProcedure Tests.ArgumentBinding Tests.ConsumeRecord
open Tests.ProcedureArguments (live)

def finalHeap := (clearPlan live 0 (movePlan prefixRemoved.valid live 0).final).final

private theorem removed : Post compacted original 0 back 3 1 finalHeap :=
  hit prefixRemoved.valid live (i := 0) (by decide +kernel)
    (mid := (movePlan prefixRemoved.valid live 0).final) rfl rfl

theorem selected :
    sites.before.value 3 1 = 7 ∧ sites.after.value 2 1 = 3 ∧
    sites.after.value 3 1 = 2 ∧ sites.after.value 2 7 = 5 := by decide +kernel

theorem changed : ∃ log, proof.semantics.runs original 0 allBytes ⟨1,data,1,finalHeap,log⟩ := by
  obtain ⟨u,l⟩ : ∃ u, record.runs original 0 allBytes
      ⟨sites.before.value 3 1,data,2,compacted,u⟩ := by
    rw [selected.1]
    exact ⟨_,record_of_post valid entire (by decide) prefixRemoved⟩
  obtain ⟨v,r⟩ : ∃ v, record.runs original 0 back
      ⟨sites.after.value 2 1,compacted,1,finalHeap,v⟩ := by
    rw [selected.2.1]
    exact ⟨_,record_of_post prefixRemoved.valid live (by decide) removed⟩
  have range : Clight.IntegerModel.InRange .s32 1 := by decide
  exact ⟨u ++ v,2,back,compacted,u,v,⟨range,l⟩,live,⟨range,r⟩,rfl⟩

theorem missRejected (y : Contents) (log : History) :
    ¬proof.semantics.runs original 0 allBytes ⟨1,data,2,y,log⟩ := by
  intro wrong
  obtain ⟨_,right⟩ := changed
  have eq := proof.deterministic original 0 allBytes _ _ right wrong rfl rfl
  exact (by decide : 1 ≠ 2) (congrArg Contracts.Run.result eq)

/-- Charge each binary operation and conversion as well as dispatch.
The selected call includes its own cast and XOR on top of the exact
provider price for this prefix. -/
def operations : SourceCharges ExactCount :=
  {Examples.CopyIndex.leafCounts with binary := fun _ _ _ _ => ⟨1⟩, conversion := fun _ => ⟨1⟩}

theorem extra (k : Nat) :
    (Pair.charge sites.second procedure sites.after k operations).val =
      (procedure.price k operations).val + 3 := by
  rw [Pair.charge_eq]
  change 0 + ((0 + (0 + 1) + 1) + (0 + ((procedure.price k operations).val + 1))) = _
  omega

end Tests.BoundProcedure
