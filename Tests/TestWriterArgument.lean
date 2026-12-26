import Examples.WriterArgument
import Tests.TestConsumeRecord

/-! The writer changes [7,3,3] to [3,3,3]. The subsequent search must
miss on 7 and hit the first byte on 3, using the updated memory in both
cases. The saved pointer identifies the original allocation. -/
namespace Tests.WriterArgument
open LeanC LeanC.Native.Heap LeanC.ProcedureSequence LeanC.LibcScan
open LeanC.Clight.IntegerModel
open LeanC.ConsumeRecord (Post hit miss movePlan clearPlan)
open LeanC.LibcDifference (Slice)
open Examples.WriterArgument Tests.ArgumentBinding
open Tests.ConsumeRecord (entire allBytes)

private def plan := ByteTransfer.fill data original 0 3 entire.1 3
def filled := plan.final
private def threes : Bytes 3 := fun _ => 3
private theorem live : Slice filled original 0 threes := plan.final_slice
private theorem ok : ValidContents heap filled := plan.final_valid valid

def compacted := (clearPlan live 0 (movePlan ok live 0).final).final

private def stores : ConsumeRecord.History := ([],[((0,0),3),((0,1),3),((0,2),3)])

private theorem writer : ProcedureSequence.fill.runs original 0 allBytes
    ⟨3,data,3,filled,[stores]⟩ :=
  fill_final valid entire (by decide)

private theorem compose {c : Int} {k : Nat} {y : Contents} {log : History}
    (arg : InRange .s32 c) (read : record.runs original 0 threes ⟨c,filled,k,y,log⟩) :
    proof.semantics.runs original 0 allBytes ⟨c,data,k,y,stores :: log⟩ :=
  ⟨3,threes,filled,[stores],log,⟨arg,writer⟩,live,⟨arg,read⟩,rfl⟩

theorem ordered : proof.semantics.runs original 0 allBytes
    ⟨7,data,3,filled,[stores,([0,1,2],[])]⟩ := by
  have absent : memchr threes 7 = none := by decide +kernel
  have run := record_of_post ok live (by decide : InRange .s32 7) (miss ok live absent)
  rw [absent] at run
  exact compose (by decide) run

theorem changed : ∃ log, proof.semantics.runs original 0 allBytes ⟨7,data,3,filled,log⟩ :=
  ⟨_,ordered⟩

theorem hitFirst : ∃ log, proof.semantics.runs original 0 allBytes ⟨3,data,2,compacted,log⟩ := by
  have removed : Post filled original 0 threes 3 2 compacted :=
    hit ok live (i := 0) (by decide +kernel) (mid := (movePlan ok live 0).final) rfl rfl
  exact ⟨_,compose (by decide) (record_of_post ok live (by decide) removed)⟩

theorem bytes : filled original.id 0 = some 3 ∧ filled original.id 1 = some 3 ∧
    filled original.id 2 = some 3 ∧ compacted original.id 2 = some 0 ∧
    filled twin.id 0 = some 7 := by
  exact ⟨rfl,rfl,rfl,rfl,plan.final_frame (.inl (by decide))⟩

theorem staleRejected (y : Contents) (log : History) :
    ¬proof.semantics.runs original 0 allBytes ⟨7,data,2,y,log⟩ ∧
    ¬proof.semantics.runs original 0 allBytes ⟨3,data,1,y,log⟩ := by
  constructor
  · intro bad
    have eq := proof.deterministic original 0 allBytes _ _ ordered bad rfl rfl
    exact (by decide : 3 ≠ 2) (congrArg Contracts.Run.result eq)
  · intro bad
    obtain ⟨_,actual⟩ := hitFirst
    have eq := proof.deterministic original 0 allBytes _ _ actual bad rfl rfl
    exact (by decide : 2 ≠ 1) (congrArg Contracts.Run.result eq)

end Tests.WriterArgument
