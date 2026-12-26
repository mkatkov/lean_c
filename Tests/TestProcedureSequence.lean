import LeanC.Contract.ProcedurePairArguments
import Tests.TestConsumeRecord

/-! A first hit on [7,3,3] moves the last 3 to the front. The next hit
must read that new 3, using length one. A third call sees an empty slice. -/
namespace Tests.ProcedureSequence
open LeanC LeanC.Native.Heap LeanC.LibcScan LeanC.ProcedureSequence
open LeanC.LibcDifference (Slice)
open LeanC.ConsumeRecord (Post hit movePlan clearPlan)
open Tests.ArgumentBinding Tests.ConsumeRecord

private def mid := (clearPlan entire 1 (movePlan valid entire 1).final).final

private theorem one : Post data original 0 allBytes 3 1 mid :=
  hit valid entire (i := 1) (by decide +kernel) (mid := (movePlan valid entire 1).final) rfl rfl

private def lastByte : Bytes 1 := fun _ => 3
private theorem live : Slice mid original 0 lastByte := ⟨by decide,fun | ⟨0,_⟩ => rfl⟩
private def done := (clearPlan live 0 (movePlan one.valid live 0).final).final

private theorem two : Post mid original 0 lastByte 3 0 done :=
  hit one.valid live (i := 0) (by decide +kernel) (mid := (movePlan one.valid live 0).final) rfl rfl

private def first : ConsumeRecord.History := ([0,1],[((0,0),3),((0,1),0),((0,2),0)])
private def second : ConsumeRecord.History := ([0],[((0,0),0)])

theorem twice : (record.seq record).runs original 0 allBytes ⟨3,data,0,done,[first,second]⟩ := by
  have a := record_of_post valid entire (by decide) one
  have b := record_of_post one.valid live (by decide) two
  rw [show memchr allBytes 3 = some 1 by decide +kernel] at a
  rw [show memchr lastByte 3 = some 0 by decide +kernel] at b
  exact ⟨1,lastByte,mid,[first],[second],a,live,b,rfl⟩

theorem thrice : (record.seq (record.seq record)).runs original 0 allBytes
    ⟨3,data,0,done,[first,second,([],[])]⟩ := by
  rw [← Semantics.seq_assoc record record record original 0 allBytes]
  have s : Slice done original 0 (n := 0) Fin.elim0 := ⟨by decide,fun i => Fin.elim0 i⟩
  have miss := record_of_post two.valid s (by decide : Clight.IntegerModel.InRange .s32 3)
    (ConsumeRecord.miss two.valid s (by decide +kernel))
  rw [show memchr (n := 0) Fin.elim0 3 = none by decide +kernel] at miss
  exact ⟨0,Fin.elim0,done,[first,second],[([],[])],twice,s,miss,rfl⟩

/-- A run over the original first byte (7) would miss the second hit. -/
theorem staleRejected (z : Contents) (p : History) :
    ¬ (record.seq record).runs original 0 allBytes ⟨3,data,1,z,p⟩ := by
  intro bad
  have eq := (record_deterministic.seq record_deterministic) original 0 allBytes _ _ twice bad rfl rfl
  exact (by decide : 0 ≠ 1) (congrArg Contracts.Run.result eq)

/-- Swapping the call logs preserves the total number of writes. -/
theorem reversedRejected :
    ¬ (record.seq record).runs original 0 allBytes ⟨3,data,0,done,[second,first]⟩ := by
  intro bad
  have eq := (record_deterministic.seq record_deterministic) original 0 allBytes _ _ twice bad rfl rfl
  exact (by decide : [first,second] ≠ [second,first]) (congrArg Contracts.Run.history eq)

theorem framed : done other.id 2 = none ∧ done twin.id 0 = some 7 := by
  have frame := ((record.seq record).safe twice).frame
  exact ⟨frame other.id 2 (.inl (by decide)),frame twin.id 0 (.inl (by decide))⟩

end Tests.ProcedureSequence
