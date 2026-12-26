import LeanC.Contract.ProcedurePairArguments
import Tests.TestConsumeRecord

/-! The first call consumes 7 from [7,3,3]. In its post-state both the
original allocation and another allocation begin with [3,3]. The next
call uses the returned length as its scalar and as its size. -/
namespace Tests.ProcedureArguments
open LeanC LeanC.Contracts.Arguments LeanC.Procedure LeanC.Native.Heap
open LeanC.LibcDifference (Slice)
open LeanC.RecordClient (procedure)
open Tests.ArgumentBinding Tests.ConsumeRecord

private def globals := [Proto .count]
private def slot : Ref globals .count := ⟨0,rfl⟩
private def arg := Argument.fromCount globals
private def ctx := ScopedDraft.empty (globals ++ RecordClient.formals)
private def saved := Pair.frame globals.length original.id 0 7 2

theorem live : Slice compacted original 0 back :=
  ⟨by decide,fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl⟩

theorem otherLive : Slice compacted other 0 back :=
  ⟨otherSlice.1,fun i => (prefixRemoved.frame other.id _ (.inl (by decide))).trans (otherSlice.2 i)⟩

private theorem bound : Pair.Bound ctx slot procedure arg original 0 7 2 :=
  Pair.bound (.derive trivial trivial) trivial live (by decide)

/-- The valid second slice has the same bytes, size and call costs.
The saved pointer still identifies the original allocation. -/
theorem otherRejected :
    Pair.Bound ctx slot procedure arg other 0 7 2 ∧
    ¬PointerAt saved (Pair.call slot procedure arg) 0 other 0 true := by
  refine ⟨Pair.bound (.derive trivial trivial) trivial otherLive (by decide),?_⟩
  intro bad
  exact (by decide : original.id ≠ other.id) (bound.1.unique bad).1

private def receives (v : Int) :=
  SizedCall.integerArgument (Pair.call slot procedure arg) 1 arg.term saved.integers v

/-- Neither the original count nor the saved scalar can replace the
evaluation of the actual argument in the updated frame. -/
theorem scalar_iff (v : Int) : receives v ↔ v = 2 := by
  have actual : receives 2 := bound.2.1
  exact ⟨fun bad => SizedCall.integerArgument.unique bad actual,fun eq => eq.symm ▸ actual⟩

theorem staleRejected : ¬receives 3 ∧ ¬receives 7 :=
  ⟨fun bad => (by decide : (3 : Int) ≠ 2) ((scalar_iff 3).mp bad),
    fun bad => (by decide : (7 : Int) ≠ 2) ((scalar_iff 7).mp bad)⟩

end Tests.ProcedureArguments
