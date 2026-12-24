import LeanC.Contract.LiveBinding
import Tests.TestRegisteredSearch

/-! Keep the input slice and callee run fixed. Change only the generation
or contents available to the continuation after the call. -/
namespace Tests.LiveBinding
open LeanC LeanC.Contracts LeanC.Contracts.LiveBinding LeanC.Native.Heap
open LeanC.Clight.IntegerModel LeanC.LocalBinding Tests.LocalSearch Tests.ArgumentBinding

variable {after : CHeap scalarTarget}

/-- Both registered continuations receive the same hit from the search
on the original two-byte prefix. -/
def accepts (use : PointerUse) (current : CDynamicMemoryBlock after request) (now : Contents) :=
  let b := pointer use
  CContext.Satisfies (limits use 2) (b.spec 0 front 7) (fun _ _ => False)
    (b.resumed original current now 0 front 7) b.body.work b.body.cells b.body.charges

theorem accepts_iff (use : PointerUse) (current : CDynamicMemoryBlock after request)
    {now : Contents} (validNow : ValidContents after now) :
    accepts use current now ↔ current.id = original.id ∧
      (use = .readByte → read? now current 0 = some 7) := by
  refine Iff.trans ((pointer use).resume_iff (current := current) (prepared use) valid frontSlice
    (by decide : InRange .s32 7) validNow) ?_
  rw [answers.1]
  change Live original current (some 0) ∧
    (use = .readByte → SameByte data now original current (some 0)) ↔ _
  simp [Live,SameByte]
  exact fun _ => Iff.rfl

def changed := write data original ⟨0,by decide⟩ 9

theorem changedValid : ValidContents heap changed :=
  valid.write original ⟨0,by decide⟩ (by change InRange .u8 9; decide)

/-- The hit remains live. Reading it now returns nine. The original
contract promised seven, whereas the null test is unaffected. -/
theorem overwritten :
    (∃ visits, (pointer .readByte).resumed original original changed 0 front 7
      ⟨(),7,9,7,visits,[0]⟩) ∧
    ¬ accepts .readByte original changed ∧ accepts .isNull original changed := by
  obtain ⟨visits,_,answer,run,_⟩ := SearchCaller.hit_reads_once
  have returned := (pointer .readByte).returned frontSlice 7 run
  refine ⟨⟨visits,rfl,answer,run,?_,?_⟩,?_,?_⟩
  · rw [returned]
    exact live_self frontSlice
  · unfold Pointer.consume
    rw [returned,answers.1]
    exact GuardedRead.Eval.load (i := 0) rfl (by decide : InRange .u8 9)
  · intro accepted
    have wrong := ((accepts_iff _ _ changedValid).mp accepted).2 rfl
    exact (by decide : (9 : Int) ≠ 7) (Option.some.inj wrong)
  · exact (accepts_iff _ _ changedValid).mpr ⟨rfl,by simp⟩

/-- Changing the next byte invalidates the old slice predicate but
leaves the already-saved hit and the byte it denotes intact. -/
theorem elsewhere :
    ¬ LibcDifference.Slice SearchCaller.withZero original 0 front ∧
    accepts .readByte original SearchCaller.withZero := by
  constructor
  · intro claim
    exact (by decide : (0 : Int) ≠ 3) (Option.some.inj (claim.2 1))
  · have ok : ValidContents heap SearchCaller.withZero :=
      valid.write original ⟨1,by decide⟩ (by change InRange .u8 0; decide)
    exact (accepts_iff _ _ ok).mpr ⟨rfl,fun _ => rfl⟩

theorem unknown :
    ¬ accepts .readByte original (fun _ _ => none) ∧
      accepts .isNull original (fun _ _ => none) := by
  rw [accepts_iff _ _ (ValidContents.empty heap),accepts_iff _ _ (ValidContents.empty heap)]
  exact ⟨fun h => (by cases h.2 rfl),⟨rfl,by simp⟩⟩

/-- A live twin with identical bytes fails. Releasing the original and
granting a new block of the same extent also fails for any contents. -/
theorem wrong_generation (use : PointerUse) {now : Contents} (ok : ValidContents replaced now) :
    ¬ accepts use twin data ∧ ¬ accepts use replacement now :=
  ⟨fun h => (by decide : twin.id ≠ original.id) ((accepts_iff _ _ valid).mp h).1,
   fun h => stale.1 ((accepts_iff _ _ ok).mp h).1⟩

/-- The same replacement is irrelevant when no pointer was returned. -/
theorem miss (use : PointerUse) :
    (pointer use).resumed original replacement (fun _ _ => none) 1 back 7 =
      (pointer use).runs data original 1 back 7 :=
  (pointer use).resumed_miss valid backSlice answers.2.1 (ValidContents.empty replaced)

end Tests.LiveBinding
