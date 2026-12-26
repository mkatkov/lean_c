import LeanC.Contract.RecordClientArguments
import LeanC.Native.MemoryDelivery
import Tests.TestConsumeRecord

namespace Tests.RecordClient
open LeanC LeanC.Contracts.Arguments LeanC.RecordClient
open Tests.ArgumentBinding Tests.ConsumeRecord
open Examples.CopyIndex (countLaw)

/-- Pay for each dereference and dispatch. A move uses both source
and destination. A fill uses just its destination. The search and
clear can each visit three positions, and a move at most two. -/
def prices (quote : Nat) : SourceCharges ExactCount :=
  { LibcLimits.loads with invoke := fun _ s => ⟨if s.slot = 1 then 3 else
      if s.slot = 4 then quote else 3⟩ }

def budget (time cells cap quote : Nat) :=
  ((ScopedDraft.empty scope).requiring (fun t m => t.val 3 ≤ time ∧ m.val 3 ≤ cells)).limiting
    (prices quote) countLaw ⟨cap⟩

theorem sitePrices :
    (activation (n := 3) none (prices 4)).val = 4 ∧
    (activation (some (0 : Fin 3)) (prices 4)).val = 11 ∧
    (activation (some (1 : Fin 3)) (prices 4)).val = 10 ∧
    (activation (some (2 : Fin 3)) (prices 4)).val = 9 := by decide +kernel

theorem exactAdmission : Admitted (budget 216 13 11 4) 3 := by
  refine ⟨?_,?_,fun _ => ⟨fun _ => ?_,?_,?_⟩,fun _ => ⟨?_,?_,?_⟩,fun _ => ?_,
    fun _ => ⟨?_,?_,?_⟩,fun _ => ?_,?_,?_,?_,?_,?_,?_⟩
  all_goals first
    | exact CExpr.ResourceProof.derive ⟨trivial,by decide +kernel⟩
        ⟨trivial,Nat.le_of_ble_eq_true rfl⟩
    | exact ⟨trivial,by decide +kernel⟩
    | exact ⟨trivial,Nat.le_of_ble_eq_true rfl⟩
    | exact ⟨⟨trivial,by decide +kernel⟩,⟨trivial,by decide +kernel⟩⟩
    | skip
  · have h : ∀ i : Fin 3, (MemoryWriter.move.price (ConsumeRecord.remaining i) (prices 4)).val ≤ 4 :=
      by decide +kernel
    exact fun i => ⟨trivial,h i⟩
  · have h : ∀ i : Fin 3, (MemoryWriter.fill.price (i.val+1) (prices 4)).val ≤ 3 :=
      by decide +kernel
    exact fun i => ⟨trivial,h i⟩
  · have h : ∀ i : Fin 3, (charges (some i) (prices 4)).val ≤ 11 ∧
        (activation (some i) (prices 4)).val ≤ 11 := by decide +kernel
    rintro (_|i)
    · exact ⟨⟨trivial,by exact Nat.le_of_ble_eq_true rfl⟩,
        ⟨trivial,by exact Nat.le_of_ble_eq_true rfl⟩⟩
    · exact ⟨⟨trivial,(h i).1⟩,⟨trivial,(h i).2⟩⟩

theorem oneShort :
    ¬ Admitted (budget 215 13 11 4) 3 ∧ ¬ Admitted (budget 216 12 11 4) 3 ∧
    ¬ Admitted (budget 216 13 10 4) 3 ∧
    ∀ cap, ¬ Admitted (budget 216 13 cap 3) 3 := by
  refine ⟨fun h => ?_,fun h => ?_,fun h => ?_,fun cap h => ?_⟩
  · have bad : 216 ≤ 215 := h.accepted.2.2.1
    omega
  · have bad : 13 ≤ 12 := h.accepted.2.2.2
    omega
  · have bad : 11 ≤ 10 := (h.additional (some 0)).2.2
    omega
  · have bad : 4 ≤ 3 := (h.movePrice 0).2
    omega

theorem bounded (found : Option (Fin 3)) :
    (CResource.seqCombine (paths countLaw (prices 4) found)
      (.single ((prices 4).returning 3))).Fits ⟨11⟩ :=
  Admitted.paths_fit countLaw (prices 4) exactAdmission original 0 found

/-- The two allocations hold identical data, yet substituting the twin
as destination would move or clear the wrong object. -/
theorem wrongRoot :
    ¬ PointerAt (moveFrame original.id 0 7 (0 : Fin 3)) moveCall 0 twin 0 true ∧
    ¬ PointerAt (fillFrame original.id 0 (0 : Fin 3)) fillCall 0 twin 2 true := by
  have b := (bound exactAdmission entire (c := 7) (by decide)).2.2 0 (by decide +kernel)
  have m := b.2.2.2.1
  have f := b.2.2.2.2.2.2.1
  have ne : original.id ≠ twin.id := by decide
  exact ⟨fun wrong => ne (m.unique wrong).1,fun wrong => ne (f.unique wrong).1⟩

/-- Even after a new allocation, the saved root no longer names any
writable slice in the heap that freed it. -/
theorem staleRoot {count : Int} (r : CDynamicMemoryBlock replaced ⟨LibcBuffer.byte,count⟩)
    (off : Nat) : ¬ PointerAt (fillFrame original.id 0 (0 : Fin 3)) fillCall 0 r off true := by
  rintro ⟨slot,actual,held,_⟩
  change some (Traversal.VoidPtr,some 5) = some (Traversal.VoidPtr,some slot) at actual
  cases actual
  have eq : original.id = r.id := congrArg Prod.fst (Option.some.inj held)
  have live := r.live
  rw [← eq] at live
  change none = some _ at live
  contradiction

/-- Reusing the pre-move heap for the clear loses the shifted prefix,
even if the count and the whole write log are reported correctly. -/
theorem staleHeap (log : ConsumeRecord.History) :
    ¬ runs providers original 0 allBytes
      ⟨7,data,2,(ConsumeRecord.clearPlan entire 0 data).final,log⟩ := by
  intro bad
  have actual := (checked exactAdmission MemoryLibrary.publication bad).2.1
  have eq := (actual.unique prefixRemoved).2
  have wrong : some (7 : Int) = some 3 := congrArg (fun y => y original.id 0) eq
  contradiction

end Tests.RecordClient

namespace Tests.RecordClient.Native
open LeanC LeanC.MemoryLibrary LeanC.Native LeanC.Native.Heap LeanC.Native.Resource
open LeanC.Clight.IntegerModel LeanC.LibcScan
open Tests.ArgumentBinding Tests.ConsumeRecord
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable (xi : ExternalCalls) {ids : Blocks} {m : mem} {start n len : Nat} {xs : Bytes n}
    {c a b d : Int} {final : Contents}

def observed (ids : Blocks) (m : mem) (start n : Nat) (c : Int)
    (len : Nat) (a b d : Int) :=
  Returns standard LeanC.Native.RecordClient.bounds n xi (globalenv image) (.Internal client)
    [ptrValue LibcBuffer.byte (ids original.id) start,intValue .s32 c,intValue .u64 n] m
    (fun tr v after => tr = E0 ∧ v = intValue .u64 len ∧
      Heap.Initialized ids after original (0 : Fin 3) a ∧
      Heap.Initialized ids after original (1 : Fin 3) b ∧
      Heap.Initialized ids after original (2 : Fin 3) d)

theorem check (live : Realizes heap ids m) (known : Agrees heap data ids m)
    (s : LibcDifference.Slice data original start xs) (arg : InRange .s32 c)
    (expected : ConsumeRecord.Post data original start xs c len final)
    (first : final original.id 0 = some a) (second : final original.id 1 = some b)
    (third : final original.id 2 = some d) :
    observed xi ids m start n c len a b d := by
  intro k resume
  have run := exports.checkedClient clientExport valid s arg live known xi
  apply Total.weaken (run k resume)
  rintro _ _ ⟨⟨v,after,rfl,silent,eq,_,_,y,bytes,post⟩,paid⟩
  have agree : Agrees heap final ids after := (post.unique expected).2 ▸ bytes
  exact ⟨⟨_,after,rfl,silent,by rw [eq,expected.count_eq],agree original (0 : Fin 3) first,
    agree original (1 : Fin 3) second,agree original (2 : Fin 3) third⟩,paid⟩

/-- Execute the actual exported client against the five-function image.
Cover overlap, miss, the final delimiter, and an empty one-past slice. -/
theorem linked (initial : mem) :
    ∃ ids m, Realizes heap ids m ∧ Agrees heap data ids m ∧
      observed xi ids m 0 3 7 2 3 3 0 ∧
      observed xi ids m 0 3 42 3 7 3 3 ∧
      observed xi ids m 0 2 3 0 0 0 3 ∧
      observed xi ids m 3 0 7 0 7 3 3 := by
  obtain ⟨m,live,known⟩ := (contents_iff (Genv.to_senv (globalenv image).genv_genv) initial).mp valid
  exact ⟨frameBlock initial.nextblock,m,live,known,
    check _ live known entire (by decide) prefixRemoved bytes.1 bytes.2.1 bytes.2.2.1,
    check _ live known entire (by decide) absent rfl rfl rfl,
    check _ live known frontSlice (by decide) endsAtMatch.1
      endsAtMatch.2.1 endsAtMatch.2.2.1 endsAtMatch.2.2.2,
    check _ live known emptySlice (by decide) Tests.ConsumeRecord.empty rfl rfl rfl⟩

end Tests.RecordClient.Native
