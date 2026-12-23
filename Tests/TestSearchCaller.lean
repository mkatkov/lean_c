import LeanC.Contract.SearchRead
import Tests.TestSearchBudget
import Tests.TestSearchLowering

/-! End-to-end experiment for one registered search followed by a guarded
load. The source caller asks for the capped-history contract. -/
namespace Tests.SearchCaller

open LeanC LeanC.Contracts LeanC.LibcScan LeanC.Native.Heap
open Tests.LibcRegister Tests.CountedSubstitution Tests.SearchBudget

variable {h : CHeap scalarTarget} {w : Contents} {count needle : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {frame : Arguments.Frame} {time space cap : Nat}
    {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}

structure Checked (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (frame : Arguments.Frame) (needle : Int) (time space cap : Nat) : Prop where
  invocation : SearchUse ok a frame needle
  paid : GuardedRead.Paid (ctx n time space cap) searchCall slot

theorem checked_iff : Checked ok a frame needle time space cap ↔
    Arguments.Search frame searchCall ref start needle n ∧
      15 + 10*n ≤ time ∧ 4 ≤ space ∧ n+2 ≤ cap := by
  rw [← search_iff ok a,← paid_iff]
  exact ⟨fun u => ⟨u.invocation,u.paid⟩,fun h => ⟨h.1,h.2⟩⟩

theorem Checked.source (c : Checked ok a frame needle time space cap) :
    CContext.Satisfies (ctx n time space cap) (GuardedRead.spec start xs needle searchCall slot)
      (fun _ _ => False) (GuardedRead.runs w ref start xs needle slot)
      (GuardedRead.work searchCall slot) (GuardedRead.cells searchCall slot)
      (GuardedRead.charges searchCall slot) :=
  GuardedRead.search c.invocation (fun _ _ h => h) (fun _ h => h) c.paid

/-- The separate consumer history records exactly the load on a hit.
The standard cap is uniform over both arms. -/
theorem Checked.observation (c : Checked ok a frame needle time space cap) :
    ∃ visits : List Nat, visits.length ≤ n ∧ GuardedRead.runs w ref start xs needle slot
      ⟨(),needle,GuardedRead.value xs needle,needle,
        visits,(GuardedRead.address start (memchr xs needle)).toList⟩ := by
  obtain ⟨⟨_,s,z,t,visits,reads⟩,run,_,initial⟩ := c.source.covers () needle rfl
  change s = needle at initial
  subst s
  obtain ⟨answer,same⟩ := c.source.ensures _ run
  obtain ⟨bound,seen⟩ := c.source.history _ run
  change z = GuardedRead.value xs needle at answer
  change t = needle at same
  change reads = (GuardedRead.address start (memchr xs needle)).toList at seen
  subst z t reads
  exact ⟨_,bound,run⟩

open Tests.ArgumentBinding

theorem front_hit : Checked valid frontSlice (ArgumentBinding.frame 0 2) 7 35 4 4 :=
  ⟨search_admission.1,paid 2⟩

theorem hit_reads_once : ∃ visits, GuardedRead.runs data original 0 front 7 slot
    ⟨(),7,7,7,visits,[0]⟩ := by
  obtain ⟨visits,_,run⟩ := front_hit.observation
  unfold GuardedRead.value at run
  rw [answers.1] at run
  exact ⟨visits,run⟩

theorem empty_miss : Checked valid emptySlice (ArgumentBinding.frame 3 0) 7 15 4 2 :=
  ⟨empty_admission,paid 0⟩

theorem empty_skips : GuardedRead.runs data original 3 (n := 0) Fin.elim0 7 slot
    ⟨(),7,0,7,[],[]⟩ := by
  obtain ⟨visits,length,run⟩ := empty_miss.observation
  obtain rfl := List.eq_nil_of_length_eq_zero (Nat.eq_zero_of_le_zero length)
  have miss : memchr (n := 0) Fin.elim0 7 = none := by
    cases memchr (n := 0) Fin.elim0 7 with
    | none => rfl
    | some i => exact Fin.elim0 i
  unfold GuardedRead.value at run
  rw [miss] at run
  exact run

theorem one_past_rejected {x reads} :
    ¬ GuardedRead.Eval data original slot (GuardedRead.expr slot) (some 3) x reads := by
  intro ev
  obtain ⟨j,hj,_⟩ := read_some.mp ((GuardedRead.load_iff valid).mp ev).1
  have : j.val < 3 := j.isLt
  omega

def withZero := write data original ⟨1,by decide⟩ 0

private theorem zero_valid : ValidContents heap withZero :=
  valid.write original ⟨1,by decide⟩ (by change Clight.IntegerModel.InRange .u8 0; decide)

private theorem zero_slice : LibcDifference.Slice withZero original 1 (n := 1) (fun _ => 0) :=
  ⟨by decide,fun | ⟨0,_⟩ => rfl⟩

def zero_frame : Arguments.Frame where
  pointers := (ArgumentBinding.frame 1 1).pointers
  integers i := if i = 3 then some (.s32,256) else if i = 4 then some (.u64,1) else none
  separate i := by by_cases h : i = 2 <;> simp [ArgumentBinding.frame,h]

theorem zero_admitted : Checked zero_valid zero_slice zero_frame 256 25 4 3 := by
  exact checked_iff.mpr ⟨⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide,HEq.rfl⟩,
    ⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩,by decide⟩

/-- Conversion of 256 to U8 produces zero. The result is the same as
on a miss, but the consumer must read the byte at offset one. -/
theorem zero_hit :
    (∃ visits, GuardedRead.runs withZero original 1 (n := 1) (fun _ => 0) 256 slot
      ⟨(),256,0,256,visits,[1]⟩) ∧
    ¬ GuardedRead.Eval withZero original slot (GuardedRead.expr slot) none 0 [1] := by
  obtain ⟨visits,_,run⟩ := zero_admitted.observation
  have hit : memchr (n := 1) (fun _ => 0) 256 = some 0 := by decide +kernel
  unfold GuardedRead.value at run
  rw [hit] at run
  exact ⟨⟨visits,run⟩,fun ev => by cases ev⟩

open LeanC.Native LeanC.Native.Resource LeanC.Native.Parameters LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Lib.Maps
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The two output slots have different types. -/
def destination : CVarRef (ScopedDraft (LibcRegistry.callerScope compareLib ++
    [Traversal.VoidPtr,CInt32Type])) CInt32Type := ⟨6,rfl⟩

/-- Produce a matching heap and argument environment. Each source run
predicts the assigned value for every execution of this linked statement.
The source coverage proof supplies such a run even at length zero. -/
theorem Checked.deliver (c : Checked ok a frame needle time space cap) :
    ∃ initial m le, Genv.init_mem (Static.image ArgumentLowering.image) = some initial ∧
      let ids := frameBlock initial.nextblock
      Realizes h ids m ∧ Agrees h w ids m ∧
      SavedArguments.Matches (LibcRegistry.callerScope compareLib) frame ids le ∧
      ∀ r, Contracts.GuardedRead.runs w ref start xs needle slot r →
      ∀ (xi : ExternalCalls) (caller : function) (k : cont),
      Resource.Executes Resource.standard SearchLowering.cost n xi (globalenv ArgumentLowering.image)
        caller k empty_env le m (SearchLowering.code (tempId slot.toNat) (tempId destination.toNat))
        (fun tr out after => tr = E0 ∧ ∃ v,
          out = PTree.set (tempId destination.toNat) (intValue .s32 r.result) (PTree.set (tempId slot.toNat) v le) ∧
          LibcClient.result ref xs ids start needle m tr v after) := by
  obtain ⟨initial,init,realize⟩ := LibcRegister.covered LibcFunction.ready LibcDifference.ready
  obtain ⟨m,world,agree⟩ := realize ok
  obtain ⟨le,env⟩ := SavedArguments.matches_exists (LibcRegistry.callerScope compareLib)
    frame (frameBlock initial.nextblock)
  refine ⟨initial,m,le,init,world,agree,env,?_⟩
  intro r run xi caller k
  have eq : r.result = Contracts.GuardedRead.value xs r.initial := (c.source.ensures r run).1
  rw [eq,show r.initial = needle from c.source.allowed r run]
  exact SearchLowering.search ok a c.invocation env world agree (PTree.gempty _ _) xi caller k _ _

end Tests.SearchCaller
