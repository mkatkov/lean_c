import LeanC.Contract.LiveBinding
import LeanC.Contract.SearchResult
import Tests.TestArgumentBinding
import Tests.TestBackendBoundary
import Tests.TestJointComplexity
import Tests.TestSearchBudget

/-! Can two checked uses of one provider expose both results to a
higher-order observer? Check the actual traversals over one unchanged
source heap. The frames at each call are inputs. Constructing those
frames and compiling a consumer are separate obligations. -/
namespace Tests.SearchComposition
open LeanC LeanC.Contracts LeanC.BoundedScan LeanC.LibcScan LeanC.Native.Heap
open Tests.LibcRegister Tests.CountedSubstitution
open GuardedRead (address)
open LiveBinding (Live live_self)

variable {h : CHeap scalarTarget} {w : Contents} {count x y : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {start n m : Nat} {xs : Bytes n} {ys : Bytes m}
    {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    {b : LibcDifference.Slice w ref start ys} {before after : Arguments.Frame}

/-- Any predicate on the two saved addresses can be checked on the
reference answers. Quantifying over actual runs requires both first-hit
postconditions. The reverse implication from executions to the reference
property needs coverage of both calls. -/
theorem observe_iff (first : SearchUse ok a before x) (second : SearchUse ok b after y)
    (seen : Option Nat → Option Nat → Prop) :
    (∀ p q s t u v,
      traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start) ⟨(),x,p,s,u⟩ →
      traversals (LibcLoop.inv ys) (LibcLoop.body ref ys start) ⟨(),y,q,t,v⟩ →
      let left := address start (p.map Prod.fst)
      let right := address start (q.map Prod.fst)
      s = x ∧ t = y ∧ (u ++ v).length ≤ n + m ∧
        Live ref ref left ∧ Live ref ref right ∧ seen left right) ↔
    seen (address start (memchr xs x)) (address start (memchr ys y)) := by
  constructor
  · intro all
    obtain ⟨p,s,u,run,eq,_⟩ := first.searchResult (fun _ _ h => h.1)
    obtain ⟨q,t,v,run',eq',_⟩ := second.searchResult (fun _ _ h => h.1)
    rw [← eq,← eq']
    exact (all p q s t u v run run').2.2.2.2.2
  · intro yes p q s t u v run run'
    have left := first.published.holds
    have right := second.published.holds
    have eq := (first.searchResult_of_run (fun _ _ h => h.1) run).1
    have eq' := (second.searchResult_of_run (fun _ _ h => h.1) run').1
    dsimp only
    rw [eq,eq',List.length_append]
    exact ⟨(left.ensures _ run).2,(right.ensures _ run').2,
      Nat.add_le_add (left.history _ run) (right.history _ run'),live_self a,live_self b,yes⟩

/-- The two checked count operands set their own prices. Scratch is
reusable. This bound excludes changing the argument frame, holding the
results and computing a result from the saved addresses. -/
theorem paths (first : SearchUse ok a before x) (second : SearchUse ok b after y) :
    ((searchCall.usage n).seq (searchCall.usage m)).Fits (16 + 10*(n+m)) 4 ∧
    (CResource.seqCombine (LibcPrice.paths compareLib n) (LibcPrice.paths compareLib m)).Fits
      ⟨n+m+2⟩ := by
  obtain ⟨_,left⟩ := first.charged
  obtain ⟨_,right⟩ := second.charged
  have paid := SizedCall.seq_fits left right ⟨n+m+2⟩
    ((LibcPrice.seq_iff compareLib n m _).mpr (Nat.le_refl _))
  exact ⟨paid.1.relax (by omega) (by decide),paid.2⟩

/-- Use the same input of size n+1 for both calls and consider the
prefix of length n first. The complete slice supplies its entry proof. -/
theorem shorter {all : Bytes (n+1)} (full : LibcDifference.Slice w ref start all) :
    LibcDifference.Slice w ref start (n := n) (fun i => all i.castSucc) :=
  ⟨Nat.le_trans (Nat.add_le_add_left (Nat.le_succ _) _) full.1,fun i => full.2 i.castSucc⟩

def work : StepCost :=
  CResource.seqCombine (exprTimeCost searchCall) ⟨fun n => exprTimeFn searchCall (n+1)⟩

def savedCells : CellCost :=
  let scratch := CResource.seqCombine (exprMemCost searchCall) ⟨fun n => exprMemFn searchCall (n+1)⟩
  ⟨fun n => scratch.val n + 2⟩

theorem costs (n : Nat) : work.val n = 16 + 10*(n+(n+1)) ∧ savedCells.val n = 6 := by
  change exprTimeFn searchCall n + exprTimeFn searchCall (n+1) = _ ∧
    max (exprMemFn searchCall n) (exprMemFn searchCall (n+1)) + 2 = _
  simp only [searchCall,LibcPrice.time_eq,LibcPrice.space_eq]
  omega

/-- Derive the complexity of the pair by substitution, without a
second classification of the combined formula. The single call is
bounded by the existing guarded search in both dimensions. -/
theorem complexity : JointComplexity.linearConstant work savedCells := by
  have call : JointComplexity.linearConstant (exprTimeCost searchCall) (exprMemCost searchCall) := by
    refine SourceRequirement.downward (SourceRequirement.certificates.mpr
      ⟨⟨SearchBudget.timeSpec⟩,⟨SearchBudget.memorySpec⟩⟩) ?_
    intro n
    rw [(SearchBudget.standard n).1,(SearchBudget.standard n).2]
    change exprTimeFn searchCall n ≤ _ ∧ exprMemFn searchCall n ≤ _
    simp only [searchCall,LibcPrice.time_eq,LibcPrice.space_eq]
    omega
  have shift : BigO (fun n => n+1) id := by
    refine ⟨2,0,fun n _ => ?_⟩
    change n+1 ≤ 2 * max n 1
    omega
  exact SourceRequirement.keeping 2 (SourceRequirement.sequence call (JointComplexity.resized shift call))

/-- Reserving both destination cells throughout the block adds two
live cells to every path. -/
theorem prefix_paths {all : Bytes (n+1)} {full : LibcDifference.Slice w ref start all}
    (first : SearchUse ok (shorter full) before x)
    (second : SearchUse ok full after y) :
    (∀ t s, ((searchCall.usage n).seq (searchCall.usage (n+1))) t s →
      t ≤ work.val n ∧ s + 2 ≤ savedCells.val n) ∧
    (CResource.seqCombine (LibcPrice.paths compareLib n) (LibcPrice.paths compareLib (n+1))).Fits
      ⟨n+(n+1)+2⟩ := by
  rw [(costs n).1,(costs n).2]
  obtain ⟨paid,extra⟩ := paths first second
  exact ⟨fun _ _ h => ⟨(paid.2 h).1,Nat.add_le_add_right (paid.2 h).2 2⟩,extra⟩

/-- Both calls use the very same expression. If the length changes,
the supplier of its arguments must establish a new frame. -/
theorem must_update {all : Bytes (n+1)} {full : LibcDifference.Slice w ref start all}
    (first : SearchUse ok (shorter full) before x)
    (second : SearchUse ok full after y) : before ≠ after := by
  rintro rfl
  exact Nat.ne_of_lt (Nat.lt_succ_self n)
    (Arguments.Search.unique first.arguments second.arguments).2.2.2

/-- A second provider has to resolve even when the first slot is correct. -/
theorem missing_provider {p : CProgram.{0}} {f : CFunc.{0}} (atSlot : f ∈ programFuncs p)
    {site : CallSite} (missing : programFindFunc p site.slot = none)
    (calls : f.calls = [searchSite,site]) : ¬ ProgramMeetsSpec p := by
  intro spec
  obtain ⟨_,found,_⟩ := spec.call_binding atSlot (show site ∈ f.calls by simp [calls])
  rw [missing] at found
  contradiction

open ArgumentBinding

/-- First search [7] for 7, then [7,3] for 3. Both calls hit, so
testing only for null would fail to expose an overwritten first result. -/
def updated : Arguments.Frame where
  pointers := (frame 0 2).pointers
  integers i := if i = 3 then some (.s32,3) else (frame 0 2).integers i
  separate i := by by_cases h : i = 2 <;> simp [frame,h]

theorem distinguish :
    SearchUse valid (shorter (n := 1) frontSlice) (frame 0 1) 7 ∧
    SearchUse valid frontSlice updated 3 ∧
    ∀ p q s t u v,
      traversals (LibcLoop.inv (n := 1) (fun i => front i.castSucc))
        (LibcLoop.body original (fun i : Fin 1 => front i.castSucc) 0) ⟨(),7,p,s,u⟩ →
      traversals (LibcLoop.inv front) (LibcLoop.body original front 0) ⟨(),3,q,t,v⟩ →
      address 0 (p.map Prod.fst) = some 0 ∧ address 0 (q.map Prod.fst) = some 1 := by
  have first : SearchUse valid (shorter (n := 1) frontSlice) (frame 0 1) 7 :=
    (search_iff ..).mpr
      ⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide,HEq.rfl⟩,⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩
  have second : SearchUse valid frontSlice updated 3 :=
    (search_iff ..).mpr
      ⟨⟨2,rfl,rfl,by decide⟩,⟨3,rfl,rfl,by decide,HEq.rfl⟩,⟨4,rfl,rfl,by decide,HEq.rfl⟩,rfl⟩
  have obs := (observe_iff first second (fun p q => p = some 0 ∧ q = some 1)).mpr (by decide +kernel)
  exact ⟨first,second,fun p q s t u v l r => (obs p q s t u v l r).2.2.2.2.2⟩

end Tests.SearchComposition
