import LeanC.Contract.BindingAdmission
import LeanC.Contract.ContinuationSource
import Tests.TestRegisteredSearch
import Tests.TestArgumentBinding

/-! Two calls to one registered provider. Search the prefix of length n
for the argument, then search n+1 bytes for 3. On a second hit read
through the first result if present. Otherwise test it for null. -/
namespace Tests.RegisteredComposition
open LeanC LeanC.LocalBinding LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Heap
open Tests.LibcRegister Tests.ArgumentBinding

abbrev provider := LocalSearch.pointer .isNull
abbrev savedScope := provider.scope ++ [Traversal.VoidPtr]

def increment : IntegerTerm (ScopedDraft savedScope) (.fixed .u64) :=
  .ring .sumOp .u64 rfl (.temp ⟨4,rfl⟩) (.literal .u64 1 (by decide))

theorem increment_value (n : Nat) (x : Int) (len : InRange .u64 n)
    (fits : InRange .u64 (n+1 : Nat)) :
    increment.Evaluates (provider.inputs n x) (n+1 : Nat) := by
  have one : InRange .u64 1 := by decide
  refine .ring _ _ (.temp _ rfl len) (.literal _ _ one) ?_
  rw [ringAt,convert_preserves len,convert_preserves one]
  change some (convertInt .u64 ((n : Int)+1)) = _
  rw [← Int.natCast_succ,convert_preserves fits]

def request : provider.Request savedScope where
  provider := ⟨1,rfl⟩
  slot := rfl
  buffer := ⟨2,rfl⟩
  base := rfl
  key := .literal .s32 3 (by decide)
  count := increment
  needle _ _ := 3
  size n := n+1
  arguments n x len _ fits := ⟨.literal _ _ (by decide),increment_value n x len fits⟩

def block : provider.Block := Pointer.finish (.save request (.observe _ _ .readByte))

theorem inventory : block.body.calls = [searchSite,searchSite] ∧ block.body.nested = [] :=
  ⟨rfl,block.inventory.2⟩

theorem measured (n : Nat) :
    block.body.work.val n = 27 + 10*(n+(n+1)) ∧ block.body.cells.val n = 9 := by
  change (searchCall.resource CExpr.work).val n +
    ((request.call.resource CExpr.work).val (n+1) + 10) + 1 = _ ∧
    max ((searchCall.resource CExpr.scratch).val n)
      (max ((request.call.resource CExpr.scratch).val (n+1)) 0) + 2 + 3 = _
  rw [(searchCall.standard n).1,(searchCall.standard n).2,
      (request.call.standard (n+1)).1,(request.call.standard (n+1)).2]
  change exprTimeFn searchCall n + (exprTimeFn searchCall (n+1) + 10) + 1 = _ ∧
    max (exprMemFn searchCall n) (max (exprMemFn searchCall (n+1)) 0) + 2 + 3 = _
  rw [LibcPrice.time_eq,LibcPrice.time_eq,LibcPrice.space_eq,LibcPrice.space_eq]
  exact ⟨by omega,rfl⟩

open LeanC.LibcLimits

private theorem activation (calls : List Type → CallSite → ExactCount) (k : Nat) :
    LibcRegistry.body k {loads with invoke := calls} = LibcRegistry.body k loads :=
  LibcRegistry.reprice_activation _ rfl _ _ _ _

theorem priced (n : Nat) (calls : List Type → CallSite → ExactCount := loads.invoke) :
    (block.body.usingProvider Traversal.search.price n {loads with invoke := calls}).val =
      n+(n+1)+3 := by
  let model := {loads with invoke := calls}
  change (0 + (0 + (0 + ((LibcRegistry.body n model).val + 1)))) +
    ((0 + (0 + (0 + ((LibcRegistry.body (n+1) model).val + 1)))) + 1) + 0 = _
  unfold model
  rw [activation calls n,activation calls (n+1),LibcRegistry.body_loads,LibcRegistry.body_loads]
  omega

theorem growth : JointComplexity.linearConstant block.body.work block.body.cells := by
  constructor
  · refine ⟨57,0,fun n _ => ?_⟩
    change block.body.work.val n ≤ 57 * max n 1
    rw [(measured n).1]
    omega
  · exact BigO.const_le_one _ (K := 9) (fun n => Nat.le_of_eq (measured n).2)

open Examples.CopyIndex (countLaw)

/-- The client's i-th search has allowance n+i, where i counts live
results. Coverage below checks this policy against the argument terms. -/
def prices (n : Nat) : SourceCharges ExactCount :=
  {loads with invoke := fun scope site =>
    (SizedCall.quote searchSite.slot Traversal.search.price id
      (n + (scope.length - provider.scope.length)) loads).invoke scope site}

def limits (n t m cap : Nat) :=
  ((ScopedDraft.empty provider.scope).requiring (fun w s =>
    JointComplexity.linearConstant w s ∧ w.val n ≤ t ∧ s.val n ≤ m)).limiting
      (prices n) countLaw ⟨cap⟩

def ctx (n : Nat) := limits n (20*n+37) 9 (2*n+4)

def bytes (i : Nat) : Int := if i = 0 then 7 else 3

theorem safe {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {start xs n x} :
    block.Safe w ref start xs n x := ⟨trivial,fun _ _ _ => rfl⟩

theorem ready : block.Prepared ctx := by
  refine ⟨⟨heap,data,3,original,0,1,bytes,7,valid,by decide,frontSlice,safe⟩,?_,?_,?_⟩
  · intro n
    apply block.body.paidOfWhole
    · intro w m bound
      refine ⟨trivial,SourceRequirement.downward growth bound,?_,?_⟩
      · exact Nat.le_trans (bound n).1 (by rw [(measured n).1]; omega)
      · exact Nat.le_trans (bound n).2 (Nat.le_of_eq (measured n).2)
    · intro l r both
      have le : (l (prices n)).val + (r (prices n)).val ≤ 2*n+4 := both.1.2
      exact ⟨⟨⟨trivial,Nat.le_trans (Nat.le_add_right _ _) le⟩,
          ⟨trivial,Nat.le_trans (Nat.le_add_right _ _) le⟩⟩,
        ⟨⟨trivial,Nat.le_trans (Nat.le_add_left _ _) le⟩,
          ⟨trivial,Nat.le_trans (Nat.le_add_left _ _) le⟩⟩⟩
    · have le : (block.body.usingProvider Traversal.search.price n loads).val ≤ 2*n+4 := by
        rw [priced n]; omega
      exact ⟨⟨trivial,le⟩,⟨trivial,le⟩⟩
  · intro n
    refine ⟨⟨trivial,?_⟩,⟨trivial,?_⟩,trivial⟩
    · change (LibcRegistry.body n (prices n)).val ≤ (LibcRegistry.body n loads).val
      exact Nat.le_of_eq (congrArg ExactCount.val (activation (prices n).invoke n))
    · change (LibcRegistry.body (n+1) (prices n)).val ≤ (LibcRegistry.body (n+1) loads).val
      exact Nat.le_of_eq (congrArg ExactCount.val (activation (prices n).invoke (n+1)))
  · intro n
    refine ⟨trivial,?_⟩
    exact Nat.le_of_eq ((priced n (prices n).invoke).trans (by change _ = 2*n+4; omega))

def definition : CFunc.{0} := .withBinding block.body (.continued block ready)
def program := declarations.addFunction definition
theorem found : programFindFunc program 2 = some definition := rfl
theorem registered : ProgramMeetsSpec program :=
  CProgram.appendBinding LibcRegister.registered (.continued block ready) (by
    intro s member
    rw [inventory.1] at member
    simp only [List.mem_cons,List.not_mem_nil,or_false,or_self] at member
    subst s
    rfl)

theorem installed (n : Nat) :
    ((registered.prices loads n).invoke provider.scope
      ⟨2,definition.signature,definition.declaredTime,definition.declaredMem⟩).val = 2*n+4 := by
  rw [registered.lookupPrice loads n found .binding]
  unfold definition
  rw [registered.bindingPrice loads n found]
  have providerFound : programFindFunc program 1 = some searchDecl := rfl
  have eq := block.body.usingProvider_all registered loads n providerFound
    (by simp [inventory.1]; rfl) (activation := Traversal.search.price) rfl
  rw [← eq,priced n]
  omega

theorem preserved : block.answer bytes 1 7 = 7 := by decide +kernel

theorem records : definition.calls = [searchSite,searchSite] := inventory.1

theorem sourceHistory :
    ∃ log, block.runs data original 0 bytes 1 7 ⟨(),data,7,data,log⟩ ∧
      log.reads = [0] ∧ log.visits.length = 2 := by
  have ok := block.source (xs := bytes) (n := 1) ready valid frontSlice (by decide : InRange .s32 7) safe
  obtain ⟨⟨⟨⟩,_,result,final,⟨logs,reads,changes⟩⟩,run,_,rfl⟩ := ok.covers () data ⟨rfl,valid,by decide,frontSlice,safe⟩
  have post : result = block.answer bytes 1 7 ∧ final = data := ok.ensures _ run
  obtain ⟨rfl,rfl⟩ := post
  have hist := ok.history _ run
  have visits : Pointer.Continues.History [1,2] logs := hist.1
  rw [preserved] at run
  refine ⟨⟨logs,reads,changes⟩,run,hist.2.1.trans ?_,?_⟩
  · change (block.selected bytes 1 7).reads (Contracts.GuardedRead.address 0
      (LibcScan.memchr (Pointer.take bytes 1) 7)) = [0]
    decide +kernel
  change logs.length = 2
  cases visits with
  | cons _ tail => cases tail with
    | cons _ last => cases last; rfl

theorem secondMiss : block.answer (fun _ => 7) 1 7 = 0 := by decide +kernel

theorem wrongCount (n : Nat) (x : Int) (len : InRange .u64 n)
    (fits : InRange .u64 (n+1 : Nat)) :
    ¬ request.count.Evaluates (provider.inputs n x) n := by
  intro other
  have eq := Int.ofNat_inj.mp (Option.some.inj
    (other.correct.symm.trans (increment_value n x len fits).correct))
  omega

theorem missingCell (n : Nat) :
    ¬ block.body.Paid (limits n (20*n+37) 8 (2*n+4)) := by
  intro paid
  have le : block.body.cells.val n ≤ 8 := (block.body.accepted paid).1.2.2.2
  rw [(measured n).2] at le
  omega

theorem missingStep (n : Nat) :
    ¬ block.body.Paid (limits n (20*n+36) 9 (2*n+4)) := by
  intro paid
  have le : block.body.work.val n ≤ 20*n+36 := (block.body.accepted paid).1.2.2.1
  rw [(measured n).1] at le
  omega

theorem missingLoad (n : Nat) :
    ¬ block.body.Paid (limits n (20*n+37) 9 (2*n+3)) := by
  intro paid
  have le : (block.body.usingProvider Traversal.search.price n loads).val ≤ 2*n+3 :=
    (block.body.accepted paid).2.2
  rw [priced n] at le
  omega

theorem shortSlice : ¬ LibcDifference.Slice data original 0
    (Pointer.take bytes (block.checked.extent 3)) := by
  intro ok
  exact absurd ok.1 (by decide)

end Tests.RegisteredComposition
