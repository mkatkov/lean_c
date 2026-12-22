import Tests.TestAllocationSequenceHistory
import LeanC.Native.Contract.Lifetime

/-! Exact peak above the entry memory for a finite history of grants,
resizes and releases. A released block may have been live already at entry.
Reuse the existing prepared statements and Clight execution rules. -/
namespace TestAllocationLifetimeHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource LeanC.Native.Heap
open LeanC.Native.AllocationHistory
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt zOfInt_intOfZ)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {base m : mem} {p : Nat} {xs : History} {xi : ExternalCalls}

open Examples.NativeAdmission (Input request response decision code slots bindings monitored rules)
open Examples.NativeHeap (element)

variable {i : Input} {h : CHeap scalarTarget} {ids : Blocks} {contents : Contents}
    {le : temp_env} {fn : function} {k : cont}

/-- Bind the prepared release to the allocation's actual result temporary. -/
abbrev scope := slots ++ [CInt32Type,CInt32Type,CPointerType element.type]
def saved : CVarRef (ScopedDraft scope) (CPointerType element.type) := ⟨5,rfl⟩
theorem ready : PreparedRelease (CExpr.constantLimits scope) saved :=
  prepareRelease _ saved
def dropCode := (ready.deliver .nil).val

private theorem one (account : Account base xs m [] p) (on : decision i ≠ 0)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (init : IntegerMatches ((bindings i).inScope slots) le) :
    let n := offset element i.1.val.toNat
    Total xi allocatorGlobals (.State fn code k empty_env le m) fun ys last =>
      ys.length ≤ 6 ∧ events ys = E0 ∧
      ∃ h' : CHeap scalarTarget, ∃ r : CDynamicMemoryBlock h' (request i),
        h'.liveCells = h.liveCells + i.1.val.toNat ∧
        ∃ ids' contents' next after,
        last = .State fn .Sskip k empty_env next after ∧
        Realizes h' ids' after ∧ Agrees h' contents' ids' after ∧
        IntegerMatches ((bindings i).inScope slots) next ∧
        PTree.get (resultId slots) next = some (.Vptr (ids' r.id) Ptrofs.zero) ∧
        ids' r.id = m.nextblock ∧
        Account base (xs ++ ys) after (addresses m.nextblock n) (max p (n+8)) := by
  intro n
  obtain ⟨h',out⟩ := h.allocate .fresh (request i) (response i)
  obtain ⟨_,_,exec⟩ := AllocationHistory.fresh (xi := xi) (fn := fn) (k := k)
    (ge := allocatorGlobals) (e := empty_env)
    monitored rules i world @agree out init (fun _ => ⟨rfl,tempId 0,rfl,rfl⟩)
  apply Total.weaken exec
  rintro ys _ ⟨⟨path,⟨next,after,rfl,post⟩,_⟩,cost⟩
  obtain ⟨ref,got⟩ := (monitored.decision.agrees i out).mp on
  rcases post with ⟨r,ok,silent,rfl,new,match',same,other,_⟩ | ⟨absent,_⟩
  · let mapped := install ids h.nextId m.nextblock
    have block : mapped r.id = m.nextblock := by
      unfold mapped install
      erw [ite_eq_left (out.fresh_generation ok).1]
    refine ⟨cost.1,silent,h',r,?_,mapped,_,_,after,rfl,new,match',?_,PTree.gss ..,block,?_⟩
    · rw [monitored.live i out,cells,ite_eq_right on]
    · intro j kind z found
      erw [PTree.gso _ _ (result_fresh (bindings i) slots j kind z found)]
      exact init _ _ _ found
    · have reg : Region after (mapped r.id) n := new.live _ _ r.live
      rw [block] at reg
      have fit : Fits m ys (n+8) := by
        have space := cost.2.1.space
        change Fits m ys (max (n+8) 0) at space
        exact space
      simpa only [List.nil_append,List.length_nil,Nat.zero_add] using
        account.grant path rfl (show memoryOf (state.State fn .Sskip k empty_env _ after) = after from rfl)
          reg same (fun x hx ne => other x hx (fun e => ne (e.trans block))) fit
  · rw [got] at absent
    contradiction

/-- The same granted U16 request on both sides of a prepared free.
This is a test of statement composition in the allocator environment.
The peak counts bytes above entry. Source cells go from zero to k, back
to zero and finally to k, with a different block at the second grant. -/
theorem reuse (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let n := offset element i.1.val.toNat
    let start := state.State fn (.Ssequence code (.Ssequence dropCode code)) k empty_env
      (Examples.NativeAdmission.inputs i) m
    Total xi allocatorGlobals start fun xs last =>
      Actual xi allocatorGlobals start xs last ∧ events xs = E0 ∧
      Budget start xs last 19 (n+8) (n+8) ∧
      (∀ cap, Fits m xs cap ↔ n+8 ≤ cap) ∧
      ∃ pre post v, let mid := memoryOf v
        xs = pre ++ (E0,v) :: post ∧ Dead mid m.nextblock ∧ Extra m mid 0 ∧
        Account m (pre ++ [(E0,v)]) mid [] (n+8) ∧
        Account m xs (memoryOf last) (addresses mid.nextblock n) (n+8) ∧
        m.nextblock ≠ mid.nextblock ∧
        ∃ h₁ : CHeap scalarTarget, ∃ r : CDynamicMemoryBlock h₁ (request i),
          h₁.liveCells = i.1.val.toNat ∧ (h₁.free r).liveCells = 0 ∧
          ∃ h₂ : CHeap scalarTarget, ∃ ids, h₂.liveCells = i.1.val.toNat ∧ Realizes h₂ ids (memoryOf last) := by
  intro n start
  apply Total.record
  let le := Examples.NativeAdmission.inputs i
  let s := state.State fn code (.Kseq (.Ssequence dropCode code) k) empty_env le m
  refine Total.step ⟨E0,s,(Main.begin_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence ..).mp step
  have left := one (fn := fn) (k := .Kseq (.Ssequence dropCode code) k) (xi := xi)
    ((Account.empty m).tick s rfl) on
    (Realizes.empty (target := scalarTarget) (fun _ => m.nextblock) m)
    (@Agrees.empty _ (fun _ => m.nextblock) m)
    (IntegerBindings.restrict (Examples.NativeAdmission.inputs_match i) slots)
  apply Total.thenDo left
  rintro ys _ ⟨lenY,silentY,h₁,r,cells₁,ids,contents,le',after,rfl,world,agree,init,ptr,block,first⟩
  let t := state.State fn (.Ssequence dropCode code) k empty_env le' after
  refine Total.step ⟨E0,t,(Main.resume_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence ..).mp step
  let u := state.State fn dropCode (.Kseq code k) empty_env le' after
  refine Total.step ⟨E0,u,(Main.begin_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.begin_sequence ..).mp step
  obtain ⟨_,_,free⟩ := AllocationHistory.release (xi := xi) (ge := allocatorGlobals)
    (fn := fn) (k := .Kseq code k) (e := empty_env) (le := le')
    ready .nil r world @agree ⟨rfl,tempId 1,rfl,rfl⟩ ptr
  apply Total.thenDo free
  rintro zs _ ⟨⟨_,⟨leNext,mid,rfl,silentZ,eq,kept,match',gone,none,same⟩,_⟩,cost⟩
  subst leNext
  let v := state.State fn code k empty_env le' mid
  refine Total.step ⟨E0,v,(Main.resume_sequence ..).mpr ⟨rfl,rfl⟩⟩ ?_
  intro tr tmp step
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence ..).mp step
  rw [block] at same gone
  have quiet : Fits after zs 0 := cost.2.1.space
  have reset := (((first.tick t rfl).tick u rfl).release same gone none quiet).tick v rfl
  erw [cleared,Nat.zero_max] at reset
  have retired := kept.valid r.id r.id_lt_next
  rw [block] at retired
  have total := one (fn := fn) (k := k) (xi := xi) reset on kept @match' init
  apply Total.weaken total
  rintro ws _ ⟨lenW,silentW,h₂,_,cells₂,finalIds,_,lastTemps,lastMem,rfl,finalWorld,_,_,_,_,account⟩
  rw [Nat.max_self] at account
  have zero : (h₁.free r).liveCells = 0 := by
    have loss : (h₁.free r).liveCells + i.1.val.toNat = h₁.liveCells :=
      CHeap.free_size r (fun r => r.count.toNat)
    change h₁.liveCells = 0 + i.1.val.toNat at cells₁
    omega
  erw [zero,Nat.zero_add] at cells₂
  change h₁.liveCells = 0 + i.1.val.toNat at cells₁
  rw [Nat.zero_add] at cells₁
  simp only [List.cons_append,List.append_assoc,List.nil_append] at account reset
  have admissible := Account.budget_iff (s := start)
    (t := .State fn .Sskip k empty_env lastTemps lastMem) account 19 (n+8) (n+8)
  refine ⟨?_,admissible.mpr ⟨?_,Nat.le_refl _,?_⟩,account.peak,
    (E0,s) :: (ys ++ (E0,t) :: (E0,u) :: zs),ws,v,?_,gone,(reset.exit 0).mpr (Nat.le_refl _),
    ?_,account,?_,h₁,r,cells₁,zero,h₂,finalIds,cells₂,finalWorld⟩
  · simp only [events,events_append,silentY,silentZ,silentW]
    rfl
  · have lenZ : zs.length ≤ 3 := cost.1
    simp only [List.length_cons,List.length_append]
    omega
  · simp [addresses,n]
  · simp [List.append_assoc,s,t,u,v,le]
  · simp only [List.cons_append,List.append_assoc]
    exact reset
  · intro eq
    rw [eq] at retired
    exact Nat.lt_irrefl _ retired

/-- The two schedules use identical allocations. Taking the maximum
of their local peaks misses overlap, and summing misses reuse. -/
theorem schedules (on : decision i ≠ 0) (m : mem) (xi : ExternalCalls) (fn : function) (k : cont) :
    let size := i.1.val.toNat * 2 + 8
    let start := fun c => state.State fn (.Ssequence code c) k empty_env
      (Examples.NativeAdmission.inputs i) m
    ∃ xs ys s t, Actual xi allocatorGlobals (start code) xs s ∧
      Actual xi allocatorGlobals (start (.Ssequence dropCode code)) ys t ∧
      (∀ cap, Fits m xs cap ↔ size + size ≤ cap) ∧
      (∀ cap, Fits m ys cap ↔ size ≤ cap) ∧
      ¬ Fits m xs size ∧ Fits m ys size := by
  intro size start
  obtain ⟨_,_,_,_,_,run⟩ := TestAllocationSequenceHistory.twice on m xi fn k
  obtain ⟨xs,s,_,left,_,_,high,_⟩ := run.execution
  obtain ⟨ys,t,_,right,_,_,low,_⟩ := (reuse on m xi fn k).execution
  refine ⟨xs,ys,s,t,left,right,high,low,?_,(low _).mpr (Nat.le_refl _)⟩
  intro tooSmall
  have wrong : size + size ≤ size := (high _).mp tooSmall
  unfold size at wrong
  omega

end TestAllocationLifetimeHistory
