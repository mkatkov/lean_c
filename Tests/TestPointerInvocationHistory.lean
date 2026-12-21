import Tests.TestPointerContractComposition

/-! A write-count clause on interchangeable address computations is
observable on the very execution that returns the payload. -/
namespace TestPointerInvocationHistory
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Resource
open LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Native.IntegerCall LeanC.CExpr.ComputesScalar
open LeanC.Contracts.Pointer TestPointerSubstitution TestPointerBudget TestPointerContractComposition
open Examples.WriteThrough Examples.WriteThrough.Effects Examples.NativeHeap
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof
attribute [local instance_reducible] TestPointerBudget.budget

/-- Both contracts and the delivered code refer to the same invocation.
The physical log is obtained from assignment states, including repeated
writes to a cell which already holds the new value. -/
def Checked (p : CExpr (ScopedDraft scope) (CPointerType element.type)) (log : Data → List Nat) :=
  ∃ out, ∃ call : Computes (invokeAt fn p argument) before (post out) (.number payload),
  ∃ h : call.Admitted (budget 46 2 16),
    Verified (budget 46 2 16) (invocation spec dest overwrite [depends]) call ∧
    (Verified (budget 46 2 16) (invocation spec dest overwrite [depends,three]) call ↔
      ∀ i, (log i).length = 3) ∧
    ∀ i, let ids := h.blocks i
         let g := globalenv h.image
         ∃ le m, Initialized ids m (array i) (source i) (payload i) ∧
           ∀ (xi : ExternalCalls) (f : function) (k : cont),
             let s := state.State f (h.deliver .nil measure).val k empty_env le m
             Total xi g s fun xs t =>
               Actual xi g s xs t ∧
               (∀ js, Stores g element (ids (array i).id) ((E0,s)::xs) js ↔ js = log i) ∧
               (∃ last after, t = .State f .Sskip k empty_env last after ∧
                 (PTree.get (tempId (Evaluation.firstSlot scope 0)) last).bind (observeInt .u16)
                   = some (payload i) ∧
                 Initialized ids after (array i) (dest i) (payload i)) ∧
               events xs = E0 ∧ Budget s xs t call.budget.1 call.budget.2 0

theorem checked {p : CExpr (ScopedDraft scope) (CPointerType element.type)} {mid pos}
    (ptr : Computes p before mid (.address pos))
    (ready : ptr.Admitted (cap 23 2)) (ok : Checks (ctx := cap 23 2) spec ptr)
    (price : Examples.CopyIndex.countLaw.covers
      (p.operationCharges none (prices fn Computed.observations)) ⟨8⟩) :
    Checked p (fun i => ptr.destinations i ++ overwrite.destinations i ++ [(dest i).val]) := by
  obtain ⟨out,call,h,more,logs⟩ := instances.1 ptr ready ok price
  have rule := verified_iff dest overwrite ok h more logs
  have plain := (rule []).mpr (by intro q mem; cases mem)
  have same : depends (actual call) :=
    shared.1 _ _ (LeanC.Contracts.Sequence.subset plain.toHolds) shared.2
  refine ⟨out,call,h,(rule _).mpr ?_,(rule _).trans ?_,?_⟩
  · intro q mem
    exact (List.mem_singleton.mp mem).symm ▸ same
  · constructor
    · intro all i
      exact (congrArg List.length (logs i)).symm.trans (all three (by simp) _ ⟨i,rfl⟩)
    intro count q mem
    simp at mem
    rcases mem with rfl | rfl
    · exact same
    rintro _ ⟨i,rfl⟩
    exact (congrArg List.length (logs i)).trans (count i)
  intro i ids g
  obtain ⟨le,m,entry⟩ := h.fromImage i Main.noProviders
  refine ⟨le,m,entry.2.2 _ _ (ite_eq_left ⟨rfl,rfl⟩),?_⟩
  intro xi f k s
  have start : call.entry ids i xi g empty_env le m := entry
  apply Total.weaken (h.implementsRecorded .nil measure (f := f) (c := k) (ready := start))
  rintro xs t ⟨path,record,⟨last,after,done,res⟩,quiet,cost,_⟩
  have all : More final (post out) := more.write dest payload
  exact ⟨path,fun js => (record js).trans (by rw [logs]),
    ⟨last,after,done,res.observe,res.agree _ _ (all i _ _ _ (final_reads i).2.1)⟩,quiet,cost⟩

theorem replacements :
    Checked address (fun i => [0,0,i.1.val]) ∧
    Checked alternative (fun i => [0,i.1.val,0,i.1.val]) := by
  obtain ⟨_,_,_,a,b,c,d,e,f⟩ := instances
  exact ⟨checked destination a b c,checked replacement d e f⟩

end TestPointerInvocationHistory
