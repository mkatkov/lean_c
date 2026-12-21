import Tests.TestPointerInvocationHistory
import Tests.TestCallerBoundary

/-! Can an extension compare complete executions, including the final
partial contents? Use only the admitted entry, physical assignment log,
result slot and readback at written cells to identify each target run. -/
namespace TestPointerExtensionTransport
open LeanC LeanC.Contracts LeanC.Contracts.Pointer LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Resource LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Native.IntegerCall LeanC.CExpr.ComputesScalar
open TestPointerContractComposition TestCallerBoundary
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

section
variable {scope : List Type} {I : Type} {ctx : ScopedDraft scope}
    {κ : IntKind} {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {initial final : I → Contents}
    {a : CExpr (ScopedDraft scope) (fixedDecl κ).type} {z : I → Int}
    {run : Evaluation writer root inputs ref start a initial final (.number z)}

/-- Each logged index still has a known value at exit, including
repeated stores. The last store need not be the one witnessing membership. -/
private theorem written {α : Type} [IsCType α] {e : CExpr (ScopedDraft scope) α} {answer}
    (ev : Evaluation writer root inputs ref start e initial final answer)
    (i : I) (j : Nat) (hit : j ∈ ev.destinations i) :
    j < (len i).toNat ∧ ∃ x, final i (ref i).id j = some x := by
  induction ev with
  | integer | base => cases hit
  | read _ _ ih => exact ih hit
  | shift p x _ _ l r =>
    by_cases later : j ∈ x.destinations i
    · exact r later
    rw [frame x i _ _ (.inr later)]
    exact l ((List.mem_append.mp hit).resolve_right later)
  | @call _ _ _ _ _ v cell p x l r =>
    unfold Heap.write
    by_cases last : j = (cell i).val
    · subst j
      exact ⟨(cell i).isLt,_,ite_eq_left ⟨rfl,rfl⟩⟩
    simp only [last,and_false,ite_false]
    by_cases later : j ∈ x.destinations i
    · exact r later
    rw [frame x i _ _ (.inr later)]
    simp only [Evaluation.destinations,List.mem_append,List.mem_singleton,later,last,
      or_false] at hit
    exact l hit

/-- Retain the entry description outside the observed write set. Within
it, recover the value from the final bytes. Unknown untouched cells remain
unknown, regardless of what else the target memory contains. -/
def Readback {h : CHeap scalarTarget} {n : Int} {d : ScalarDecl}
    (r : CDynamicMemoryBlock h ⟨d,n⟩) (before : Contents) (ids : Blocks)
    (m : mem) (js : List Nat) (after : Contents) :=
  (∀ g j, g ≠ r.id ∨ j ∉ js → after g j = before g j) ∧
  ∀ j ∈ js, ∃ (lt : j < n.toNat), ∃ x, Initialized ids m r ⟨j,lt⟩ x ∧ after r.id j = some x

theorem readback_iff {i ids m} (ev : Evaluation writer root inputs ref start a initial final (.number z))
    (agree : Agrees (heap i) (final i) ids m) (out : Contents) :
    Readback (ref i) (initial i) ids m (ev.destinations i) out ↔ out = final i := by
  constructor
  · rintro ⟨outside,loaded⟩
    funext g j
    by_cases hit : g = (ref i).id ∧ j ∈ ev.destinations i
    · obtain ⟨rfl,mem⟩ := hit
      obtain ⟨lt,x,init,hx⟩ := loaded j mem
      obtain ⟨_,y,hy⟩ := written ev i j mem
      have same := init.unique (agree (ref i) ⟨j,lt⟩ hy)
      exact hx.trans ((congrArg some same).trans hy.symm)
    have miss : g ≠ (ref i).id ∨ j ∉ ev.destinations i := by grind
    exact (outside g j miss).trans (frame ev i g j miss).symm
  · rintro rfl
    refine ⟨frame ev i,fun j hit => ?_⟩
    obtain ⟨lt,x,hx⟩ := written ev i j hit
    exact ⟨lt,x,agree (ref i) ⟨j,lt⟩ hx,hx⟩

/-- Decode the three outputs from an independently given execution. -/
def Decodes {h : CHeap scalarTarget} {n : Int} {k : IntKind}
    (r : CDynamicMemoryBlock h ⟨fixedDecl k,n⟩) (slot : Nat) (before : Contents)
    (ids : Blocks) (g : genv) (s : state) (xs : History) (last : temp_env) (after : mem)
    (result : Int) (js : List Nat) (out : Contents) :=
  Stores g (fixedDecl k) (ids r.id) ((E0,s)::xs) js ∧
  (PTree.get (tempId slot) last).bind (observeInt k) = some result ∧
  Readback r before ids after js out

/-- Interpret complete Clight paths relative to the supplied source
entry. The postcondition, expected log, and result are not premises.
Observe assignments even when the value does not change. -/
def target (ev : Evaluation writer root inputs ref start a initial final (.number z))
    (code : statement) (xi : ExternalCalls) (f : function) (k : cont := .Kstop) :
    Composition.Runs I Contents Nat :=
  fun r => r.initial = initial r.input ∧
    ∃ ids g e le m xs last after,
      let s := state.State f code k e le m
      ev.entry ids r.input xi g e le m ∧
      Actual xi g s xs (.State f .Sskip k e last after) ∧
      Decodes (ref r.input) (Evaluation.firstSlot scope 0) r.initial ids g s xs last after
        r.result r.history r.final

variable (extras : Rules ctx.rs)
    [Supports (Parameters.storeFrameHistory (WriteThrough.bytes (fixedDecl κ))) extras ctx.store]
    (h : run.Admitted ctx) (size : I → Nat)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n)
    (keeps : Certified.KeepsLimits extras ctx.store) (pay : KeepsCall ctx extras)
    (xi : ExternalCalls) (f : function)

/-- Every complete path admits exactly one decoding. Requiring the
observation relation in the target behavior discards no executions. -/
theorem every_path {ids i g e le m xs last after}
    {k : cont}
    (ready : run.entry ids i xi g e le m)
    (path : Actual xi g (.State f (h.deliver extras size tick keeps pay).val k e le m)
      xs (.State f .Sskip k e last after))
    (once : SingleExit xi f k := by exact SingleExit.stop) :
    let s := state.State f (h.deliver extras size tick keeps pay).val k e le m
    let t := state.State f .Sskip k e last after
    events xs = E0 ∧ Budget s xs t run.budget.1 run.budget.2 0 ∧
    extras.Holds ctx.store (size i) s xs t ∧
    ∀ x js out, Decodes (ref i) (Evaluation.firstSlot scope 0) (initial i) ids g s xs last after x js out ↔
      x = z i ∧ js = run.destinations i ∧ out = final i := by
  have all := h.implementsRecorded extras size tick keeps pay (f := f) (c := k) ready
  obtain ⟨_,record,⟨_,_,eq,done⟩,quiet,bounds,more⟩ := (noRevisit_iff.mp (once g e)) all
    (fun _ _ p => by obtain ⟨_,_,eq,_⟩ := p.2.2.1; exact ⟨_,_,eq⟩) path ⟨_,_,rfl⟩
  cases eq
  refine ⟨quiet,bounds,more,fun x js out => ?_⟩
  constructor
  · rintro ⟨seen,result,read⟩
    obtain rfl := (record _).mp seen
    exact ⟨Option.some.inj (result.symm.trans done.observe),rfl,(readback_iff run done.agree _).mp read⟩
  · rintro ⟨rfl,rfl,rfl⟩
    exact ⟨(record _).mpr rfl,done.observe,(readback_iff run done.agree _).mpr rfl⟩

/-- Coverage supplies the converse. No expected return or source
postcondition filters the actual paths. -/
theorem correspondence
    (k : cont := .Kstop) (once : SingleExit xi f k := by exact SingleExit.stop) :
    target run (h.deliver extras size tick keeps pay).val xi f k = actual run := by
  funext r
  apply propext
  constructor
  · obtain ⟨i,before,x,after,js⟩ := r
    dsimp only [target]
    rintro ⟨rfl,ids,g,e,le,m,xs,last,mem,ready,path,read⟩
    have obs := (every_path extras h size tick keeps pay xi f ready path once).2.2.2
    obtain ⟨rfl,rfl,rfl⟩ := (obs x js after).mp read
    exact ⟨i,rfl⟩
  · rintro ⟨i,rfl⟩
    obtain ⟨le,m,ready⟩ := h.fromImage i xi
    obtain ⟨xs,last,_,path,record,⟨endLe,endMem,rfl,done⟩,_⟩ :=
      (h.implementsRecorded extras size tick keeps pay (f := f) (c := k) ready).execution
    exact ⟨rfl,_,_,_,le,m,xs,endLe,endMem,ready,path,(record _).mpr rfl,done.observe,
      (readback_iff run done.agree _).mpr rfl⟩

/-- The six clauses, every additional clause and all source charges
are unchanged when the behavior is obtained from the Clight paths. -/
theorem satisfies_iff (spec : Composition.Spec I Contents Nat)
    (k : cont := .Kstop) (once : SingleExit xi f k := by exact SingleExit.stop) :
    CContext.Satisfies ctx spec Composition.writes
      (target run (h.deliver extras size tick keeps pay).val xi f k)
      (a.resource CExpr.work) (a.resource CExpr.scratch) (a.operationCharges none) ↔
      Verified ctx spec run := by
  rw [correspondence extras h size tick keeps pay xi f k once]

/-- A new clause on the actual runs need not be hereditary. -/
theorem extension_iff {spec : Composition.Spec I Contents Nat}
    (base : Verified ctx spec run) (q : Extra I)
    (k : cont := .Kstop) (once : SingleExit xi f k := by exact SingleExit.stop) :
    Verified ctx (spec.extend q) run ↔ q (target run (h.deliver extras size tick keeps pay).val xi f k) := by
  rw [correspondence extras h size tick keeps pay xi f k once]
  exact CContext.satisfies_extend_iff.trans (and_iff_right base)

/-- A larger set of permitted runs suffices for hereditary clauses. -/
theorem from_permitted {spec : Composition.Spec I Contents Nat}
    (base : Verified ctx spec run) {q : Extra I} (closed : Hereditary q)
    (proof : q (Sequence.permitted spec))
    (k : cont := .Kstop) (once : SingleExit xi f k := by exact SingleExit.stop) :
    q (target run (h.deliver extras size tick keeps pay).val xi f k) := by
  rw [correspondence extras h size tick keeps pay xi f k once]
  exact closed _ _ (Sequence.subset base.toHolds) proof

/-- The next statement returns the expression's result slot. The
contract ends before the return, so it does not certify the caller's
cast or frame release. -/
theorem before_return (spec : Composition.Spec I Contents Nat) :
    CContext.Satisfies ctx spec Composition.writes
      (target run (h.deliver extras size tick keeps pay).val xi f
        (.Kseq (.Sreturn (some (.Etempvar (tempId (Evaluation.firstSlot scope 0)) (intType κ))))
          .Kstop))
      (a.resource CExpr.work) (a.resource CExpr.scratch) (a.operationCharges none) ↔
      Verified ctx spec run :=
  satisfies_iff extras h size tick keeps pay xi f spec _ (.returning _ rfl)

end

open TestPointerInvocationHistory TestPointerSubstitution TestPointerBudget
open Examples.WriteThrough Examples.WriteThrough.Effects Examples.NativeHeap
attribute [local instance_reducible] TestPointerBudget.budget

abbrev common := invocation spec dest overwrite [depends]

/-- If one execution has a different count from three, it is an
existential witness that may disappear on restriction. -/
def different : Extra Data := fun rs => ∃ r, rs r ∧ r.history.length ≠ 3

private theorem different_iff (rs : Composition.Runs Data Contents Nat) :
    different rs ↔ ¬ three rs := by
  constructor
  · rintro ⟨r,ok,bad⟩ count
    exact bad (count r ok)
  · intro bad
    apply Classical.byContradiction
    intro empty
    exact bad (fun r ok => Classical.byContradiction (fun ne => empty ⟨r,ok,ne⟩))

def Tested (p : CExpr (ScopedDraft scope) (CPointerType element.type))
    (count : Prop) :=
  ∃ out, ∃ call : Computes (invokeAt fn p argument) before (post out) (.number payload),
  ∃ h : call.Admitted (budget 46 2 16),
    Verified (budget 46 2 16) common call ∧
    ∀ (xi : ExternalCalls) (f : function),
      let rs := target call (h.deliver .nil measure).val xi f
      (∀ q : Extra Data, Verified (budget 46 2 16) (common.extend q) call ↔ q rs) ∧
      depends rs ∧ (three rs ↔ count) ∧ (different rs ↔ ¬count)

private theorem test {p : CExpr (ScopedDraft scope) (CPointerType element.type)} {log}
    (checked : Checked p log) :
    Tested p (∀ i, (log i).length = 3) := by
  obtain ⟨out,call,h,base,exactThree,_⟩ := checked
  refine ⟨out,call,h,base,fun xi f => ?_⟩
  intro rs
  have same : rs = actual call := correspondence (ctx := budget 46 2 16) .nil h measure (by exact standard_tick)
    (by intro _ _ _ _ ok; exact ok) (by intro _ _ _ _ ok; exact ok) xi f
  have rel : depends (actual call) := base.extensions depends (.head _)
  have count : three rs ↔ ∀ i, (log i).length = 3 := by
    rw [same,← exactThree]
    constructor
    · intro law
      refine {base with extensions := ?_}
      intro q mem
      change q ∈ [depends,three] at mem
      simp at mem
      rcases mem with rfl | rfl
      · exact rel
      · exact law
    · intro both
      exact both.extensions three (.tail _ (.head _))
  refine ⟨?_,same.symm ▸ rel,count,(different_iff rs).trans (not_congr count)⟩
  intro q
  rw [same]
  exact CContext.satisfies_extend_iff.trans (and_iff_right base)

/-- One theorem for all clauses over both implementations. Their
two-run dependency agrees but their assignment counts differ. -/
theorem replacements : Tested address True ∧ Tested alternative False := by
  have left := test TestPointerInvocationHistory.replacements.1
  have right := test TestPointerInvocationHistory.replacements.2
  have one : (∀ i : Data, [0,0,i.1.val].length = 3) = True :=
    propext (iff_true_intro (fun _ => rfl))
  have two : (∀ i : Data, [0,i.1.val,0,i.1.val].length = 3) = False :=
    propext (iff_false_intro (fun h => (by decide : 4 ≠ 3) (h (1,3))))
  rw [one] at left
  rw [two] at right
  exact ⟨left,right⟩

/-- The same permitted set has a counterexample to the universal
three-store clause, witnessed by the second delivery. That existential
clause fails on the first delivery, despite its full input coverage. -/
theorem counterexample (xi : ExternalCalls) (f : function) :
    different (Sequence.permitted common) ∧ ¬ Hereditary different ∧
    Hereditary three ∧ ¬ three (Sequence.permitted common) := by
  obtain ⟨⟨_,left,_,baseLeft,testLeft⟩,_,right,_,baseRight,testRight⟩ := replacements
  have someRight : different (actual right) :=
    ((testRight xi f).1 different).mpr
      ((testRight xi f).2.2.2.mpr id) |>.extensions different (.head _)
  obtain ⟨r,ok,ne⟩ := someRight
  have large : different (Sequence.permitted common) :=
    ⟨r,Sequence.subset baseRight.toHolds r ok,ne⟩
  refine ⟨large,?_,fun _ _ sub count r ok => count _ (sub r ok), (different_iff _).mp large⟩
  intro closed
  have small : different (actual left) := closed _ _ (Sequence.subset baseLeft.toHolds) large
  have targetLeft := ((testLeft xi f).1 different).mp
    (CContext.satisfies_extend_iff.mpr ⟨baseLeft,small⟩)
  exact ((testLeft xi f).2.2.2.mp targetLeft) trivial

end TestPointerExtensionTransport
