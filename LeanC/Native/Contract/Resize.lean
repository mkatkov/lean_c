import LeanC.Native.Contract.Allocation

/-! Follow the granted branch of the delivered scalar resize through
the actual one-byte copies and the release of the old block. -/
namespace LeanC.Native.AllocationHistory
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Heap LeanC.Contracts.Allocation
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0 extcall_malloc_ok extcall_free_ok extcall_memcpy_sem)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (zOfInt intOfZ intOfZ_zOfInt)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env}
    {le : temp_env} {m : mem} {xs : History} {s last : state} {n : Nat}
    {d prev : ScalarDecl} {old new : Nat} {src dst : block} {slot toId fromId freeId : ident}

/-- Check every builtin in the observed segment. Each must be the
one-byte memcpy, with these two resolved pointers and the recorded
successor memory. The offset list refers to byte positions. -/
def Moves (ge : genv) (src dst : block) : state → History → List Nat → Prop
  | _, [], js => js = []
  | .State _ (.Sbuiltin _ op tys args) _ e le m, (_,next) :: tail, js =>
    ∃ i rest, js = i :: rest ∧ i ≤ 18446744073709551615 ∧ op = .EF_memcpy (zOfInt 1) (zOfInt 1) ∧
      ExactArgs ge e le m args tys [.Vptr dst (sizeWord i),.Vptr src (sizeWord i)] ∧
      extcall_memcpy_sem (zOfInt 1) (zOfInt 1) (Volatile.symbols ge)
        [.Vptr dst (sizeWord i),.Vptr src (sizeWord i)] m E0 .Vundef (memoryOf next) ∧
      Moves ge src dst next tail rest
  | _, (_,next)::tail, js => Moves ge src dst next tail js

theorem Moves.unique {js ks : List Nat}
    (one : Moves ge src dst s xs js) (two : Moves ge src dst s xs ks) : js = ks := by
  induction xs generalizing s js ks with
  | nil => exact Eq.trans one (Eq.symm two)
  | cons st xs ih =>
    obtain ⟨tr,t⟩ := st
    cases s with
    | Callstate | Returnstate => exact ih (s := t) one two
    | State _ code _ _ _ _ =>
      cases code <;> try exact ih (s := t) one two
      obtain ⟨i,_,rfl,fit,_,arg,_,rest⟩ := one
      obtain ⟨j,_,rfl,fit',_,arg',_,rest'⟩ := two
      have eq := (arg _).mp ((arg' _).mpr rfl)
      have offsets := congrArg (fun w => intOfZ (Ptrofs.unsigned w))
        ((val.Vptr.inj (List.cons.inj eq).1).2)
      rw [size_exact fit',size_exact fit,intOfZ_zOfInt,intOfZ_zOfInt] at offsets
      cases Int.ofNat_inj.mp offsets
      exact congrArg (List.cons _) (ih rest rest')

private theorem diff (live : Region m src old) (dead : Dead (memoryOf last) src) :
    memoryOf last ≠ m := by
  intro eq
  rw [eq] at dead
  exact dead header .Cur .Freeable ((live.permission _ _ _).mpr
    (by change (-8 : Int) ≤ -8 ∧ (-8 : Int) < old; omega))

private theorem next (path : Actual xi ge s xs last)
    (live : Region (memoryOf s) src old) (dead : Dead (memoryOf last) src) :
    ∃ tr mid tail, xs = (tr,mid) :: tail ∧ step1 xi ge s tr mid ∧ Actual xi ge mid tail last := by
  obtain _ | ⟨⟨tr,mid⟩,ys⟩ := xs
  · exact (diff live dead (congrArg memoryOf (show s = last from path).symm)).elim
  exact ⟨tr,mid,ys,rfl,path⟩

/-- The only allowed terminal states here have retired the source
block. Thus a real path cannot stop inside the loop or at its exit. -/
private theorem loop (source : Region m src old) (dest : Region m dst new)
    (apart : src ≠ dst) (left : n ≤ old) (right : n ≤ new)
    (toPtr : PTree.get toId le = some (.Vptr dst Ptrofs.zero))
    (fromPtr : PTree.get fromId le = some (.Vptr src Ptrofs.zero))
    (a : toId ≠ slot) (b : fromId ≠ slot)
    (dead : Dead (memoryOf last) src)
    (path : Actual xi ge
      (.State fn (Heap.Copy.loop slot toId fromId d prev) k e (Heap.Copy.remaining le slot n) m)
      xs last) :
    ∃ pre tail changed, xs = pre ++ tail ∧
      (∀ x ∈ pre, Region (memoryOf x.2) src old ∧ Region (memoryOf x.2) dst new) ∧
      pre.length = 6*n+3 ∧
      Moves ge src dst (.State fn (Heap.Copy.loop slot toId fromId d prev) k e
        (Heap.Copy.remaining le slot n) m) pre (List.range n).reverse ∧
      Region changed src old ∧ Region changed dst new ∧ Copied m src changed dst n ∧
      Mem.unchanged_on (Outside dst n) m changed ∧
      Actual xi ge (.State fn .Sskip k e (Heap.Copy.remaining le slot 0) changed) tail last := by
  induction n generalizing m xs with
  | zero =>
    obtain ⟨_,_,_,rfl,edge,p1⟩ := next path source dead
    cases edge with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all [Heap.Copy.loop]
    | step_loop =>
      obtain ⟨_,_,_,rfl,edge,p2⟩ := next p1 source dead
      have branch := (Heap.Copy.counter_value ge e le m slot 0).step_if rfl (by decide) xi fn
        (Heap.Copy.move slot toId fromId d prev) .Sbreak
        (.Kloop1 (Heap.Copy.body slot toId fromId d prev) (Heap.Copy.advance slot) k)
      simp only [Int.natCast_zero,ne_eq,not_true_eq_false,ite_false] at branch
      obtain ⟨rfl,rfl⟩ := (branch _ _).mp edge
      obtain ⟨_,_,tail,rfl,edge,p⟩ := next p2 source dead
      cases edge with
      | step_skip_or_continue_loop1 => simp_all
      | step_break_loop1 =>
        refine ⟨[_,_,_],tail,m,rfl,?_,rfl,rfl,source,dest,fun _ hi =>
          (Nat.not_lt_zero _ hi).elim,Mem.unchanged_on_refl _ _,p⟩
        intro x hx
        simp only [List.mem_cons,List.not_mem_nil,or_false] at hx
        rcases hx with rfl|rfl|rfl <;> exact ⟨source,dest⟩
  | succ n ih =>
    obtain ⟨_,_,_,rfl,edge,p1⟩ := next path source dead
    cases edge with
    | step_skip_or_continue_loop1 | step_skip_break_switch => simp_all [Heap.Copy.loop]
    | step_loop =>
      obtain ⟨_,_,_,rfl,edge,p2⟩ := next p1 source dead
      have fits : n+1 ≤ 18446744073709551615 := Nat.le_trans left source.fits
      have inRange : InRange .u64 ((n+1 : Nat) : Int) := by
        change 0 ≤ _ ∧ _ < 18446744073709551616
        omega
      have branch := (Heap.Copy.counter_value ge e le m slot (n+1)).step_if rfl inRange xi fn
        (Heap.Copy.move slot toId fromId d prev) .Sbreak
        (.Kloop1 (Heap.Copy.body slot toId fromId d prev) (Heap.Copy.advance slot) k)
      simp only [ite_eq_left (show ((n+1 : Nat) : Int) ≠ 0 by omega)] at branch
      obtain ⟨rfl,rfl⟩ := (branch _ _).mp edge
      obtain ⟨mid,copy,region,same,one⟩ :=
        copy_one (Volatile.symbols ge) source dest apart (i := n) left right
      obtain ⟨_,_,_,rfl,edge,p3⟩ := next p2 source dead
      obtain ⟨rfl,rfl⟩ := (Heap.Copy.move_step toPtr fromPtr a b fits copy xi fn _ e d prev _ _).mp edge
      have prior := source.other (outside_other same) apart
      obtain ⟨_,_,_,rfl,edge,p4⟩ := next p3 prior dead
      cases edge with
      | step_skip_call _ _ _ _ _ _ call _ => cases call
      | step_skip_or_continue_loop1 =>
        obtain ⟨_,_,_,rfl,edge,p5⟩ := next p4 prior dead
        obtain ⟨rfl,rfl⟩ := ((Heap.Copy.previous_value ge e le mid slot fits).step_set xi fn slot _ _ _).mp edge
        obtain ⟨_,_,_,rfl,edge,p⟩ := next p5 prior dead
        cases edge with
        | step_skip_call _ _ _ _ _ _ call _ => cases call
        | step_skip_loop2 =>
          unfold Heap.Copy.remaining at p
          erw [PTree.set2] at p
          obtain ⟨pre,tail,changed,rfl,kept,len,moves,oldLive,newLive,done,outside,rest⟩ :=
            ih prior region (by omega) (by omega) p
          refine ⟨_::_::_::_::_::_::pre,tail,changed,rfl,?_,?_,?_,oldLive,newLive,
            done.step apart source region same outside one,outside_step same outside,rest⟩
          · intro x hx
            simp only [List.mem_cons] at hx
            rcases hx with rfl|rfl|rfl|rfl|rfl|rfl|later
            · exact ⟨source,dest⟩
            · exact ⟨source,dest⟩
            · exact ⟨prior,region⟩
            · exact ⟨prior,region⟩
            · exact ⟨prior,region⟩
            · exact ⟨prior,region⟩
            · exact kept x later
          · simp only [List.length_cons]; omega
          · rw [List.range_succ,List.reverse_append,List.reverse_singleton,List.singleton_append]
            refine ⟨n,_,rfl,Nat.le_of_succ_le fits,rfl,?_,(copy _ _ _).mpr ⟨rfl,rfl,rfl⟩,?_⟩
            · exact .cons (Heap.Copy.address _ _ _ _ toPtr a fits) rfl
                (.cons (Heap.Copy.address _ _ _ _ fromPtr b fits) rfl .nil)
            · unfold Heap.Copy.remaining at moves
              unfold Heap.Copy.remaining
              erw [PTree.set2]
              exact moves

/-- The split includes both external calls and the loop entry in the real
history. The copy reads downwards from the last common byte to zero.
Six administrative steps separate the malloc return and loop entry. -/
def Ordered (ge : genv) (m : mem) (src : block) (old new : Nat) (xs : History) : Prop :=
  let n := min old new
  ∃ pre frame acquired setup entry copies release fnFrame changed freed tail,
    xs = pre ++
      (E0,state.Callstate (.External .EF_malloc [intType .u64] voidPtr cc_default)
        [Vptrofs (sizeWord new)] frame m) ::
      (E0,state.Returnstate (.Vptr m.nextblock Ptrofs.zero) frame acquired) ::
      (setup ++ (E0,entry) :: (copies ++ (E0,release) ::
        (E0,state.Callstate (.External .EF_free [voidPtr] .Tvoid cc_default)
          [.Vptr src Ptrofs.zero] fnFrame changed) ::
        (E0,state.Returnstate .Vundef fnFrame freed) :: tail)) ∧
    (∀ x ∈ pre, memoryOf x.2 = m) ∧
    setup.length = 6 ∧ (∀ x ∈ setup, memoryOf x.2 = acquired) ∧
    memoryOf entry = acquired ∧ memoryOf release = changed ∧
    Region acquired src old ∧ Region acquired m.nextblock new ∧
    (∀ x ∈ copies, Region (memoryOf x.2) src old ∧ Region (memoryOf x.2) m.nextblock new) ∧
    copies.length = 6*n+3 ∧
    (∀ js, Moves ge src m.nextblock entry copies js ↔ js = (List.range n).reverse) ∧
    Copied acquired src changed m.nextblock n ∧
    Region changed src old ∧ Region changed m.nextblock new ∧
    Dead freed src ∧ Region freed m.nextblock new

variable {x y : expr} {allocId : ident}

/-- Once the generated operands supply the byte lengths and the original
pointer, follow the returned allocation down to the free return. -/
private theorem ordered
    (source : Region m src old) (apart : src ≠ m.nextblock)
    (fits : new ≤ 18446744073709551615)
    (mallocLink : Linked ge e allocId .EF_malloc [intType .u64] voidPtr)
    (freeLink : Linked ge e freeId .EF_free [voidPtr] .Tvoid)
    (ptr : PTree.get fromId le = some (.Vptr src Ptrofs.zero))
    (distinct : fromId ≠ toId) (a : toId ≠ slot) (b : fromId ≠ slot)
    (args : ExactArgs ge e le m [allocationSize d y] [intType .u64] [Vptrofs (sizeWord new)])
    (values : ∀ acq, ExactValue ge e (Resize.allocatedTemps le toId m) acq
        (allocationSize prev x) (intValue .u64 old) ∧
      ExactValue ge e (Resize.allocatedTemps le toId m) acq
        (allocationSize d y) (intValue .u64 new))
    (before : memoryOf s = m)
    (steps : Silent xi ge n s (.State fn
      (Resize.code allocId freeId slot toId fromId prev d x y) k e le m))
    (path : Actual xi ge s xs last) (dead : Dead (memoryOf last) src) :
    Ordered ge m src old new xs := by
  let drop := freeCode freeId (.Etempvar fromId (ptrType prev))
  let walk := Heap.Copy.loop slot toId fromId d prev
  let chooseLen := Heap.Copy.choose slot (allocationSize prev x) (allocationSize d y)
  let tailCode := statement.Ssequence (.Ssequence chooseLen walk) drop
  have start := Control.join steps
    (show Silent xi ge 1 _ (.State fn (mallocCode toId allocId d y) (.Kseq tailCode k) e le m)
      from .next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _))
  obtain ⟨pre,_,rfl,_,unchanged,p0⟩ := cut start path (before.symm ▸ diff source dead)
  rw [before] at unchanged
  obtain ⟨_,_,_,rfl,edge,p1⟩ := next p0 source dead
  obtain ⟨rfl,rfl⟩ := (call_entry mallocLink args _ _ _ _ _ _).mp edge
  obtain ⟨acquired,alloc,dest,same,_⟩ := malloc (Volatile.symbols ge) m _ fits
  have prior := source.other same apart
  obtain ⟨_,_,_,rfl,edge,p2⟩ := next p1 source dead
  obtain ⟨rfl,rfl⟩ := (call_external (xi := xi) (ge := ge) (ef := .EF_malloc)
    (silent_call extcall_malloc_ok alloc) _ _ _ _ _).mp edge
  let saved := Resize.allocatedTemps le toId m
  let frame := cont.Kcall (some toId) fn e le (.Kseq tailCode k)
  have oldFits : InRange .u64 old := by
    have := source.fits
    change 0 ≤ _ ∧ _ < 18446744073709551616
    omega
  have newFits : InRange .u64 new := by
    change 0 ≤ _ ∧ _ < 18446744073709551616
    omega
  have init := Heap.Copy.minimum rfl rfl oldFits newFits (values acquired).1 (values acquired).2
    xi fn (.Kseq walk (.Kseq drop k)) slot
  have prep : Silent xi ge 6 (.Returnstate (.Vptr m.nextblock Ptrofs.zero) frame acquired)
      (.State fn .Sskip (.Kseq walk (.Kseq drop k)) e
        (Heap.Copy.remaining saved slot (min old new)) acquired) := by
    refine Silent.next (s' := .State fn .Sskip (.Kseq tailCode k) e saved acquired) ?_ rfl
      (.next (Main.resume_sequence _ _ _ _ _ _ _ _) rfl
        (.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl
          (.next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl init)))
    intro tr st
    constructor
    · intro step; unfold frame at step; cases step; exact ⟨rfl,rfl⟩
    · rintro ⟨rfl,rfl⟩; exact .step_returnstate _ _ _ _ _ _ _
  obtain ⟨setup,_,rfl,len,same',p3⟩ := cut prep p2 (diff prior dead)
  obtain ⟨_,_,_,rfl,edge,p4⟩ := next p3 prior dead
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  have fromPtr : PTree.get fromId saved = some (.Vptr src Ptrofs.zero) :=
    (PTree.gso _ _ distinct).trans ptr
  have toPtr : PTree.get toId saved = some (.Vptr m.nextblock Ptrofs.zero) := PTree.gss _ _ _
  obtain ⟨copies,_,changed,rfl,kept,num,moves,oldLive,newLive,done,_,p5⟩ :=
    loop prior dest apart (Nat.min_le_left _ _) (Nat.min_le_right _ _) toPtr fromPtr a b dead p4
  obtain ⟨_,_,_,rfl,edge,p6⟩ := next p5 oldLive dead
  obtain ⟨rfl,rfl⟩ := (Main.resume_sequence _ _ _ _ _ _ _ _ _ _).mp edge
  have held : PTree.get fromId (Heap.Copy.remaining saved slot 0) = some (.Vptr src Ptrofs.zero) :=
    (PTree.gso _ _ b).trans fromPtr
  have releaseArgs : ExactArgs ge e (Heap.Copy.remaining saved slot 0) changed
      [.Etempvar fromId (ptrType prev)] [voidPtr] [.Vptr src Ptrofs.zero] :=
    .cons (temp_exact _ held) rfl .nil
  obtain ⟨_,_,_,rfl,edge,p7⟩ := next p6 oldLive dead
  obtain ⟨rfl,rfl⟩ := (call_entry freeLink releaseArgs _ _ _ _ _ _).mp edge
  obtain ⟨freed,free,gone,sameNew⟩ := oldLive.release (Volatile.symbols ge)
  obtain ⟨_,_,tail,rfl,edge,_⟩ := next p7 oldLive dead
  obtain ⟨rfl,rfl⟩ := (call_external (xi := xi) (ge := ge) (ef := .EF_free)
    (silent_call extcall_free_ok free) _ _ _ _ _).mp edge
  exact ⟨pre,frame,acquired,setup,_,copies,_,_,changed,freed,tail,rfl,unchanged,
    len,same',rfl,rfl,prior,dest,kept,num,fun _ =>
      ⟨fun log => log.unique moves,fun eq => eq.symm ▸ moves⟩,
    done,oldLive,newLive,gone,newLive.other sameNew apart.symm⟩

variable {scope : List Type} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {I : Type} {env : I → IntegerBindings} {test count prior : I → Int}
    {reply : I → CAllocatorReply} {a b : IntegerDecl}
    {oldArg : CheckedInteger (ScopedDraft scope) env a prior}
    {newArg : CheckedInteger (ScopedDraft scope) env b count}
    {base : CVarRef (ScopedDraft scope) (CPointerType prev.type)}
    {size : I → Nat} {capacity : Nat → Nat} {contents : Contents}
    {h h' : CHeap scalarTarget} {ids : Blocks}

/-- Preserve all delivery guarantees and recover the actual malloc, byte
copies and free in the same run. Rejections keep the exact zero peak and
memory preservation already proved by the shared audit. -/
theorem resize (q : PreparedResize ctx p test base oldArg d newArg reply size capacity)
    (rules : Rules ctx.rs) [SupportsPure rules ctx.store]
    [Supports (callHistory .EF_malloc) rules ctx.store]
    [Supports Heap.Copy.history rules ctx.store] [Supports (callHistory .EF_free) rules ctx.store]
    (tick : ∀ n, Tick (required rules) (withExtras oneStepCosts ctx.store) n)
    (i : I) (original : CDynamicMemoryBlock h ⟨prev,prior i⟩)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.resize original) ⟨d,count i⟩ (reply i) h')
    (init : IntegerMatches ((env i).inScope scope) le)
    (ready : test i ≠ 0 →
      Linked ge e (tempId 3) .EF_malloc [intType .u64] voidPtr ∧
      Linked ge e (tempId 4) .EF_free [voidPtr] .Tvoid ∧
      PTree.get (tempId base.toNat) le = some (.Vptr (ids original.id) Ptrofs.zero)) :
    let w := workAt (Usage.resizeWork p oldArg.term newArg.term d) capacity
    let space := spaceAt (Usage.resizeSpace p oldArg.term newArg.term).peak capacity
    let before := fun j => some (⟨prev,prior j⟩ : Request)
    let r : Contracts.Run (Inputs I) (Option Nat) (CHeap scalarTarget) Observation :=
      ⟨(i,some original.id),h,(observe outcome).installed,h',observe outcome⟩
    CContext.Satisfies ctx (spec before test d count size w space) writes
      (runs before d count reply) w space
      (Usage.resizeCharges p base oldArg.term newArg.term d capacity) ∧
    runs before d count reply r ∧
    Checked (required rules) (withExtras (branchBounds p Resize.bounds skipBounds)
      (branchExtras rules ctx.store (Resize.extra rules ctx.store ctx.store ctx.store ctx.store) ctx.store))
      (offset d (count i).toNat) xi ge fn k e le m (q.deliver rules tick).val
      (Resize.requested outcome ids contents m (copyId scope) (resultId scope) le)
      (fun xs last => Corresponds h ids m d r.history xs last ∧
        ∀ j, r.history.retired = some j →
          Ordered ge m (ids j) (offset prev (prior i).toNat) (offset d (reserved r.history)) xs) := by
  intro w space before r
  refine ⟨Contracts.Allocation.resize q,⟨i,h,h',.resize original,outcome,rfl,rfl⟩,?_⟩
  dsimp only [r]
  apply Total.weaken (resize_reservation q rules tick i original world agree outcome init ready)
  rintro xs last ⟨⟨path,result,obs⟩,cost⟩
  refine ⟨⟨path,result,obs,?_⟩,cost⟩
  intro j retired
  have dead := obs.2.1 j retired
  unfold observe at retired ⊢
  cases got : outcome.block? with
  | none => rw [got] at retired; contradiction
  | some r =>
    rw [got] at retired
    change some original.id = some j at retired
    cases Option.some.inj retired
    have on := (q.decision.agrees i outcome).mpr ⟨r,got⟩
    obtain ⟨mallocLink,freeLink,ptr⟩ := ready on
    obtain ⟨_,run⟩ := q.decision.run i
    have start := branch_steps run.inScope init
      (Resize.code (tempId 3) (tempId 4) (copyId scope) (resultId scope) (tempId base.toNat)
        prev d (lowerInteger oldArg.inScope.term.tree) (lowerInteger newArg.inScope.term.tree))
      .Sskip xi ge fn k e m
    rw [ite_eq_left on] at start
    obtain ⟨valid⟩ := h.valid _ _ original.live
    obtain ⟨prepared,_⟩ := outcome.granted got
    have fits : offset d (count i).toNat ≤ 18446744073709551615 :=
      Nat.le_trans (Nat.le_of_eq (payload_eq prepared)) prepared.fits
    have cx := integer_lowering oldArg.inScope
    have cy := integer_lowering newArg.inScope
    obtain ⟨rx,_,u⟩ := cx.evaluate i
    obtain ⟨ry,_,v⟩ := cy.evaluate i
    have kept : IntegerMatches ((env i).inScope scope) (Resize.allocatedTemps le (resultId scope) m) :=
      fun j kind z found => (PTree.gso _ _ (result_fresh (env i) scope j kind z found)).trans
        (init j kind z found)
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp base.declared
    have inside : base.toNat < scope.length := lt
    refine ordered (world.live _ _ original.live) (world.fresh _ original.id_lt_next) fits
      mallocLink freeLink ptr ?_ ?_ ?_
      (allocation_args prepared cy.type_correct ry (v init ge e m))
      (fun acq => ⟨(allocation_value valid cx.type_correct rx (u kept ge e acq)).2,
        (allocation_value prepared cy.type_correct ry (v kept ge e acq)).2⟩)
      rfl start path dead
    all_goals
      intro eq
      have same := tempId_injective eq
      omega

end LeanC.Native.AllocationHistory
