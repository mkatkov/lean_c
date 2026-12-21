import LeanC.Contract.Allocation
import LeanC.Native.AllocationConstruction
import LeanC.Native.Main

/-! Recover the reservation from the history of a delivered scalar
allocation or resize. The guard may perform several tests. -/
namespace LeanC.Native.AllocationHistory
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Resource
open LeanC.Native.Heap LeanC.Contracts.Allocation
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.AST (ident cc_default)
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0 extcall_malloc_ok extcall_free_ok)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env}
    {le : temp_env} {m after : mem} {xs : History} {s t last : state} {n : Nat}

/-- Cut off a known silent prefix. An observation of changed memory
excludes a premature stop inside the prefix. -/
theorem cut (steps : Silent xi ge n s t) (path : Actual xi ge s xs last)
    (changed : memoryOf last ≠ memoryOf s) :
    ∃ pre ys, xs = pre ++ ys ∧ pre.length = n ∧
      (∀ x ∈ pre, memoryOf x.2 = memoryOf s) ∧ Actual xi ge t ys last := by
  induction steps generalizing xs with
  | done => exact ⟨[],xs,rfl,rfl,by simp,path⟩
  | next step same _ ih =>
    obtain _ | ⟨⟨tr,mid⟩,zs⟩ := xs
    · exact (changed (congrArg memoryOf (show _ = _ from path).symm)).elim
    obtain ⟨rfl,rfl⟩ := (step _ _).mp path.1
    obtain ⟨pre,ys,rfl,len,unchanged,run⟩ := ih path.2 (fun eq => changed (eq.trans same))
    refine ⟨_ :: pre,ys,rfl,congrArg Nat.succ len,?_,run⟩
    intro x hx
    rcases List.mem_cons.mp hx with rfl | later
    · exact same
    exact (unchanged _ later).trans same

variable {h h' : CHeap scalarTarget} {ids : Blocks} {d prev : ScalarDecl}
    {len old : Int} {answer : CAllocatorReply} {action : CAllocationAction h}
    {req : CAllocationResult action ⟨d,len⟩ answer h'} {ref : CDynamicMemoryBlock h' ⟨d,len⟩}
    {dst id : ident} {arg : expr} {src : IntKind}

/-- At the recorded malloc return every old generation still has its
entry permissions, even when the source action is an atomic replacement.
The accessible increase is exact and includes the allocator's size word. -/
def Grant (h : CHeap scalarTarget) (ids : Blocks) (m : mem) (d : ScalarDecl)
    (obs : Observation) (xs : History) : Prop :=
  let bytes := offset d (reserved obs)
  obs.installed = some h.nextId ∧
  ∃ pre tail frame acquired, xs = pre ++
    (E0,state.Callstate (.External .EF_malloc [intType .u64] voidPtr cc_default)
      [Vptrofs (sizeWord bytes)] frame m) ::
    (E0,state.Returnstate (.Vptr m.nextblock Ptrofs.zero) frame acquired) :: tail ∧
    (∀ x ∈ pre, memoryOf x.2 = m) ∧
    Region acquired m.nextblock bytes ∧ Realizes h ids acquired ∧
    ∀ limit, Extra m acquired limit ↔ bytes + 8 ≤ limit

private theorem grant (got : req.block? = some ref)
    (world : Realizes h ids m) (link : Linked ge e id .EF_malloc [intType .u64] voidPtr)
    (ty : typeof arg = intType src) (range : InRange src len)
    (value : ExactValue ge e le m arg (intValue src len))
    (before : memoryOf s = m)
    (steps : Silent xi ge n s (.State fn (mallocCode dst id d arg) k e le m))
    (path : Actual xi ge s xs last) (live : Mem.valid_block (memoryOf last) m.nextblock) :
    Grant h ids m d (observe req) xs := by
  have changed : memoryOf last ≠ memoryOf s := by
    intro eq
    rw [eq,before] at live
    exact Nat.lt_irrefl _ live
  obtain ⟨pre,ys,rfl,_,unchanged,tail⟩ := cut steps path changed
  rw [before] at unchanged
  obtain ⟨prepared,_⟩ := req.granted got
  have args := allocation_args prepared ty range value
  have fits : offset d len.toNat ≤ 18446744073709551615 :=
    Nat.le_trans (Nat.le_of_eq (payload_eq prepared)) prepared.fits
  obtain ⟨acquired,alloc,region,same,_⟩ := malloc (Genv.to_senv ge.genv_genv) m _ fits
  obtain _ | ⟨⟨tr,mid⟩,zs⟩ := ys
  · obtain rfl := (show _ = last from tail)
    exact (Nat.lt_irrefl _ live).elim
  obtain ⟨rfl,rfl⟩ := (call_entry link args _ _ _ _ _ _).mp tail.1
  obtain _ | ⟨⟨tr,next⟩,rest⟩ := zs
  · obtain rfl := (show _ = last from tail.2)
    exact (Nat.lt_irrefl _ live).elim
  obtain ⟨rfl,rfl⟩ := (call_external (xi := xi) (ge := ge) (ef := .EF_malloc)
    (silent_call extcall_malloc_ok alloc) _ _ _ _ _).mp tail.2.1
  unfold observe
  rw [got]
  exact ⟨congrArg some (req.fresh_generation got).1,pre,rest,_,acquired,rfl,unchanged,region,
    world.other same world.fresh,fun _ => malloc_space alloc region⟩

/-- Peak additional accessible bytes above the entry memory. The header
exists exactly when the source installed a generation. -/
def peak (d : ScalarDecl) (obs : Observation) : Nat :=
  if obs.installed.isSome then offset d (reserved obs) + 8 else 0

def Fits (m : mem) (xs : History) (limit : Nat) : Prop :=
  ∀ x ∈ xs, Extra m (memoryOf x.2) limit

theorem Grant.peak_iff {obs : Observation} (acquired : Grant h ids m d obs xs)
    (upper : Fits m xs (offset d (reserved obs) + 8)) (limit : Nat) :
    Fits m xs limit ↔ peak d obs ≤ limit := by
  obtain ⟨installed,pre,tail,frame,after,rfl,_,_,_,exactly⟩ := acquired
  unfold peak
  rw [installed]
  constructor
  · intro fits
    apply (exactly limit).mp
    exact fits (E0,.Returnstate (.Vptr m.nextblock Ptrofs.zero) frame after)
      (List.mem_append_right _ (List.mem_cons_of_mem _ (List.mem_cons_self ..)))
  · exact fun h x hx ys unique all => Nat.le_trans (upper x hx ys unique all) h

/-- Refusal records the logical request but the guard contributes no
memory changes. A grant has an actual reservation witness. Retirement
means all aliases have lost their permissions by the end of the statement. -/
def Corresponds (h : CHeap scalarTarget) (ids : Blocks) (m : mem) (d : ScalarDecl)
    (obs : Observation) (xs : History) (last : state) : Prop :=
  (∀ limit, Fits m xs limit ↔ peak d obs ≤ limit) ∧
  (∀ j, obs.retired = some j → Dead (memoryOf last) (ids j)) ∧
  ((obs.installed = none ∧ reserved obs = 0 ∧ memoryOf last = m ∧
    ∀ x ∈ xs, memoryOf x.2 = m) ∨ Grant h ids m d obs xs)

variable {scope : List Type} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {bind : IntegerBindings} {v : Int} {tests : Nat}
    {yes : statement} {post : Post} {rules : Rules ctx.rs}
    {yesCost : RStore ctx.rs} {bounds : RStore [StepCost,Storage]}

/-- Attach a history observation to the original statement postcondition
and every configured target resource guarantee. -/
def Checked {rs} (laws : Rules rs) (cost : RStore rs) (size : Nat)
    (xi : ExternalCalls) (ge : genv) (fn : function) (k : cont) (e : env)
    (le : temp_env) (m : mem) (code : statement) (post : Post)
    (history : History → state → Prop) :=
  let start := state.State fn code k e le m
  laws.Guarantees cost size xi ge start fun xs last =>
    Actual xi ge start xs last ∧
    (∃ out after, last = .State fn .Sskip k e out after ∧ post (events xs) out after) ∧
    history xs last

private theorem audit [support : SupportsPure rules ctx.store]
    (world : Realizes h ids m) (run : Control.EvalIn bind p v tests)
    (init : IntegerMatches bind le) (decision : v ≠ 0 ↔ ∃ r, req.block? = some r)
    (off : req.block? = none → post E0 le m)
    (tail : ∀ r, req.block? = some r → ∀ {tr out after}, post tr out after →
      Mem.valid_block after m.nextblock ∧
        ∀ j, generation action = some j → Dead after (ids j))
    (start : v ≠ 0 → ∃ arg src dst id k' n,
      Linked ge e id .EF_malloc [intType .u64] voidPtr ∧ typeof arg = intType src ∧
      InRange src len ∧ ExactValue ge e le m arg (intValue src len) ∧
      Silent xi ge n (.State fn yes k e le m) (.State fn (mallocCode dst id d arg) k' e le m))
    (bytes : ∀ n, ((bounds.get (.tail .head)).peak.val n) = n + 8)
    (exec : Executes (required rules) (withExtras (branchBounds p bounds skipBounds)
      (branchExtras rules ctx.store yesCost ctx.store)) (offset d len.toNat)
      xi ge fn k e le m (branchCode p yes .Sskip) post) :
    Checked (required rules) (withExtras (branchBounds p bounds skipBounds)
      (branchExtras rules ctx.store yesCost ctx.store)) (offset d len.toNat)
      xi ge fn k e le m (branchCode p yes .Sskip) post (Corresponds h ids m d (observe req)) := by
  have prefixRun := branch_steps run init yes .Sskip xi ge fn k e m
  cases got : req.block? with
  | some r =>
    have on := decision.mpr ⟨r,got⟩
    rw [ite_eq_left on] at prefixRun
    obtain ⟨a,b,toId,allocId,k',n,link,ty,range,value,steps⟩ := start on
    apply Total.weaken (Total.record exec)
    rintro xs _ ⟨path,⟨out,after,rfl,result⟩,cost⟩
    obtain ⟨live,gone⟩ := tail r got result
    have acquired := grant got world link ty range value rfl (Control.join prefixRun steps) path live
    have upper : Fits m xs (offset d (reserved (observe req)) + 8) := by
      have space := cost.2.1.space
      change Fits m xs (max ((bounds.get (.tail .head)).peak.val (offset d len.toNat)) 0) at space
      rw [bytes,Nat.max_zero] at space
      unfold observe
      rw [got]
      exact space
    refine ⟨⟨path,⟨out,after,rfl,result⟩,acquired.peak_iff upper,?_,.inr acquired⟩,cost⟩
    unfold observe
    rw [got]
    exact gone
  | none =>
    have zero : ¬v ≠ 0 := by
      intro on
      obtain ⟨_,eq⟩ := decision.mp on
      rw [got] at eq
      contradiction
    rw [ite_eq_right zero] at prefixRun
    apply Total.weaken (pure_steps prefixRun).record
    rintro xs last ⟨path,quiet⟩
    obtain rfl := quiet.result
    have result := off got
    rw [← quiet.silent] at result
    refine ⟨⟨path,⟨_,_,rfl,result⟩,?_⟩,?_,⟨Nat.le_refl _,?_,?_⟩,?_⟩
    · unfold observe
      rw [got]
      refine ⟨?_,(fun _ impossible => by cases impossible),.inl ⟨rfl,rfl,rfl,quiet.unchanged⟩⟩
      intro limit
      exact ⟨fun _ => Nat.zero_le _,fun _ x hx ys unique all =>
        Nat.le_trans (quiet.budget.space x hx ys unique all) (Nat.zero_le _)⟩
    · exact Nat.le_trans quiet.budget.time
        (Nat.le_trans (Nat.succ_le_succ (maxTests_sound run)) (Nat.le_add_right _ _))
    · exact fun x hx ys unq all => Nat.le_trans (quiet.budget.space x hx ys unq all) (Nat.zero_le _)
    · exact fun ys unq all => Nat.le_trans (quiet.budget.exit ys unq all) (Nat.zero_le _)
    · let stop := state.State fn .Sskip k e le m
      have empty : Pure stop 0 stop [] stop :=
        ⟨rfl,rfl,rfl,by simp, Nat.le_refl _,by simp,Extra.same _⟩
      have first := support.sound (offset d len.toNat) path ⟨_,_,quiet⟩
      have skip := support.sound (xi := xi) (ge := ge) (s := stop) (xs := []) (last := stop)
        (offset d len.toNat) rfl ⟨_,_,empty⟩
      have all := Rules.seq_sound first (Rules.join_sound (a := yesCost) (.inr skip))
      rw [List.append_nil] at all
      exact all

variable {I : Type} {env : I → IntegerBindings} {test count prior : I → Int}
    {reply : I → CAllocatorReply} {a b : IntegerDecl}
    {x : CheckedInteger (ScopedDraft scope) env a prior}
    {y : CheckedInteger (ScopedDraft scope) env b count}
    {base : CVarRef (ScopedDraft scope) (CPointerType prev.type)}
    {size : I → Nat} {capacity : Nat → Nat} {contents : Contents}

/-- The source judgment and the exact logical run selected by the
allocator reply, with the corresponding delivered statement. A refusal
records its request at source even when no allocation call executes. -/
theorem fresh (q : PreparedFresh ctx p test d y reply size capacity) (rules : Rules ctx.rs)
    [SupportsPure rules ctx.store] [Supports (callHistory .EF_malloc) rules ctx.store]
    (i : I) (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count i⟩ (reply i) h')
    (init : IntegerMatches ((env i).inScope scope) le)
    (link : test i ≠ 0 → Linked ge e (tempId 3) .EF_malloc [intType .u64] voidPtr) :
    let w := workAt (Usage.freshWork p y.term) capacity
    let space := spaceAt (Usage.freshSpace p y.term).peak capacity
    let before := fun _ : I => (none : Option Request)
    let r : Contracts.Run (Inputs I) (Option Nat) (CHeap scalarTarget) Observation :=
      ⟨(i,none),h,(observe outcome).installed,h',observe outcome⟩
    CContext.Satisfies ctx (spec before test d count size w space) writes
      (runs before d count reply) w space (Usage.freshCharges p y.term d capacity) ∧
    runs before d count reply r ∧
    Checked (required rules) (withExtras (branchBounds p (callCosts allocationCost) skipBounds)
      (branchExtras rules ctx.store ctx.store ctx.store)) (offset d (count i).toNat)
      xi ge fn k e le m (q.deliver rules).val (requested outcome ids contents m (resultId scope) le)
      (Corresponds h ids m d r.history) := by
  intro w space before r
  refine ⟨Contracts.Allocation.fresh q,⟨i,h,h',.fresh,outcome,rfl,rfl⟩,?_⟩
  obtain ⟨_,run⟩ := q.decision.run i
  apply audit (ctx := ctx) world run.inScope init (q.decision.agrees i outcome) _ _ _
    (fun _ => rfl) ((q.deliver rules).property i world agree outcome init link)
  · intro absent
    have same := outcome.unchanged_of_no_block absent
    exact .inr ⟨absent,same,rfl,rfl,rfl,world.no_block outcome absent,by rw [same]; exact agree⟩
  · rintro r got _ _ after (⟨z,grant',_,_,kept,_⟩ | ⟨none',_⟩)
    · have live := (kept.live _ _ z.live).valid
      unfold install at live
      erw [ite_eq_left (outcome.fresh_generation grant').1] at live
      exact ⟨live,fun j wrong => by cases wrong⟩
    · rw [got] at none'
      contradiction
  · intro on
    have correct := integer_lowering y.inScope
    obtain ⟨range,_,val⟩ := correct.evaluate i
    exact ⟨_,_,_,_,_,_,link on,correct.type_correct,range,val init ge e m,.done _⟩

/-- Reservation and retirement for the same resize execution. The
stronger `resize` theorem also identifies every byte move and the release. -/
theorem resize_reservation (q : PreparedResize ctx p test base x d y reply size capacity)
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
    Checked (required rules) (withExtras (branchBounds p Resize.bounds skipBounds)
      (branchExtras rules ctx.store (Resize.extra rules ctx.store ctx.store ctx.store ctx.store) ctx.store))
      (offset d (count i).toNat) xi ge fn k e le m (q.deliver rules tick).val
      (Resize.requested outcome ids contents m (copyId scope) (resultId scope) le)
      (Corresponds h ids m d (observe outcome)) := by
  obtain ⟨_,run⟩ := q.decision.run i
  apply audit (ctx := ctx) world run.inScope init (q.decision.agrees i outcome) _ _ _
    (fun n => (Resize.costs n).2.1) ((q.deliver rules tick).property i original world agree outcome init ready)
  · intro absent
    have same := outcome.unchanged_of_no_block absent
    exact .inr ⟨absent,same,rfl,rfl,rfl,world.no_block outcome absent,by rw [same]; exact agree⟩
  · rintro r got _ _ after (⟨z,_,_,_,result⟩ | ⟨none',_⟩)
    · have live := (result.world.live _ _ z.live).valid
      rw [result.fresh] at live
      refine ⟨live,?_⟩
      intro j eq
      cases Option.some.inj eq
      exact result.gone
    · rw [got] at none'
      contradiction
  · intro on
    have correct := integer_lowering y.inScope
    obtain ⟨range,_,val⟩ := correct.evaluate i
    exact ⟨_,_,_,_,_,_,(ready on).1,correct.type_correct,range,val init ge e m,
      .next (Main.begin_sequence _ _ _ _ _ _ _ _ _) rfl (.done _)⟩

/-- A standalone release uses the block selected by the source generation
at dispatch. Its permission loss is already visible at the free return. -/
def Free (ids : Blocks) (m : mem) (obs : Observation) (xs : History) : Prop :=
  ∃ j frame next tail, obs.retired = some j ∧ xs =
    (E0,state.Callstate (.External .EF_free [voidPtr] .Tvoid cc_default)
      [.Vptr (ids j) Ptrofs.zero] frame m) ::
    (E0,state.Returnstate .Vundef frame next) :: tail ∧ Dead next (ids j)

/-- Recover the physical release of the logical generation selected
by the source contract, retaining the original delivery guarantees. -/
theorem release (q : PreparedRelease ctx base) (rules : Rules ctx.rs)
    [Supports (callHistory .EF_free) rules ctx.store]
    (r : CDynamicMemoryBlock h ⟨prev,len⟩)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (link : Linked ge e (tempId 4) .EF_free [voidPtr] .Tvoid)
    (ptr : PTree.get (tempId base.toNat) le = some (.Vptr (ids r.id) Ptrofs.zero)) :
    let obs : Observation := ⟨none,none,some r.id⟩
    CContext.Satisfies ctx (releaseSpec base) writes (releaseRuns prev)
      (releaseWork base) (releaseSpace base).peak (Usage.releaseCharges base) ∧
    releaseRuns prev ⟨(len,r.id),h,(),h.free r,obs⟩ ∧
    Checked (required rules) (withExtras (callCosts CResource.zero) ctx.store)
      (offset prev len.toNat) xi ge fn k e le m (q.deliver rules).val
      (released ids contents m r le) (fun xs _ => Free ids m obs xs) := by
  intro obs
  refine ⟨Contracts.Allocation.release q,⟨_,_,r,rfl⟩,?_⟩
  apply Total.weaken (Total.record ((q.deliver rules).property r world agree link ptr))
  rintro xs _ ⟨path,⟨out,after,rfl,result⟩,cost⟩
  refine ⟨⟨path,⟨out,after,rfl,result⟩,?_⟩,cost⟩
  have args : ExactArgs ge e le m [pointer base] [voidPtr] [.Vptr (ids r.id) Ptrofs.zero] :=
    .cons (temp_exact _ ptr) rfl .nil
  obtain ⟨next,run,_,dead,_⟩ := world.release r (Genv.to_senv ge.genv_genv)
  obtain _ | ⟨⟨tr,mid⟩,ys⟩ := xs
  · cases (show state.State .. = state.State .. from path)
  obtain ⟨rfl,rfl⟩ := (call_entry link args _ _ _ _ _ _).mp path.1
  obtain _ | ⟨⟨tr,endState⟩,rest⟩ := ys
  · cases (show state.Callstate .. = state.State .. from path.2)
  obtain ⟨rfl,rfl⟩ := (call_external (xi := xi) (ge := ge) (ef := .EF_free)
    (silent_call extcall_free_ok run) _ _ _ _ _).mp path.2.1
  exact ⟨r.id,_,next,rest,rfl,rfl,dead⟩

end LeanC.Native.AllocationHistory
