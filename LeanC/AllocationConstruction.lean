import LeanC.AllocationUsage

namespace LeanC.Native.Heap
open LeanC.Clight LeanC.Native.Resource

variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {sz : CIntSize} {sg : Bool} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control g} {env : I → IntegerBindings} {test count old : I → Int}
    {prev d : ScalarDecl} {reply : I → CAllocatorReply} {a b : IntegerDecl}
    {x : CheckedInteger (ScopedDraft scope) env a old}
    {y : CheckedInteger (ScopedDraft scope) env b count}
    {h h' : CHeap scalarTarget}

/-- Evaluate the original typed count in its own environment. This
fragment has a fixed element declaration and a pure count expression. -/
def CountEval (d : ScalarDecl) (term : IntegerTerm (ScopedDraft scope) b)
    (env : IntegerBindings) (before : CHeap scalarTarget)
    (req : CAllocationRequest ScalarDecl) (after : CHeap scalarTarget) : Prop :=
  req.element = d ∧ term.Evaluates env req.count ∧ after = before

def evaluated (d : ScalarDecl) (y : CheckedInteger (ScopedDraft scope) env b count)
    (i : I) (h : CHeap scalarTarget) :
    CEvaluatedAllocation scalarTarget (CountEval d) y.term (env i) h :=
  ⟨⟨d,count i⟩,h,rfl,y.evaluates i,rfl⟩

/-- The admission guard includes the allocator's answer. A false guard
must also account for a zero, negative or oversized request. -/
structure Decision (p : Control g) (env : I → IntegerBindings) (test : I → Int)
    (d : ScalarDecl) (count : I → Int) (reply : I → CAllocatorReply) : Prop where
  domain : Nonempty I
  run : ∀ i, ∃ tests, Control.EvalIn (env i) p (test i) tests
  decides : ∀ i, test i ≠ 0 ↔ Admitted d (count i) (reply i)

theorem Decision.agrees (check : Decision p env test d count reply) (i : I)
    {action : CAllocationAction h}
    (outcome : CAllocationResult action ⟨d,count i⟩ (reply i) h') :
    test i ≠ 0 ↔ ∃ ref, outcome.block? = some ref :=
  (check.decides i).trans (admitted_iff outcome)

/-- Only a grant introduces storage. The size measure may instead be
a caller's input size, with a bound on the number of admitted cells. -/
def cells (test count : I → Int) (i : I) :=
  if test i = 0 then 0 else (count i).toNat

def within (ctx : ScopedDraft scope) (work : StepCost) (storage : Storage)
    (capacity : Nat → Nat) :=
  ctx.requiresCost ⟨fun n => work.val (capacity n)⟩ ⟨fun n => storage.peak.val (capacity n)⟩

structure PreparedFresh (ctx : ScopedDraft scope) (p : Control g) (test : I → Int)
    (d : ScalarDecl) (y : CheckedInteger (ScopedDraft scope) env b count)
    (reply : I → CAllocatorReply) (size : I → Nat) (capacity : Nat → Nat) : Prop where
  decision : Decision p env test d count reply
  fits : ∀ i, cells test count i ≤ capacity (size i)
  accepted : within ctx (Usage.freshWork p y.term) (Usage.freshSpace p y.term) capacity
  additional : ctx.requiresResources (Usage.freshCharges p y.term d capacity)

/-- A resize has an existing live object of the given old size. This
condition is required even on a refusal, which preserves that object. -/
structure PreparedResize (ctx : ScopedDraft scope) (p : Control g) (test : I → Int)
    (base : CVarRef (ScopedDraft scope) (CPointerType prev.type))
    (x : CheckedInteger (ScopedDraft scope) env a old)
    (d : ScalarDecl) (y : CheckedInteger (ScopedDraft scope) env b count)
    (reply : I → CAllocatorReply) (size : I → Nat) (capacity : Nat → Nat) : Prop where
  decision : Decision p env test d count reply
  separate : ∀ i, env i base.toNat = none
  possible : ∀ i, Nonempty (CPreparedAllocation scalarTarget ⟨prev,old i⟩)
  fits : ∀ i, cells test count i ≤ capacity (size i)
  accepted : within ctx (Usage.resizeWork p x.term y.term d) (Usage.resizeSpace p x.term y.term) capacity
  additional : ctx.requiresResources (Usage.resizeCharges p base x.term y.term d capacity)

variable {base : CVarRef (ScopedDraft scope) (CPointerType prev.type)}
    {size : I → Nat} {capacity : Nat → Nat}

theorem Decision.prepareFresh (check : Decision p env test d count reply)
    (ctx : ScopedDraft scope) (y : CheckedInteger (ScopedDraft scope) env b count)
    (size : I → Nat) (capacity : Nat → Nat) (fits : ∀ i, cells test count i ≤ capacity (size i))
    (accepted : within ctx (Usage.freshWork p y.term) (Usage.freshSpace p y.term) capacity :=
      by exact sourceCosts)
    (additional : ctx.requiresResources (Usage.freshCharges p y.term d capacity) :=
      by exact sourceCosts) :
    PreparedFresh ctx p test d y reply size capacity := ⟨check,fits,accepted,additional⟩

theorem Decision.prepareResize (check : Decision p env test d count reply)
    (ctx : ScopedDraft scope) (base : CVarRef (ScopedDraft scope) (CPointerType prev.type))
    (x : CheckedInteger (ScopedDraft scope) env a old)
    (y : CheckedInteger (ScopedDraft scope) env b count)
    (possible : ∀ i, Nonempty (CPreparedAllocation scalarTarget ⟨prev,old i⟩))
    (size : I → Nat) (capacity : Nat → Nat) (fits : ∀ i, cells test count i ≤ capacity (size i))
    (separate : ∀ i, env i base.toNat = none := by intro; rfl)
    (accepted : within ctx (Usage.resizeWork p x.term y.term d) (Usage.resizeSpace p x.term y.term) capacity :=
      by exact sourceCosts)
    (additional : ctx.requiresResources (Usage.resizeCharges p base x.term y.term d capacity) :=
      by exact sourceCosts) :
    PreparedResize ctx p test base x d y reply size capacity :=
  ⟨check,separate,possible,fits,accepted,additional⟩

theorem PreparedFresh.bounds (q : PreparedFresh ctx p test d y reply size capacity) (i : I) :
    (Usage.freshPaths p y.term (env i) (test i) (cells test count i)).Fits
      ((Usage.freshWork p y.term).val (capacity (size i)))
      ((Usage.freshSpace p y.term).peak.val (capacity (size i))) ∧
    cells test count i ≤ (Usage.freshSpace p y.term).retained.val (capacity (size i)) := by
  obtain ⟨_,run⟩ := q.decision.run i
  have valid := Usage.fresh_fits run y.term (cells test count i)
  refine ⟨valid.relax ?_ ?_,?_⟩
  · rw [Usage.fresh_constant p y.term (cells test count i),Usage.fresh_constant p y.term (capacity (size i))]
    exact Nat.le_refl _
  · rw [(Usage.fresh_space _ _ _).1,(Usage.fresh_space _ _ (capacity (size i))).1]
    exact q.fits i
  · rw [(Usage.fresh_space _ _ _).2]
    exact q.fits i

theorem PreparedResize.bounds (q : PreparedResize ctx p test base x d y reply size capacity) (i : I) :
    (Usage.resizePaths p x.term y.term d (offset prev (old i).toNat) (env i) (test i)
      (cells test count i)).Fits ((Usage.resizeWork p x.term y.term d).val (capacity (size i)))
      ((Usage.resizeSpace p x.term y.term).peak.val (capacity (size i))) ∧
    cells test count i ≤ (Usage.resizeSpace p x.term y.term).retained.val (capacity (size i)) := by
  obtain ⟨_,run⟩ := q.decision.run i
  refine ⟨(Usage.resize_fits run _ _ _ _ _).relax (Usage.resize_mono _ _ _ _ (q.fits i)) ?_,?_⟩
  · rw [(Usage.resize_space _ _ _ _).1,(Usage.resize_space _ _ _ (capacity (size i))).1]
    exact q.fits i
  · rw [(Usage.resize_space _ _ _ _).2]
    exact q.fits i


abbrev freshLimits (scope : List Type) :=
  ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
    (.memory (MemoryComplexity_poly 1))

abbrev resizeLimits (scope : List Type) :=
  ((ScopedDraft.empty scope).requiring (.time (TimeComplexity_poly 1))).requiring
    (.memory (MemoryComplexity_poly 1))

private theorem fits_request (test count : I → Int) (i : I) :
    cells test count i ≤ (count i).toNat := by
  unfold cells
  split <;> omega

theorem Decision.fresh (check : Decision p env test d count reply)
    (y : CheckedInteger (ScopedDraft scope) env b count) :
    PreparedFresh (freshLimits scope) p test d y reply (fun i => (count i).toNat) id :=
  ⟨check,fits_request test count,⟨⟨True.intro,constant_work (Usage.freshWork p y.term)
    (Usage.freshSpace p y.term).peak (fun n => Nat.le_of_eq (Usage.fresh_constant p y.term n))⟩,
    Usage.linear_cells (s := Usage.freshSpace p y.term)
      (fun n => (Usage.fresh_space p y.term n).1) (Usage.freshWork p y.term)⟩,trivial⟩

theorem Decision.resize (check : Decision p env test d count reply)
    (base : CVarRef (ScopedDraft scope) (CPointerType prev.type))
    (x : CheckedInteger (ScopedDraft scope) env a old)
    (y : CheckedInteger (ScopedDraft scope) env b count)
    (possible : ∀ i, Nonempty (CPreparedAllocation scalarTarget ⟨prev,old i⟩))
    (separate : ∀ i, env i base.toNat = none := by intro; rfl) :
    PreparedResize (resizeLimits scope) p test base x d y reply (fun i => (count i).toNat) id :=
  ⟨check,separate,possible,fits_request test count,⟨⟨True.intro,
    Usage.resize_linear p x.term y.term d (Usage.resizeSpace p x.term y.term).peak⟩,
    Usage.linear_cells (s := Usage.resizeSpace p x.term y.term)
      (fun n => (Usage.resize_space p x.term y.term n).1) (Usage.resizeWork p x.term y.term d)⟩,trivial⟩

theorem PreparedFresh.live (q : PreparedFresh ctx p test d y reply size capacity) (i : I)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count i⟩ (reply i) h') :
    h'.liveCells = h.liveCells + cells test count i := by
  have yes := q.decision.agrees i outcome
  cases got : outcome.block? with
  | none =>
    have off : test i = 0 := by
      apply Classical.byContradiction
      intro hn
      obtain ⟨_,e⟩ := yes.mp hn
      rw [got] at e
      contradiction
    rw [outcome.unchanged_of_no_block got,cells,ite_eq_left off,Nat.add_zero]
  | some ref =>
    rw [cells,ite_eq_right (yes.mpr ⟨_,got⟩)]
    exact outcome.fresh_size got (fun r => r.count.toNat)

theorem PreparedResize.live (q : PreparedResize ctx p test base x d y reply size capacity)
    (i : I) {original : CDynamicMemoryBlock h ⟨prev,old i⟩}
    (outcome : CAllocationResult (.resize original) ⟨d,count i⟩ (reply i) h') :
    h'.liveCells + cells test old i = h.liveCells + cells test count i := by
  have yes := q.decision.agrees i outcome
  cases got : outcome.block? with
  | none =>
    have off : test i = 0 := by
      apply Classical.byContradiction
      intro hn
      obtain ⟨_,e⟩ := yes.mp hn
      rw [got] at e
      contradiction
    rw [outcome.unchanged_of_no_block got,cells,cells,ite_eq_left off,ite_eq_left off]
  | some ref =>
    have on := yes.mpr ⟨_,got⟩
    rw [cells,cells,ite_eq_right on,ite_eq_right on]
    exact outcome.resize_size got (fun r => r.count.toNat)

def releaseWork (base : CVarRef (ScopedDraft scope) (CPointerType prev.type)) : StepCost :=
  CResource.seqCombine ((CExpr.var base).resource CExpr.work) ⟨fun _ => 2⟩

def releaseSpace (base : CVarRef (ScopedDraft scope) (CPointerType prev.type)) : Storage :=
  Usage.temporary (.var base)

structure PreparedRelease (ctx : ScopedDraft scope)
    (base : CVarRef (ScopedDraft scope) (CPointerType prev.type)) : Prop where
  accepted : ctx.requiresCost (releaseWork base) (releaseSpace base).peak
  additional : ctx.requiresResources (Usage.releaseCharges base)

theorem prepareRelease (ctx : ScopedDraft scope)
    (base : CVarRef (ScopedDraft scope) (CPointerType prev.type))
    (accepted : ctx.requiresCost (releaseWork base) (releaseSpace base).peak := by exact sourceCosts)
    (additional : ctx.requiresResources (Usage.releaseCharges base) := by exact sourceCosts) :
    PreparedRelease ctx base := ⟨accepted,additional⟩

section
open CExpr (Paths operationPaths operationPaths_fits)
variable {R : Type} [CResourceType R] [CResource R] {prices : SourceCharges R}
    {law : SourceLaw R} {limit : R}

/-- A primitive may consume any charge covered by its source contract.
This includes shorter copies. Relating measurements to such a charge
is a separate obligation of the resource model. -/
def Usage.covered (law : SourceLaw R) (bound : R) : Paths law :=
  ⟨fun r => law.covers r bound⟩

private theorem primitive (bound : R) : (Usage.covered law bound).Fits bound :=
  ⟨⟨bound,law.refl _⟩, fun _ h => h⟩

private theorem guarded {s t : Paths law} {u v : R} (hs : s.Fits u) (ht : t.Fits v) :
    (Usage.guarded s t).Fits (Usage.guarded u v) :=
  hs.seq (ht.choice (Paths.single_fits CResource.zero))

/-- The same limit covers a refusal and every grant. Both pay for the
guard. Only the granted path includes count evaluation and reservation. -/
theorem PreparedFresh.paths
    (q : PreparedFresh (ctx.limiting prices law limit) p test d y reply size capacity) :
    (Usage.guarded (operationPaths law prices g none)
      (CResource.seqCombine (operationPaths law prices y.term.expr none)
        (Usage.covered law (prices.reserve d.type capacity)))).Fits limit :=
  (guarded (operationPaths_fits law prices)
    ((operationPaths_fits law prices).seq (primitive _))).weaken q.additional.2

theorem PreparedResize.paths
    (q : PreparedResize (ctx.limiting prices law limit) p test base x d y reply size capacity) :
    (Usage.guarded (operationPaths law prices g none)
      (CResource.seqCombine (operationPaths law prices x.term.expr none)
        (CResource.seqCombine (operationPaths law prices y.term.expr none)
          (CResource.seqCombine (operationPaths law prices (.var base) none)
            (CResource.seqCombine (Usage.covered law (prices.reserve d.type capacity))
              (CResource.seqCombine (Usage.covered law
                (prices.copyPrefix prev.type d.type (fun n => offset d (capacity n))))
                (Usage.covered law (prices.release prev.type)))))))).Fits limit :=
  (guarded (operationPaths_fits law prices)
    ((operationPaths_fits law prices).seq ((operationPaths_fits law prices).seq
      ((operationPaths_fits law prices).seq ((primitive _).seq ((primitive _).seq (primitive _))))))).weaken
        q.additional.2

theorem PreparedRelease.paths (q : PreparedRelease (ctx.limiting prices law limit) base) :
    (CResource.seqCombine (operationPaths law prices (.var base) none)
      (Usage.covered law (prices.release prev.type))).Fits limit :=
  ((operationPaths_fits law prices).seq (primitive _)).weaken q.additional.2

end

theorem PreparedRelease.bounds (_q : PreparedRelease ctx base) {len : Int}
    (ref : CDynamicMemoryBlock h ⟨prev,len⟩) (n : Nat) :
    (((CExpr.var base).usage n).seq (.exactCost 2 0)).Fits
      ((releaseWork base).val n) ((releaseSpace base).peak.val n) ∧
    (h.free ref).liveCells + len.toNat = h.liveCells := by
  refine ⟨?_,h.free_size ref (fun r => r.count.toNat)⟩
  exact ((CExpr.var base).resource_fits n).seq (CExpr.Usage.exact_fits 2 0)

private theorem exists_handle {len : Int}
    (possible : Nonempty (CPreparedAllocation scalarTarget ⟨prev,len⟩)) :
    ∃ h : CHeap scalarTarget, Nonempty (CDynamicMemoryBlock h ⟨prev,len⟩) := by
  let allocated := (CHeap.empty scalarTarget).allocate .fresh ⟨prev,len⟩ (fun _ _ => true)
  obtain ⟨ready⟩ := possible
  obtain ⟨ref,_⟩ := allocated.2.exists_of_grant ready rfl
  exact ⟨_,⟨ref⟩⟩

theorem PreparedResize.inhabited (q : PreparedResize ctx p test base x d y reply size capacity)
    (i : I) : ∃ h : CHeap scalarTarget, Nonempty (CDynamicMemoryBlock h ⟨prev,old i⟩) :=
  exists_handle (q.possible i)

theorem PreparedRelease.inhabited (_q : PreparedRelease ctx base) :
    ∃ h : CHeap scalarTarget, Nonempty (CDynamicMemoryBlock h ⟨prev,1⟩) := by
  apply exists_handle
  refine ⟨⟨scalarLayout prev,rfl,Int.zero_lt_one,?_⟩⟩
  change 1 * stride prev ≤ scalarTarget.sizeMax
  unfold stride
  generalize prev.kind = k
  cases k <;> first | decide | rename_i kind; cases kind <;> decide

end LeanC.Native.Heap
