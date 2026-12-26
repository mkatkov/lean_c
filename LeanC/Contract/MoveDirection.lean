import LeanC.Contract.ByteIteration

/-! Does equality of live interior addresses suffice to select the safe
copy order? The traversal compares the destination with source cells.
A positive hit means reverse. A miss or a hit at zero means forward. -/
namespace LeanC.MoveDirection
open LeanC.Contracts LeanC.BoundedScan LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open LeanC.ByteTransfer LeanC.LibcScan LeanC.CResource

variable {h : CHeap scalarTarget} {dn sn : Int} {start off n : Nat}
    {dst : CDynamicMemoryBlock h ⟨byte,dn⟩} {src : CDynamicMemoryBlock h ⟨byte,sn⟩}
    {w : Contents} {xs : Bytes n} {ctx : ScopedDraft ByteOffset.scope}

/-- Local typing experiment. The semantic rule below requires both
operands to designate live cells and excludes one-past comparisons. -/
local instance {α : Type} [IsPointedCType α] :
    BinOpSig CEqOp (CPointerType α) CInt32Type where

def left := Pointer.var (d := byte) (⟨0,rfl⟩ : ByteOffset.Root)
def right := ByteOffset.path false ⟨1,rfl⟩

private def same {a b : CExpr (ScopedDraft ByteOffset.scope) (CPointerType CUInt8Type)}
    (_ : Pointer byte a) (_ : Pointer byte b) : CExpr (ScopedDraft ByteOffset.scope) CInt32Type :=
  .binop CEqOp.eq a b

def expr := same left right

def probe (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off : Nat) (i : Fin n) : Option Unit :=
  if (dst.id,start) = (src.id,off+i.val) then some () else none

/-- Both live references belong to the same heap. Equal addresses
therefore require the same generation and element within that generation.
The comparison reads neither byte. -/
def body (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off : Nat) : Probes n Contents Unit := fun r =>
  r.final = r.initial ∧
  ∃ (a : Fin dn.toNat) (b : Fin sn.toNat) (t u : Nat),
    Pointer.EvalIn (ByteOffset.bindings r.input) dn.toNat start left a.val t ∧
    Pointer.EvalIn (ByteOffset.bindings r.input) sn.toNat off right b.val u ∧
    r.result = if (dst.id,a.val) = (src.id,b.val) then some () else none

/-- Equality probes use a single interior address on the left.
Only the right argument needs an entire slice of length n. -/
theorem bodyAt_iff (fits : 0 < n → start < dn.toNat) (source : off+n ≤ sn.toNat)
    (r : Run (Fin n) (Option Unit) Contents Unit) :
    body dst start src off r ↔ r.final = r.initial ∧ r.result = probe dst start src off r.input := by
  have inside := fits (Nat.zero_lt_of_lt r.input.isLt)
  have a : Pointer.EvalIn (ByteOffset.bindings r.input) dn.toNat start left start 0 :=
    .var (by omega)
  have b : Pointer.EvalIn (ByteOffset.bindings r.input) sn.toNat off right (off+r.input.val) 0 :=
    ByteOffset.address src source false ⟨1,rfl⟩ r.input
  constructor
  · rintro ⟨same,x,y,t,u,ax,by',answer⟩
    rw [(ax.unique a).1,(by'.unique b).1] at answer
    exact ⟨same,answer⟩
  · rintro ⟨same,answer⟩
    have := r.input.isLt
    exact ⟨same,⟨start,by omega⟩,⟨off+r.input.val,by omega⟩,_,_,a,b,answer⟩

theorem body_iff (fits : start+n ≤ dn.toNat) (source : off+n ≤ sn.toNat)
    (r : Run (Fin n) (Option Unit) Contents Unit) :
    body dst start src off r ↔ r.final = r.initial ∧ r.result = probe dst start src off r.input := by
  exact bodyAt_iff (fun _ => by omega) source r

def inv (_ : Contents) (_ : Nat) := True

theorem searchAt (fits : 0 < n → start < dn.toNat) (source : off+n ≤ sn.toNat)
    (paid : BoundedScan.Admitted ctx expr n) :
    CContext.Satisfies ctx (traversalSpec expr inv (fun _ => probe (n := n) dst start src off))
      (fun _ _ => False) (traversals inv (body dst start src off))
      (scanWork expr) (scanCells expr) (BoundedScan.charges expr n) := by
  refine (BoundedScan.construct ?_ (fun _ _ _ _ => trivial) paid.accepted paid.additional).2
  intro pos
  apply CContext.satisfies_expr_iff.mpr
  refine ⟨paid.body pos,?_⟩
  constructor
  · intro i s _
    exact ⟨⟨i,s,probe dst start src off i,s,()⟩,(bodyAt_iff fits source _).mpr ⟨rfl,rfl⟩,rfl,rfl⟩
  · exact fun _ _ => trivial
  · exact fun r run => ((bodyAt_iff fits source r).mp run).symm
  · exact fun _ _ _ hit => hit.elim
  · exact fun _ _ => trivial
  · exact fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩
  · simp [probeSpec]

theorem search (fits : start+n ≤ dn.toNat) (source : off+n ≤ sn.toNat)
    (paid : BoundedScan.Admitted ctx expr n) :
    CContext.Satisfies ctx (traversalSpec expr inv (fun _ => probe (n := n) dst start src off))
      (fun _ _ => False) (traversals inv (body dst start src off))
      (scanWork expr) (scanCells expr) (BoundedScan.charges expr n) := by
  exact searchAt (fun _ => by omega) source paid

def backward : Option (Fin n × Unit) → Bool
  | none => false
  | some (i,_) => decide (0 < i.val)

def choose (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) :=
  backward (scan (probe (n := n) dst start src off) 0)

theorem correct {r : Option (Fin n × Unit)} (first : First (probe dst start src off) 0 r) :
    backward r = reverseNeeded dst start src off n := by
  apply Bool.eq_iff_iff.mpr
  rw [reverseNeeded_iff]
  cases r with
  | none =>
    simp only [backward,Bool.false_eq_true,false_iff]
    rintro ⟨i,_,same⟩
    have := first i (Nat.zero_le _)
    simp [probe,same] at this
  | some pair =>
    rcases pair with ⟨i,⟨⟩⟩
    have hit := first.2.1
    simp only [probe,ite_eq_left_iff,reduceCtorEq,imp_false,Decidable.not_not] at hit
    rw [backward,decide_eq_true_eq]
    refine ⟨fun pos => ⟨i,pos,hit⟩,?_⟩
    rintro ⟨j,pos,eq⟩
    have := (Prod.mk.inj (hit.symm.trans eq)).2
    omega

theorem choose_eq :
    choose dst start src off n = reverseNeeded dst start src off n :=
  correct (complete (probe (n := n) dst start src off)).spec.2.1

theorem safe : SafeOrder dst start src off n (choose dst start src off n) := by
  rw [choose_eq]
  exact move_safe _ _ _ _ _

/-- The scan is followed by one decision and a single copy. Reserve
a saved result cell across the body in addition to reusable scratch. -/
def copyWork (b : Bool) := IterationCost.work (ByteOffset.dst b) (ByteOffset.src b)
def copyCells (b : Bool) := IterationCost.cells (ByteOffset.dst b) (ByteOffset.src b)
def work := seqCombine (scanWork expr) (branchCombine (copyWork true) (copyWork false))
def cells : CellCost :=
  ⟨fun k => (seqCombine (scanCells expr) (branchCombine (copyCells true) (copyCells false))).val k + 1⟩

def charges (n : Nat) : SourceCosts :=
  SourceCosts.seq (BoundedScan.charges expr n) (fun prices =>
    branchCombine (IterationCost.charges (ByteOffset.dst true) (ByteOffset.src true) n prices)
      (IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false) n prices))

theorem bounds (k : Nat) : work.val k ≤ 6 + k * 25 ∧ cells.val k ≤ 2 := by
  have t := forNTimeAux_le (body := fun _ => iterWork expr) (K := 8)
    (fun _ _ => Nat.le_refl _) k k
  have m := forNMemAux_le (body := fun _ => iterCells expr) (K := 0)
    (fun _ _ => Nat.le_refl _) k k
  change 3 + forNTimeAux k (fun _ => iterWork expr) k +
      (max ((copyWork true).val k) ((copyWork false).val k) + 1) ≤ _ ∧
    max (1 + forNMemAux k (fun _ => iterCells expr) k)
      (max ((copyCells true).val k) ((copyCells false).val k)) + 1 ≤ _
  simp only [copyWork,copyCells,IterationCost.work_eq,IterationCost.cells_eq]
  change 3 + forNTimeAux k (fun _ => iterWork expr) k +
      (max (2 + k * 17) (2 + k * 11) + 1) ≤ _ ∧
    max (1 + forNMemAux k (fun _ => iterCells expr) k)
      (max (1 + if k = 0 then 0 else 0) (1 + if k = 0 then 0 else 0)) + 1 ≤ _
  change forNMemAux k (fun _ => iterCells expr) k ≤ 0 at m
  simp only [ite_self]
  omega

theorem complexity : SourceRequirement.complexity (TimeComplexity_poly 1)
    MemoryComplexity_O1 work cells := by
  refine ⟨⟨31,0,fun k _ => ?_⟩,BigO.const_le_one _ (K := 2) (fun k => (bounds k).2)⟩
  have := (bounds k).1
  change work.val k ≤ 31 * max (k ^ 1) 1
  rw [Nat.pow_one]
  omega

def usage (r : Option (Fin n × Unit)) (tr : List Nat) : CExpr.Usage := fun t m =>
  ∃ s, ((scanUsage expr r tr).seq (CExpr.Usage.unit.seq
    (IterationCost.usage (ByteOffset.dst (backward r)) (ByteOffset.src (backward r)) n))) t s ∧
    m = s+1

theorem usage_fits {p : Fin n → Option Unit} {r : Option (Fin n × Unit)} {tr : List Nat}
    (v : Visits p 0 r tr) : (usage r tr).Fits (work.val n) (cells.val n) := by
  have fit := (scan_fits expr v).seq ((CExpr.Usage.exact_fits 1 0).seq
    (IterationCost.usage_fits (ByteOffset.dst (backward r)) (ByteOffset.src (backward r)) n))
  obtain ⟨t,m,run⟩ := fit.1
  refine ⟨⟨t,m+1,m,run,rfl⟩,?_⟩
  rintro _ _ ⟨_,path,rfl⟩
  obtain ⟨t',m'⟩ := fit.2 path
  change _ ≤ (scanWork expr).val n + (max ((copyWork true).val n) ((copyWork false).val n) + 1) ∧
    _ ≤ max ((scanCells expr).val n) (max ((copyCells true).val n) ((copyCells false).val n)) + 1
  unfold copyWork copyCells
  cases b : backward r <;> rw [b] at t' m' <;> omega

structure Admitted (ctx : ScopedDraft ByteOffset.scope) (n : Nat) : Prop where
  direction : BoundedScan.Admitted ctx expr n
  copy : ∀ b, IterationCost.Admitted ctx (ByteOffset.dst b) (ByteOffset.src b) n
  accepted : ctx.requiresCost work cells
  additional : ctx.requiresResources (charges n)

abbrev History (n : Nat) := (Option (Fin n × Unit) × List Nat) × List Event

/-- The copy receives the scan's actual decision. The history retains
the visited prefix, the hit (if any), and the writes in execution order. -/
def runs (w : Contents) (dst : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off n : Nat) :
    Behavior Unit Unit Contents (History n) := fun r =>
  entry h w r.initial ∧
  traversals inv (body dst start src off) ⟨(),r.initial,r.history.1.1,r.initial,r.history.1.2⟩ ∧
  Iteration.Steps (copyBody dst start src off n (backward r.history.1.1)) 0
    r.initial r.final r.history.2

theorem run_usage {r} (run : runs w dst start src off n r) :
    (usage r.history.1.1 r.history.1.2).Fits (work.val n) (cells.val n) := by
  obtain ⟨q,v,_⟩ := run.2.1.2.2
  exact usage_fits v

/-- Each extension model sees exactly the visited address comparisons
and the arm selected by this run, under the composed admission. -/
theorem Admitted.paths {R : Type} [CResourceType R] [CResource R]
    {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    (paid : Admitted (ctx.limiting prices law limit) n)
    {r} (run : runs w dst start src off n r) (visits : Nat → R)
    (actual : ∀ j ∈ r.history.1.2, (CExpr.operationPaths law prices expr none).has (visits j))
    {transfer : R}
    (copied : (IterationCost.paths (ByteOffset.dst (backward r.history.1.1))
      (ByteOffset.src (backward r.history.1.1)) n law prices).has transfer) :
    law.covers (seqCombine
      (seqCombine (prices.store CUInt64Type)
        (selected law prices visits r.history.1.1.isSome r.history.1.2))
      (law.selected transfer)) limit := by
  obtain ⟨q,v,_⟩ := run.2.1.2.2
  apply law.trans _ paid.additional.2
  apply law.seq (law.seq (law.refl _) (v.covered expr law prices visits actual))
  have cover := (IterationCost.paths_fit _ _ _ _ _).2 transfer copied
  cases b : backward r.history.1.1 <;> rw [b] at cover
  · exact law.no _ cover
  · exact law.yes _ cover

def spec (p : Plan w dst start n) (src : CDynamicMemoryBlock h ⟨byte,sn⟩) (off : Nat) :
    Contract Unit Unit Contents (Nat × Nat) (History n) where
  requires _ := entry h w
  ensures _ _ _ := p.post
  modifies _ _ := footprint dst start n
  history r := First (probe dst start src off) 0 r.history.1.1 ∧
    r.history.1.2 = List.range (stop r.history.1.1) ∧ r.history.2 = List.ofFn p.event
  time k := 6 + k*25
  memory _ := 2

theorem construct (fits : start+n ≤ dn.toNat) (ok : ValidContents h w)
    (source : LibcDifference.Slice w src off xs) (paid : Admitted ctx n) :
    CContext.Satisfies ctx (spec (move dst start fits ok source) src off)
      (fun tr => Iteration.writes written tr.2) (runs w dst start src off n)
      work cells (charges n) := by
  have scanOk := search (dst := dst) (src := src) fits source.1 paid.direction
  have copyOk := checkCopy fits ok source (move_safe dst start src off n) (paid.copy _)
  let p := move dst start fits ok source
  have result (r) (run : runs w dst start src off n r) :
      p.post r.final ∧ (spec p src off).history r := by
    have first : First (probe dst start src off) 0 r.history.1.1 :=
      (scanOk.ensures _ run.2.1).1
    have steps := run.2.2
    rw [correct first] at steps
    have path : Iteration.runs (entry h w)
        (copyBody dst start src off n (reverseNeeded dst start src off n))
        ⟨(),r.initial,(),r.final,r.history.2⟩ := ⟨run.1,steps⟩
    exact ⟨copyOk.ensures _ path,first,(scanOk.history _ run.2.1).1,copyOk.history _ path⟩
  refine ⟨⟨?_,fun _ run => run.1,fun r run => (result r run).1,?_,
    fun r run => (result r run).2,bounds,by simp [spec]⟩,paid.accepted,paid.additional⟩
  · rintro ⟨⟩ y ⟨rfl,_⟩
    obtain ⟨⟨⟨⟩,s,q,z,tr⟩,actual,_,init⟩ := scanOk.covers () y trivial
    change s = y at init
    subst s
    have decision := correct (scanOk.ensures _ actual).1
    change backward q = _ at decision
    have same : z = y := (scanOk.ensures _ actual).2
    subst z
    refine ⟨⟨(),y,(),p.final,(⟨q,tr⟩,List.ofFn p.event)⟩,
      ⟨⟨rfl,ok⟩,actual,?_⟩,rfl,rfl⟩
    change Iteration.Steps (copyBody dst start src off n (backward q)) 0 y p.final _
    rw [decision]
    exact Checked.execute _ copyOk ok
  · rintro r run j hit
    change Iteration.writes written r.history.2 j at hit
    rw [(result r run).2.2.2] at hit
    rcases hit with ⟨e,member,eq⟩
    obtain ⟨i,rfl⟩ := List.mem_ofFn.mp member
    exact (p.writes_iff (g := j.1) (j := j.2)).mp ⟨i,eq⟩

end LeanC.MoveDirection
