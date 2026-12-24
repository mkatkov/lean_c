import LeanC.Contract.LiveSearch
import LeanC.Contract.RecordCost

/-! Compose the actual search, move and clear relations. A cut partitions
the slice, so each suffix length determines both budgets. These are
source loop costs, before argument preparation and function activation. -/
namespace LeanC.ConsumeRecord
open LeanC.Clight.IntegerModel LeanC.Native.Heap LeanC.LibcScan
open LeanC.Contracts LeanC.LibcDifference LeanC.ByteTransfer LeanC.CResource

variable {h : CHeap scalarTarget} {count : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {w after : Contents} {xs : Bytes n} {c : Int}
    {ctx : ScopedDraft LibcBuffer.scope}

def transferContext (ctx : ScopedDraft LibcBuffer.scope) : ScopedDraft ByteOffset.scope :=
  {ctx with}

def charges (cut : Option (Fin n)) : SourceCosts := fun prices =>
  seqCombine (BoundedScan.charges LibcMemchr.probeExpr n prices)
    (branchCombine (match cut with
      | none => zero
      | some i => seqCombine
          (IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false) (remaining i) prices)
          (IterationCost.charges fillDst LibcMemchr.needle.expr (i.val+1) prices)) zero)

structure Admitted (ctx : ScopedDraft LibcBuffer.scope) (n : Nat) : Prop where
  search : BoundedScan.Admitted ctx LibcMemchr.probeExpr n
  move : ∀ i : Fin n, IterationCost.Admitted (transferContext ctx)
    (ByteOffset.dst false) (ByteOffset.src false) (remaining i)
  clear : ∀ i : Fin n, IterationCost.Admitted ctx fillDst LibcMemchr.needle.expr (i.val+1)
  accepted : ctx.requiresCost RecordCost.work RecordCost.cells
  additional : ∀ cut : Option (Fin n), ctx.requiresResources (charges cut)

/-- No transfer is requested on a miss. For a hit the initial state
of the clear is precisely the final state produced by the move. -/
def update (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat)
    (w after : Contents) (log : List Event) : Option (Fin n) → Prop
  | none => after = w ∧ log = []
  | some i => ∃ mid a b,
      Iteration.Steps (copyBody ref start ref (start+(i.val+1)) (remaining i) false) 0 w mid a ∧
      Iteration.Steps (fillBody ref (start+remaining i) (i.val+1) 0) 0 mid after b ∧
      log = a ++ b

def trace (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat)
    (xs : Bytes n) : Option (Fin n) → List Event
  | none => []
  | some i => List.ofFn (fun j => ((ref.id,start+j.val),compact xs i j))

theorem update_iff (paid : Admitted ctx n) (ok : ValidContents h w)
    (s : Slice w ref start xs) {log : List Event} :
    update ref start w after log (memchr xs c) ↔
      Post w ref start xs c (length (memchr xs c)) after ∧
      log = trace ref start xs (memchr xs c) := by
  cases found : memchr xs c with
  | none =>
    constructor
    · rintro ⟨rfl,rfl⟩
      exact ⟨miss ok s found,rfl⟩
    · exact fun h => ⟨h.1.unchanged found,h.2⟩
  | some i =>
    let p := movePlan ok s i
    have move : Checked p (transferContext ctx) (ByteOffset.dst false) (ByteOffset.src false)
        (copyBody ref start ref (start+(i.val+1)) (remaining i) false) := by
      have eq : p.backward = false := forward ok s i
      rw [← eq]
      exact checkCopy p.fits ok (suffix_slice s i) (move_safe _ _ _ _ _)
        (by change IterationCost.Admitted _ (ByteOffset.dst p.backward) (ByteOffset.src p.backward) _
            rw [eq]; exact paid.move i)
    have clear (mid : Contents) : Checked (clearPlan s i mid) ctx fillDst LibcMemchr.needle.expr
        (fillBody ref (start+remaining i) (i.val+1) 0) :=
      checkFill (clearPlan s i mid).fits (by decide) (paid.clear i)
    constructor
    · rintro ⟨mid,a,b,moved,cleared,rfl⟩
      obtain ⟨mp,rfl⟩ := Checked.outcome p move ok moved
      obtain ⟨cp,rfl⟩ := Checked.outcome _ (clear mid) mp.2.1 cleared
      exact ⟨hit ok s found mp.1 cp.1,events ok s i mid⟩
    · rintro ⟨post,rfl⟩
      have canonical := hit ok s found (mid := p.final) rfl
        (after := (clearPlan s i p.final).final) rfl
      rw [(post.unique canonical).2]
      exact ⟨p.final,_,_,Checked.execute p move ok,
        Checked.execute _ (clear p.final) (p.final_valid ok),(events ok s i p.final).symm⟩

abbrev History := List Nat × List Event

def writes (hist : History) := Iteration.writes written hist.2

def spec (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat)
    (xs : Bytes n) : Contract Int Nat Contents (Nat × Nat) History where
  requires c y := ValidContents h y ∧ Slice y ref start xs ∧ InRange .s32 c
  ensures c y := Post y ref start xs c
  modifies _ _ := footprint ref start n
  history r := r.history = (List.range (LibcMemchr.endOfReads (memchr xs r.input)),
    trace ref start xs (memchr xs r.input))
  time := RecordCost.work.val
  memory := RecordCost.cells.val

def runs (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) (start : Nat)
    (xs : Bytes n) : Behavior Int Nat Contents History := fun r =>
  (spec ref start xs).requires r.input r.initial ∧ ∃ found,
    LiveSearch.runs r.initial ref start xs ⟨(),r.input,found,r.input,r.history.1⟩ ∧
    r.result = length (found.map Prod.fst) ∧
    update ref start r.initial r.final r.history.2 (found.map Prod.fst)

/-- A miss runs neither writing loop. On a hit the search cursor
determines the extent of each loop and the length of the result. -/
theorem runs_iff (paid : Admitted ctx n) (r : Run Int Nat Contents History) :
    runs ref start xs r ↔ (spec ref start xs).requires r.input r.initial ∧
      Post r.initial ref start xs r.input r.result r.final ∧ (spec ref start xs).history r := by
  constructor
  · rintro ⟨pre,found,search,len,changed⟩
    obtain ⟨answer,reads⟩ := LiveSearch.observe pre.2.1 search
    change found.map Prod.fst = memchr xs r.input at answer
    rw [answer] at len changed
    obtain ⟨post,hist⟩ := (update_iff paid pre.1 pre.2.1).mp changed
    exact ⟨pre,len.symm ▸ post,Prod.ext reads hist⟩
  · rintro ⟨pre,post,hist⟩
    have eq : r.history = (List.range (LibcMemchr.endOfReads (memchr xs r.input)),
        trace ref start xs (memchr xs r.input)) := hist
    refine ⟨pre,BoundedScan.scan (matchByte xs r.input) 0,?_,post.count_eq,?_⟩
    · rw [eq]
      exact LiveSearch.execute pre.1 pre.2.1 pre.2.2 paid.search
    · rw [eq]
      exact (update_iff paid pre.1 pre.2.1 (c := r.input)).mpr ⟨post.count_eq ▸ post,rfl⟩

theorem execute (paid : Admitted ctx n) (ok : ValidContents h w) (s : Slice w ref start xs)
    (arg : InRange .s32 c) :
    ∃ y, runs ref start xs ⟨c,w,length (memchr xs c),y,
      (List.range (LibcMemchr.endOfReads (memchr xs c)),trace ref start xs (memchr xs c))⟩ := by
  suffices ∃ y, Post w ref start xs c (length (memchr xs c)) y by
    obtain ⟨y,post⟩ := this
    exact ⟨y,(runs_iff paid _).mpr ⟨⟨ok,s,arg⟩,post,rfl⟩⟩
  cases found : memchr xs c with
  | none => exact ⟨w,miss ok s found⟩
  | some i =>
    let mid := (movePlan ok s i).final
    exact ⟨(clearPlan s i mid).final,hit ok s found (mid := mid) rfl rfl⟩

theorem holds (paid : Admitted ctx n) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) :
    Holds (spec ref start xs) writes (runs ref start xs) RecordCost.work RecordCost.cells := by
  refine ⟨?_,fun _ run => run.1,fun _ run => ((runs_iff paid _).mp run).2.1,?_,
    fun _ run => ((runs_iff paid _).mp run).2.2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,
    by simp [spec]⟩
  · intro c y pre
    obtain ⟨z,run⟩ := execute paid pre.1 pre.2.1 pre.2.2
    exact ⟨_,run,rfl,rfl⟩
  · rintro r run loc ⟨e,member,rfl⟩
    have hist : r.history.2 = trace ref start xs (memchr xs r.input) :=
      congrArg Prod.snd ((runs_iff paid _).mp run).2.2
    rw [hist] at member
    generalize memchr xs r.input = answer at member
    cases answer with
    | none => simp [trace] at member
    | some i =>
      simp only [trace,List.mem_ofFn] at member
      obtain ⟨j,rfl⟩ := member
      exact ⟨rfl,Nat.le_add_right _ _,Nat.add_lt_add_left j.isLt _⟩

theorem costs (paid : Admitted ctx n) {r : Run Int Nat Contents History}
    (run : runs ref start xs r) :
    ctx.requiresCost RecordCost.work RecordCost.cells ∧
    ctx.requiresResources (charges (memchr xs r.input)) ∧
    (RecordCost.usage (BoundedScan.scan (matchByte xs r.input) 0) r.history.1).Fits
      (RecordCost.work.val n) (RecordCost.cells.val n) := by
  obtain ⟨pre,found,search,_⟩ := run
  have v := LiveSearch.visits pre.2.1 search
  have eq : found = BoundedScan.scan (matchByte xs r.input) 0 := v.spec.1
  subst found
  exact ⟨paid.accepted,paid.additional _,RecordCost.usage_fits v⟩

/-- Cover the visited search prefix and only the selected branch. On a
hit both writing paths use the cut from this run, in move-then-clear order.
On a miss neither loop incurs even a cursor initialization. -/
theorem Admitted.paths {R : Type} [CResourceType R] [CResource R]
    {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    (paid : Admitted (ctx.limiting prices law limit) n)
    {r : Run Int Nat Contents History} (run : runs ref start xs r) (visits : Nat → R)
    (actual : ∀ j ∈ r.history.1,
      (CExpr.operationPaths law prices LibcMemchr.probeExpr none).has (visits j))
    {transfer : R}
    (updated : (match memchr xs r.input with
      | none => CExpr.Paths.single (law := law) zero
      | some i => seqCombine
          (IterationCost.paths (ByteOffset.dst false) (ByteOffset.src false) (remaining i) law prices)
          (IterationCost.paths fillDst LibcMemchr.needle.expr (i.val+1) law prices)).has transfer) :
    law.covers (seqCombine
      (seqCombine (prices.store CUInt64Type)
        (BoundedScan.selected law prices visits (memchr xs r.input).isSome r.history.1))
      (law.selected transfer)) limit := by
  obtain ⟨pre,found,search,_⟩ := run
  have v := LiveSearch.visits pre.2.1 search
  have answer : found.map Prod.fst = memchr xs r.input := (LiveSearch.observe pre.2.1 search).1
  have hit : (memchr xs r.input).isSome = found.isSome := by rw [← answer]; cases found <;> rfl
  apply law.trans _ (paid.additional (memchr xs r.input)).2
  rw [hit]
  apply law.seq (law.seq (law.refl _) (v.covered LibcMemchr.probeExpr law prices visits actual))
  cases cut : memchr xs r.input <;> rw [cut] at updated
  · exact law.no _ ((CExpr.Paths.single_fits _).2 transfer updated)
  · exact law.yes _ (((IterationCost.paths_fit _ _ _ _ _).seq
      (IterationCost.paths_fit _ _ _ _ _)).2 transfer updated)

end LeanC.ConsumeRecord
