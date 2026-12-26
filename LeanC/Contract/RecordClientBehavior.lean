import LeanC.Contract.RecordClientLocate
import LeanC.Contract.MemoryWriter
import LeanC.Contract.SearchObservation

/-! The client observes the search prefix, result length and ordered writes.
Its three imports may be replaced independently. Each writer receives the
heap produced by the previous call, including any unknown cells. -/
namespace LeanC.RecordClient
open LeanC.Contracts LeanC.Clight.IntegerModel LeanC.Native.Heap
open LeanC.LibcBuffer (byte)
open LeanC.LibcScan LeanC.BoundedScan
open LeanC.LibcDifference (Slice)
open LeanC.ConsumeRecord LeanC.ByteTransfer

variable {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {xs : Bytes n}
    {w y : Contents} {c : Int} {ctx : Local}

/-- Only the calls used by this client. The two roots of the move refer
to the same live allocation, but its two ranges may overlap. -/
structure Providers where
  search : ∀ {h : CHeap scalarTarget} {dn : Int} {n : Nat}, Contents →
    CDynamicMemoryBlock h ⟨byte,dn⟩ → Nat → Bytes n → Traversals n Int Unit
  move : ∀ {h : CHeap scalarTarget} {dn : Int}, Contents →
    CDynamicMemoryBlock h ⟨byte,dn⟩ → Nat → Nat → Nat → MemoryWriter.Call
  fill : ∀ {h : CHeap scalarTarget} {dn : Int}, Contents →
    CDynamicMemoryBlock h ⟨byte,dn⟩ → Nat → Nat → Int → MemoryWriter.Call

def providers : Providers where
  search := LiveSearch.runs
  move := fun w ref start off n => MemoryWriter.moveRuns w ref start ref off n
  fill := MemoryWriter.fillRuns

def searchSpec (xs : Bytes n) :=
  (traversalSpec Traversal.search.expr (LibcLoop.inv xs) (matchByte xs)).activation
    Traversal.search.params

def WriterHolds (op : MemoryWriter) (p : Plan w ref start n) (run : MemoryWriter.Call) :=
  Holds (MemoryWriter.spec op p) (Iteration.writes written) run op.work op.cells

structure Published (P : Providers) : Prop where
  search : ∀ {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n},
    ValidContents h w → Slice w ref start xs →
      Holds (searchSpec xs) (fun _ _ => False) (P.search w ref start xs)
        Traversal.search.work Traversal.search.cells
  move : ∀ {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    (ok : ValidContents h w) (s : Slice w ref start xs) (i : Fin n),
    WriterHolds .move (movePlan ok s i)
      (P.move w ref start (start+(i.val+1)) (remaining i))
  fill : ∀ {h : CHeap scalarTarget} {dn : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {w : Contents} {xs : Bytes n}
    (s : Slice w ref start xs) (i : Fin n) (mid : Contents),
    WriterHolds .fill (clearPlan s i mid)
      (P.fill mid ref (start+remaining i) (i.val+1) 0)

theorem published {sc mc fc}
    (search : Traversal.search.Ready sc)
    (move : MemoryWriter.move.Ready mc) (fill : MemoryWriter.fill.Ready fc) :
    Published providers := by
  constructor
  · intro h dn start n ref w xs _ s
    change Holds _ _ (LiveSearch.runs w ref start xs) _ _
    rw [LiveSearch.runs_eq s]
    exact ((LibcLoop.checked ref xs s.1 (search n)).activation Traversal.search.params).toHolds
  · intro h dn start n ref w xs ok s i
    exact (MemoryWriter.move_correct move (movePlan ok s i).fits ok (suffix_slice s i)).toHolds
  · intro h dn start n ref w xs s i mid
    exact (MemoryWriter.fill_correct (dst := ref) (w := mid) (c := 0)
      fill (clearPlan s i mid).fits (by decide)).toHolds

variable {P : Providers}

theorem WriterHolds.iff {op : MemoryWriter} {p : Plan w ref start n}
    {run : MemoryWriter.Call} (proof : WriterHolds op p run) (ok : ValidContents h w)
    {ret : Nat × Nat} {log : List Event} :
    run ⟨(),w,ret,y,log⟩ ↔
      ret = (ref.id,start) ∧ y = p.final ∧ log = List.ofFn p.event := by
  constructor
  · intro actual
    have post := proof.ensures _ actual
    exact ⟨post.1,post.2.1,proof.history _ actual⟩
  · rintro ⟨rfl,eq,rfl⟩
    subst y
    obtain ⟨⟨⟨⟩,z,r,a,b⟩,actual,_,init⟩ := proof.covers () w ⟨rfl,ok⟩
    change z = w at init
    subst z
    have r' : r = (ref.id,start) := (proof.ensures _ actual).1
    have a' : a = p.final := (proof.ensures _ actual).2.1
    have b' : b = List.ofFn p.event := proof.history _ actual
    subst r a b
    exact actual

theorem Published.search_iff (pub : Published P)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    {r : Option (Fin n × Unit)} {next : Int} {tr : List Nat} :
    P.search w ref start xs ⟨(),c,r,next,tr⟩ ↔
      r = scan (matchByte xs c) 0 ∧ next = c ∧ tr = List.range (stop (scan (matchByte xs c) 0)) := by
  have proof := pub.search ok s
  have exactRun : ∀ r y log, P.search w ref start xs ⟨(),c,r,y,log⟩ →
      r = scan (matchByte xs c) 0 ∧ y = c ∧ log = List.range (stop (scan (matchByte xs c) 0)) := by
    intro r y log actual
    have eq : r = scan (matchByte xs c) 0 := First.eq_scan (proof.ensures _ actual).1
    exact ⟨eq,(proof.ensures _ actual).2,by rw [← eq]; exact (proof.history _ actual).1⟩
  refine ⟨exactRun _ _ _,?_⟩
  rintro ⟨rfl,eq,rfl⟩
  subst next
  obtain ⟨⟨⟨⟩,z,r,y,tr⟩,actual,_,init⟩ := proof.covers () c ⟨arg,s.length,s.range ok⟩
  change z = c at init
  subst z
  obtain ⟨rfl,eq,rfl⟩ := exactRun _ _ _ actual
  subst y
  exact actual

def locates (w : Contents) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (i j : Fin n) :=
  ∃ log, traversals MoveDirection.inv (MoveDirection.body ref (start+i.val) ref start)
    ⟨(),w,some (j,()),w,log⟩

theorem locates_iff (paid : Admitted ctx n) (s : Slice w ref start xs) (i j : Fin n) :
    locates w ref start i j ↔ j = i := by
  have check := locate_checked paid s i
  have exactResult := (locate_visits ref start i).spec.2.1
  constructor
  · rintro ⟨log,run⟩
    have eq : some (j,()) = some (i,()) := First.unique (check.ensures _ run).1 exactResult
    exact congrArg Prod.fst (Option.some.inj eq)
  · rintro rfl
    obtain ⟨⟨⟨⟩,a,r,b,log⟩,run,_,init⟩ := check.covers () w trivial
    have eq : r = some (j,()) := First.unique (check.ensures _ run).1 exactResult
    have done : b = a := (check.ensures _ run).2
    change a = w at init
    subst b a r
    exact ⟨log,run⟩

open RecordSetup in
def prepared (_ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (j : Fin n) :=
  cut.Evaluates (bindings j) (j.val+1 : Nat) ∧
  Pointer.EvalIn (afterCut j) dn.toNat start suffixPath (start+(j.val+1)) 0 ∧
  keep.Evaluates (afterCut j) (remaining j) ∧
  count.Evaluates (afterMove j) (remaining j) ∧
  Pointer.EvalIn (afterMove j) dn.toNat start clearPath (start+remaining j) 0 ∧
  cursor.Evaluates (afterMove j) (j.val+1 : Nat) ∧ clearValue.Evaluates (afterMove j) 0

open RecordSetup in
theorem prepare (s : Slice w ref start xs) (j : Fin n) : prepared ref start j := by
  have bound : n ≤ 18446744073709551615 := by have := s.bound; omega
  exact ⟨cut_eval bound j,suffix_eval ref s.1 j,keep_eval bound j,
    (move_args bound j _ (Nat.le_refl _)).2.1,clear_eval ref s.1 j,
    (clear_args bound j).1,(clear_args bound j).2.1⟩

/-- The location scan supplies the cut. The two return pointers can
be discarded, while the original root and the saved count stay live. -/
def afterSearch (P : Providers) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (w : Contents) (len : Nat) (y : Contents) (log : List Event) : Option (Fin n) → Prop
  | none => RecordSetup.count.Evaluates (RecordSetup.exhausted n) n ∧
      len = n ∧ y = w ∧ log = []
  | some i => ∃ j mid a b u v, locates w ref start i j ∧ prepared ref start j ∧
      P.move w ref start (start+(j.val+1)) (remaining j) ⟨(),w,u,mid,a⟩ ∧
      P.fill mid ref (start+remaining j) (j.val+1) 0 ⟨(),mid,v,y,b⟩ ∧
      len = remaining j ∧ log = a ++ b

theorem afterSearch_iff (paid : Admitted ctx n) (pub : Published P)
    (ok : ValidContents h w) (s : Slice w ref start xs) {len : Nat} {log : List Event} :
    afterSearch P ref start w len y log (memchr xs c) ↔
      Post w ref start xs c len y ∧ log = trace ref start xs (memchr xs c) := by
  cases found : memchr xs c with
  | none =>
    constructor
    · rintro ⟨_,rfl,rfl,rfl⟩
      exact ⟨miss ok s found,rfl⟩
    · rintro ⟨post,rfl⟩
      exact ⟨RecordSetup.miss_eval (by have := s.bound; omega),
        post.count_eq.trans (by rw [found]; rfl),post.unchanged found,rfl⟩
  | some i =>
    let m := movePlan ok s i
    let f := clearPlan s i m.final
    constructor
    · rintro ⟨j,mid,a,b,u,v,atIndex,_,move,fill,rfl,rfl⟩
      have same := (locates_iff paid s i j).mp atIndex
      subst j
      obtain ⟨_,moved,rfl⟩ := ((pub.move ok s i).iff ok).mp move
      subst mid
      obtain ⟨_,cleared,rfl⟩ := ((pub.fill s i m.final).iff (m.final_valid ok)).mp fill
      exact ⟨hit ok s found (mid := m.final) rfl cleared,events ok s i m.final⟩
    · rintro ⟨post,rfl⟩
      have canonical := hit ok s found (mid := m.final) rfl (after := f.final) rfl
      obtain ⟨same,eq⟩ := post.unique canonical
      rw [same,eq]
      exact ⟨i,m.final,_,_,_,_,(locates_iff paid s i i).mpr rfl,prepare s i,
        ((pub.move ok s i).iff ok).mpr ⟨rfl,rfl,rfl⟩,
        ((pub.fill s i m.final).iff (m.final_valid ok)).mpr ⟨rfl,rfl,rfl⟩,rfl,
        (events ok s i m.final).symm⟩

/-- The same external promise as the direct consumer, with the costs of
its actual calls, local assignments and parameter activation. -/
def spec (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :=
  { ConsumeRecord.spec ref start xs with time := work.val, memory := cells.val }

def runs (P : Providers) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat)
    (xs : Bytes n) : Behavior Int Nat Contents History := fun r =>
  (spec ref start xs).requires r.input r.initial ∧ ∃ found next,
    P.search r.initial ref start xs ⟨(),r.input,found,next,r.history.1⟩ ∧
    afterSearch P ref start r.initial r.result r.final r.history.2 (found.map Prod.fst)

private theorem range_stop (r : Option (Fin n × Unit)) :
    stop r = LibcMemchr.endOfReads (r.map Prod.fst) := by cases r <;> rfl

theorem runs_iff (paid : Admitted ctx n) (pub : Published P) (r : Run Int Nat Contents History) :
    runs P ref start xs r ↔ (spec ref start xs).requires r.input r.initial ∧
      Post r.initial ref start xs r.input r.result r.final ∧ (spec ref start xs).history r := by
  constructor
  · rintro ⟨pre,found,next,run,branch⟩
    obtain ⟨rfl,_,tr⟩ := (pub.search_iff pre.1 pre.2.1 pre.2.2).mp run
    obtain ⟨post,log⟩ := (afterSearch_iff (c := r.input) paid pub pre.1 pre.2.1).mp branch
    rw [range_stop] at tr
    exact ⟨pre,post,Prod.ext tr log⟩
  · rintro ⟨pre,post,hist⟩
    have eq : r.history = (List.range (LibcMemchr.endOfReads (memchr xs r.input)),
        trace ref start xs (memchr xs r.input)) := hist
    refine ⟨pre,_,_,(pub.search_iff pre.1 pre.2.1 pre.2.2).mpr ⟨rfl,rfl,?_⟩,?_⟩
    · rw [eq,range_stop]; rfl
    · exact (afterSearch_iff (c := r.input) paid pub pre.1 pre.2.1).mpr
        ⟨post,congrArg Prod.snd eq⟩

theorem of_post (paid : Admitted ctx n) (pub : Published P)
    (ok : ValidContents h w) (s : Slice w ref start xs) (arg : InRange .s32 c)
    {len : Nat} (post : Post w ref start xs c len y) :
    runs P ref start xs ⟨c,w,len,y,(List.range (LibcMemchr.endOfReads (memchr xs c)),
      trace ref start xs (memchr xs c))⟩ :=
  (runs_iff paid pub _).mpr ⟨⟨ok,s,arg⟩,post,rfl⟩

theorem substitution {Q : Providers} (paid : Admitted ctx n)
    (a : Published P) (b : Published Q) (ref : CDynamicMemoryBlock h ⟨byte,dn⟩)
    (start : Nat) (xs : Bytes n) : runs P ref start xs = runs Q ref start xs := by
  funext r
  exact propext ((runs_iff paid a r).trans (runs_iff paid b r).symm)

theorem holds (paid : Admitted ctx n) (pub : Published P)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) :
    Holds (spec ref start xs) writes (runs P ref start xs) work cells := by
  refine ⟨?_,fun _ run => run.1,fun _ run => ((runs_iff paid pub _).mp run).2.1,?_,
    fun _ run => ((runs_iff paid pub _).mp run).2.2,fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,
    fun _ member => False.elim (List.not_mem_nil member)⟩
  · intro c w pre
    have ok : ValidContents h w := pre.1
    have s := pre.2.1
    cases found : memchr xs c with
    | none => exact ⟨_,of_post paid pub ok s pre.2.2 (miss ok s found),rfl,rfl⟩
    | some i =>
      let mid := (movePlan ok s i).final
      have post := hit ok s found (mid := mid) rfl (after := (clearPlan s i mid).final) rfl
      exact ⟨_,of_post paid pub ok s pre.2.2 post,rfl,rfl⟩
  · rintro r run loc ⟨e,member,rfl⟩
    have hist : r.history.2 = trace ref start xs (memchr xs r.input) :=
      congrArg Prod.snd ((runs_iff paid pub _).mp run).2.2
    rw [hist] at member
    cases found : memchr xs r.input <;> rw [found] at member
    · simp [trace] at member
    · simp only [trace,List.mem_ofFn] at member
      obtain ⟨j,rfl⟩ := member
      exact ⟨rfl,Nat.le_add_right _ _,Nat.add_lt_add_left j.isLt _⟩

/-- The caller may have an extension whose price depends on the cut.
At a given needle all runs have the same first hit, so the charge
for that hit covers every admitted heap. -/
theorem checkedAt (paid : Admitted ctx n) (pub : Published P)
    (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (xs : Bytes n) (c : Int) :
    CContext.Satisfies ctx
      { spec ref start xs with
        requires := fun d y => d = c ∧ (spec ref start xs).requires d y }
      writes (fun r => r.input = c ∧ runs P ref start xs r)
      work cells (activation (memchr xs c)) := by
  have proof := holds paid pub ref start xs
  refine ⟨⟨?_,fun _ a => ⟨a.1,proof.allowed _ a.2⟩,fun _ a => proof.ensures _ a.2,
    fun _ a => proof.modifies _ a.2,fun _ a => proof.history _ a.2,proof.bounds,
    fun _ member => False.elim (List.not_mem_nil member)⟩,
    paid.accepted.2,(paid.additional _).2⟩
  rintro d y ⟨rfl,pre⟩
  obtain ⟨r,run,same,init⟩ := proof.covers d y pre
  exact ⟨r,⟨same,run⟩,same,init⟩

end LeanC.RecordClient
