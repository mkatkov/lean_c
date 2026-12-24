import Tests.TestLocalBinding
import Tests.TestSearchSource

/-! The same fresh binding now receives an allocation-relative address.
The search activation is nested inside three parameters and one local. -/
namespace Tests.LocalSearch
open LeanC LeanC.Contracts LeanC.LibcScan LeanC.Native.Heap
open LeanC.LocalBinding Tests.SearchBudget Tests.LibcRegister Tests.CountedSubstitution

abbrev globals := (programFuncs declarations).map CFunc.signature
abbrev slots := Scope globals Traversal.search.formals
abbrev Ref := CVarRef (ScopedDraft (slots ++ [Traversal.VoidPtr])) Traversal.VoidPtr
abbrev Consumer := Ref → CExpr (ScopedDraft (slots ++ [Traversal.VoidPtr])) CInt32Type

def body (use : Consumer) := bind globals Traversal.search.params searchCall use
def isNull : Consumer := fun ref => .unop CNotOp.not (.var ref)
abbrev read := body GuardedRead.expr
abbrev test := body isNull

theorem same_binding : read.first = test.first ∧ read.calls = [searchSite] ∧
    test.calls = [searchSite] ∧ fresh slots Traversal.VoidPtr = slot :=
  ⟨rfl,rfl,rfl,rfl⟩

theorem costs (n : Nat) :
    read.work.val n = 16 + 10*n ∧ read.cells.val n = 8 ∧
    (read.charges (prices n)).val = n+2 ∧
    test.work.val n = 11 + 10*n ∧ test.cells.val n = 8 ∧
    (test.charges (prices n)).val = n+1 := by
  change (GuardedRead.work searchCall slot).val n + 1 = _ ∧
    (GuardedRead.cells searchCall slot).val n + 1 + 3 = _ ∧
    (GuardedRead.charges searchCall slot (prices n)).val + 0 = _ ∧
    (searchCall.resource CExpr.work).val n + 2 + 1 = _ ∧
    max ((searchCall.resource CExpr.scratch).val n) 0 + 1 + 3 = _ ∧
    (LibcPrice.cost compareLib n LibcLimits.loads).val + 0 + 0 = _
  rw [(standard n).1,(standard n).2,prices,additional,(searchCall.standard n).1,
    (searchCall.standard n).2,LibcPrice.time_eq,LibcPrice.space_eq,LibcPrice.cost_value]
  omega

variable {n time space cap : Nat}

theorem read_paid :
    read.Paid (ctx n time space cap) ↔ 16+10*n ≤ time ∧ 8 ≤ space ∧ n+2 ≤ cap := by
  obtain ⟨tw,mc,ch,_⟩ := costs n
  constructor
  · intro pay
    obtain ⟨limits,extra⟩ := read.accepted pay
    rw [← tw,← mc,← ch]
    exact ⟨limits.2.1,limits.2.2,extra.2⟩
  rintro ⟨t,m,c⟩
  apply read.paidAt (sizes := fun i => i = n) (t := time) (m := space)
  · funext w s
    change (True ∧ w.val n ≤ time ∧ s.val n ≤ space) = _
    simp [Body.limitsAt]
  · rintro _ rfl
    exact ⟨Nat.le_trans (Nat.le_of_eq tw) t,Nat.le_trans (Nat.le_of_eq mc) m⟩
  · have h := (paid_iff n time space cap).mpr ⟨by omega,by omega,c⟩
    exact ⟨h.first.additional,trivial,show (LibcPrice.cost compareLib n LibcLimits.loads).val + 0 ≤ cap by
      rw [LibcPrice.cost_value]; omega⟩
  · exact ⟨⟨trivial,show 1 ≤ cap by omega⟩,trivial,show 1+0 ≤ cap by omega⟩
  · exact ⟨⟨trivial,Nat.le_trans (Nat.le_of_eq (additional n)) c⟩,trivial,
      Nat.le_trans (Nat.le_of_eq ch) c⟩

theorem test_paid : test.Paid (ctx n (11+10*n) 8 (n+1)) := by
  obtain ⟨_,_,_,tw,mc,ch⟩ := costs n
  apply test.paidAt (sizes := fun i => i = n) (t := 11+10*n) (m := 8)
  · funext w s
    change (True ∧ w.val n ≤ 11+10*n ∧ s.val n ≤ 8) = _
    simp [Body.limitsAt]
  · rintro _ rfl
    exact ⟨Nat.le_of_eq tw,Nat.le_of_eq mc⟩
  · have paid : (LibcPrice.cost compareLib n LibcLimits.loads).val ≤ n+1 :=
      Nat.le_of_eq (LibcPrice.cost_value ..)
    exact ⟨⟨trivial,paid⟩,trivial,paid⟩
  · exact ⟨⟨trivial,Nat.zero_le _⟩,trivial,Nat.zero_le _⟩
  · exact ⟨⟨trivial,Nat.le_of_eq ch⟩,trivial,Nat.le_of_eq ch⟩

theorem short (n : Nat) : ¬ read.Paid (ctx n (16+10*n) 7 (n+2)) ∧
    ¬ read.Paid (ctx n (15+10*n) 8 (n+2)) ∧ ¬ read.Paid (ctx n (16+10*n) 8 (n+1)) := by
  simp only [read_paid]
  omega

variable {h : CHeap scalarTarget} {w : Contents} {count needle : Int} {start : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩} {xs : Bytes n}
    {frame : Arguments.Frame} {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}

structure Checked (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    (frame : Arguments.Frame) (needle : Int) (time space cap : Nat) : Prop where
  invocation : SearchUse ok a frame needle
  paid : read.Paid (ctx n time space cap)

theorem Checked.block (c : Checked ok a frame needle time space cap) :
    SearchCaller.Checked ok a frame needle time space cap := by
  obtain ⟨t,m,r⟩ := read_paid.mp c.paid
  exact ⟨c.invocation,(paid_iff ..).mpr ⟨by omega,by omega,r⟩⟩

theorem Checked.source (c : Checked ok a frame needle time space cap) :
    CContext.Satisfies (ctx n time space cap)
      (((GuardedRead.spec start xs needle searchCall slot).keeping 1).activation Traversal.search.params)
      (fun _ _ => False) (GuardedRead.runs w ref start xs needle slot)
      read.work read.cells read.charges := by
  have result := c.block.source
  exact CContext.Satisfies.activation Traversal.search.params
    (CContext.Satisfies.keeping (slots := 1)
      ⟨result.toHolds,c.paid.accepted,c.paid.additional⟩)

theorem stale {count : Int} {ref : CDynamicMemoryBlock ArgumentBinding.replaced ⟨LibcBuffer.byte,count⟩}
    {w : Contents} (ok : ValidContents ArgumentBinding.replaced w) {start : Nat} {xs : Bytes 2}
    (a : LibcDifference.Slice w ref start xs) :
    ¬ Checked ok a (ArgumentBinding.frame 0 2) 7 time space cap :=
  fun c => ArgumentBinding.stale_rejected ok a c.invocation

/-- Read the saved offset in the same live generation. An absent byte
fails the evaluator. A null result performs no read. -/
def consume (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩) :
    Option Nat → Option (Int × List Nat)
  | none => some (0,[])
  | some i => (read? w ref i).map (fun x => (x,[i]))

theorem consume_iff (ok : ValidContents h w) {loc z reads} :
    consume w ref loc = some (z,reads) ↔ GuardedRead.Eval w ref slot read.second loc z reads := by
  change _ ↔ GuardedRead.Eval w ref slot (GuardedRead.expr slot) loc z reads
  cases loc with
  | none => rw [GuardedRead.null_iff]; simp [consume,eq_comm]
  | some i =>
    rw [GuardedRead.load_iff ok]
    cases eq : read? w ref i <;> simp [consume,eq,eq_comm]

def eval (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (needle : Int) :=
  consume w ref (GuardedRead.address start (memchr xs needle))

theorem Checked.eval_iff (c : Checked ok a frame needle time space cap) {z reads} :
    eval w ref start xs needle = some (z,reads) ↔
      ∃ visits, GuardedRead.runs w ref start xs needle slot ⟨(),needle,z,needle,visits,reads⟩ := by
  unfold eval
  rw [consume_iff ok,show read.second = GuardedRead.expr slot from rfl,
    GuardedRead.eval_iff ok a (needle := needle) rfl]
  constructor
  · rintro ⟨rfl,rfl⟩
    obtain ⟨v,_,run⟩ := c.block.observation
    exact ⟨v,run⟩
  · rintro ⟨v,run⟩
    exact ⟨(c.source.ensures _ run).1,(c.source.history _ run).2⟩

theorem Checked.ofBlock (c : SearchCaller.Checked ok a frame needle time space cap) :
    Checked ok a frame needle (time+1) (space+4) cap := by
  obtain ⟨t,m,r⟩ := (paid_iff ..).mp c.paid
  exact ⟨c.invocation,read_paid.mpr ⟨by omega,by omega,r⟩⟩

open ArgumentBinding

theorem distinguish :
    eval SearchCaller.withZero original 1 (n := 1) (fun _ => 0) 256 = some (0,[1]) ∧
    eval data original 3 (n := 0) Fin.elim0 7 = some (0,[]) :=
  ⟨(Checked.ofBlock SearchCaller.zero_admitted).eval_iff.mpr SearchCaller.zero_hit.1,
    (Checked.ofBlock SearchCaller.empty_miss).eval_iff.mpr ⟨[],SearchCaller.empty_skips⟩⟩


open LeanC.Clight.IntegerModel LeanC.BoundedScan

/-- The alternative continuation only tests the saved result. It has no
consumer load history, even on a hit. -/
def nullEval (xs : Bytes n) (needle : Int) := truthInt (memchr xs needle).isNone

def nullRuns (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (needle : Int) : Behavior Unit Int Int (List Nat) :=
  fun r => r.initial = needle ∧ ∃ answer,
    traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),r.initial,answer,r.final,r.history⟩ ∧ r.result = truthInt answer.isNone

def nullSpec (xs : Bytes n) (needle : Int) : Contract Unit Int Int Empty (List Nat) where
  requires _ s := s = needle
  ensures _ s z t := z = nullEval xs s ∧ t = s
  modifies _ _ _ := False
  history r := r.history.length ≤ n
  time := test.work.val
  memory := test.cells.val

theorem nullSource (u : SearchUse ok a frame needle) :
    CContext.Satisfies (ctx n (11+10*n) 8 (n+1)) (nullSpec xs needle) (fun _ _ => False)
      (nullRuns ref start xs needle) test.work test.cells test.charges := by
  have checked := u.published.holds
  obtain ⟨paid,extra⟩ := test.accepted (test_paid (n := n))
  refine ⟨⟨?_,fun _ r => r.1,?_,fun _ _ _ h => h.elim,?_,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by simp [nullSpec]⟩,paid,extra⟩
  · rintro ⟨⟩ s initial
    change s = needle at initial
    subst s
    obtain ⟨r,t,v,run,_⟩ := u.searchResult (fun _ _ h => h.1)
    exact ⟨⟨(),needle,_,t,v⟩,⟨rfl,r,run,rfl⟩,rfl,rfl⟩
  · rintro ⟨_,s,z,t,v⟩ ⟨eq,r,run,answer⟩
    change s = needle at eq
    subst s
    have resolved := (u.searchResult_of_run (fun _ _ h => h.1) run).1
    refine ⟨?_,(checked.ensures _ run).2⟩
    change z = truthInt r.isNone at answer
    change z = nullEval xs needle
    rw [answer,nullEval,← resolved]
    cases r <;> rfl
  · rintro ⟨_,s,z,t,v⟩ ⟨eq,r,run,_⟩
    exact checked.history _ run

end Tests.LocalSearch
