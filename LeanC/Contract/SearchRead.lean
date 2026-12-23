import LeanC.Contract.SearchResult
import LeanC.Contract.GuardedRead

/-! The saved pointer is the output of one search. The two history
components record the callee's relative visits and the consumer's
absolute byte offsets in the same live allocation. -/
namespace LeanC.Contracts.GuardedRead

open BoundedScan Clight Clight.IntegerModel Native.Heap LibcScan Counted

variable {slots : List Type} {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {p : CVarRef (ScopedDraft slots) Traversal.VoidPtr}

/-- Interpretation of the saved slot in the guarded expression. Null
selects the literal without a memory premise. A present offset selects
the cast, load and value-preserving U8 promotion. -/
inductive Eval (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (p : CVarRef (ScopedDraft slots) Traversal.VoidPtr) :
    CExpr (ScopedDraft slots) CInt32Type → Option Nat → Int → List Nat → Prop where
  | null : Eval w ref p (expr p) none 0 []
  | load {i : Nat} {x : Int} (read : read? w ref i = some x) (range : InRange .u8 x) :
      Eval w ref p (expr p) (some i) x [i]

theorem null_iff {x reads} : Eval w ref p (expr p) none x reads ↔ x = 0 ∧ reads = [] := by
  constructor
  · intro ev; cases ev; exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩; exact .null

theorem load_iff {i : Nat} {x reads} (ok : ValidContents h w) :
    Eval w ref p (expr p) (some i) x reads ↔ read? w ref i = some x ∧ reads = [i] := by
  constructor
  · intro ev; cases ev with | load r => exact ⟨r,rfl⟩
  · rintro ⟨read,rfl⟩
    obtain ⟨j,_,known⟩ := read_some.mp read
    exact .load read (ok ref j known)

variable {n start : Nat} {xs : Bytes n} {needle : Int}

def address (start : Nat) (answer : Option (Fin n)) := answer.map fun i => start + i.val

def value (xs : Bytes n) (needle : Int) : Int :=
  if memchr xs needle = none then 0 else convertInt .u8 needle

/-- Exact observations of the continuation. A matching zero byte and
a miss both return zero, but only one of them reads the saved pointer. -/
theorem eval_iff (ok : ValidContents h w) (a : LibcDifference.Slice w ref start xs)
    {answer : Option (Fin n)} (returned : answer = memchr xs needle) {x reads} :
    Eval w ref p (expr p) (address start answer) x reads ↔
      x = value xs needle ∧ reads = (address start (memchr xs needle)).toList := by
  subst answer
  unfold value
  cases hit : memchr xs needle with
  | none => exact null_iff
  | some i =>
    rw [show address start (some i) = some (start+i.val) from rfl,load_iff ok,(a.read_hit hit).2]
    simp [eq_comm]

variable {scope : List Type} {call : CExpr (ScopedDraft scope) Traversal.VoidPtr}

/-- Feed the actual answer of the chosen run to the consumer. The
reference function occurs only in the specification. -/
def runs (w : Contents) (ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩)
    (start : Nat) (xs : Bytes n) (needle : Int) (p : CVarRef (ScopedDraft slots) Traversal.VoidPtr) :
    Behavior Unit Int Int (List Nat × List Nat) := fun r =>
  r.initial = needle ∧ ∃ result,
    traversals (LibcLoop.inv xs) (LibcLoop.body ref xs start)
      ⟨(),r.initial,result,r.final,r.history.1⟩ ∧
    Eval w ref p (expr p) (address start (result.map Prod.fst)) r.result r.history.2

def spec (start : Nat) (xs : Bytes n) (needle : Int)
    (call : CExpr (ScopedDraft scope) Traversal.VoidPtr)
    (p : CVarRef (ScopedDraft slots) Traversal.VoidPtr) :
    Contract Unit Int Int Empty (List Nat × List Nat) where
  requires _ c := c = needle
  ensures _ c z t := z = value xs c ∧ t = c
  modifies _ _ _ := False
  history r := r.history.1.length ≤ n ∧
    r.history.2 = (address start (memchr xs r.initial)).toList
  time := (work call p).val
  memory := (cells call p).val

variable {ok : ValidContents h w} {a : LibcDifference.Slice w ref start xs}
    {prog : CProgram.{u}} {site : CallSite} {ctx : ScopedDraft scope}
    {required : Contract Unit (Option (Fin n × Unit)) Int Empty (List Nat)}
    {frame : Arguments.Frame} {t m : Nat} {R : Type} [CResourceType R] [CResource R]
    {model : SourceCharges R} {law : SourceLaw R} {limit : R}

/-- The continuation needs only the first hit, preservation of the
needle and a visit cap. All three follow from the client's import. -/
theorem search
    (use : VerifiedInvocation prog site (Source.search ok a) required frame needle ctx
      call t m model law limit)
    (post : ∀ r s, required.ensures () needle r s → First (matchByte xs needle) 0 r ∧ s = needle)
    (visits : ∀ r, required.history r → r.history.length ≤ n)
    {time space : Nat} {cap : R}
    (paid : Paid (SizedCall.budget ctx site Traversal.search.price n time space model law cap) call p) :
    CContext.Satisfies (SizedCall.budget ctx site Traversal.search.price n time space model law cap)
      (spec start xs needle call p) (fun _ _ => False) (runs w ref start xs needle p)
      (work call p) (cells call p) (charges call p) := by
  have first := fun r s e => (post r s e).1
  have holds := use.published.holds
  refine ⟨⟨?_,fun _ run => run.1,?_,fun _ _ _ h => h.elim,?_,
    fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩,by intro _ h; cases h⟩,paid.accepted,paid.additional⟩
  · rintro ⟨⟩ c same
    change c = needle at same
    subst c
    obtain ⟨result,state,trace,run,returned,_⟩ := use.searchResult first
    exact ⟨⟨(),needle,_,state,trace,_⟩,⟨rfl,result,run,
      (eval_iff ok a returned).mpr ⟨rfl,rfl⟩⟩,rfl,rfl⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨same,r,run,ev⟩
    change c = needle at same
    subst c
    have eq := (use.searchResult_of_run first run).1
    exact ⟨((eval_iff ok a eq).mp ev).1,(post _ _ (holds.ensures _ run)).2⟩
  · rintro ⟨_,c,z,s,tr⟩ ⟨same,r,run,ev⟩
    change c = needle at same
    subst c
    have eq := (use.searchResult_of_run first run).1
    exact ⟨visits _ (holds.history _ run),((eval_iff ok a eq).mp ev).2⟩

end LeanC.Contracts.GuardedRead
