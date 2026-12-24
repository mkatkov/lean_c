import LeanC.Traversal
import LeanC.Contract.GuardedRead

/-! A first-hit postcondition determines the returned index even if
the caller places no conditions on the visit history. At a hit the
original slice justifies a read in that allocation generation. -/
namespace LeanC
open BoundedScan Clight Clight.IntegerModel Native Native.Heap LibcScan

variable {n : Nat}

theorem BoundedScan.First.unique {A : Type} {p : Fin n → Option A} {start : Nat}
    {x y : Option (Fin n × A)} (a : First p start x) (b : First p start y) : x = y := by
  rcases x with _ | ⟨i,u⟩ <;> rcases y with _ | ⟨j,v⟩
  · rfl
  · exact absurd ((a j b.1).symm.trans b.2.1) (by simp)
  · exact absurd ((b i a.1).symm.trans a.2.1) (by simp)
  · rcases Nat.lt_trichotomy i.val j.val with lt|eq|gt
    · exact absurd ((b.2.2 i a.1 lt).symm.trans a.2.1) (by simp)
    · obtain rfl := Fin.ext eq
      rw [Option.some.inj (a.2.1.symm.trans b.2.1)]
    · exact absurd ((a.2.2 j b.1 gt).symm.trans b.2.1) (by simp)

theorem BoundedScan.First.eq_scan {A : Type} {p : Fin n → Option A}
    {result : Option (Fin n × A)} (first : First p 0 result) :
    result = scan p 0 :=
  first.unique (complete p).spec.2.1

variable {h : CHeap scalarTarget} {w : Contents} {count needle : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}
    {start : Nat} {xs : Bytes n}

/-- A hit selects a strictly in-bounds, initialized byte on the original
live block. The needle is compared after conversion to unsigned char. -/
theorem LibcDifference.Slice.read_hit (a : LibcDifference.Slice w ref start xs)
    {i : Fin n} (hit : memchr xs needle = some i) :
    start + i.val < count.toNat ∧
    read? w ref (start + i.val : Nat) = some (convertInt .u8 needle) := by
  have atHit := located xs needle
  rw [hit] at atHit
  have inside := Nat.lt_of_lt_of_le (Nat.add_lt_add_left i.isLt start) a.1
  exact ⟨inside,read_some.mpr ⟨⟨_,inside⟩,rfl,(a.2 i).trans (congrArg some atHit.1)⟩⟩

end LeanC

/-! The saved pointer is the output of one search. The two history
components record the callee's relative visits and the consumer's
absolute byte offsets in the same live allocation. -/
namespace LeanC.Contracts.GuardedRead

open BoundedScan Clight Clight.IntegerModel Native.Heap LibcScan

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

end LeanC.Contracts.GuardedRead
