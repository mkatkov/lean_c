import LeanC.Contract.RecordClient

namespace LeanC.RecordClient
open LeanC.BoundedScan
open LeanC.LibcBuffer (byte)
open LeanC.Native.Heap

variable {h : CHeap scalarTarget} {dn : Int} {n : Nat}

/-- A non-null result names exactly one live byte of the input.
Locate it using only the equality of live addresses. -/
theorem locate_visits (ref : CDynamicMemoryBlock h ⟨byte,dn⟩) (start : Nat) (i : Fin n) :
    Visits (MoveDirection.probe ref (start+i.val) ref start) 0
      (some (i,())) (List.range (i.val+1)) := by
  let p := MoveDirection.probe (n := n) ref (start+i.val) ref start
  have path := complete p
  have first := path.spec.2.1
  cases eq : BoundedScan.scan p 0 with
  | none =>
    rw [eq] at first
    have := first i (Nat.zero_le _)
    simp [p,MoveDirection.probe] at this
  | some pair =>
    rcases pair with ⟨j,⟨⟩⟩
    rw [eq] at first path
    have same := first.2.1
    simp [p,MoveDirection.probe] at same
    have : i = j := Fin.ext same
    subst j
    exact path

open MoveDirection
theorem locate_checked {ref : CDynamicMemoryBlock h ⟨byte,dn⟩} {ctx : Local}
    {w : Contents} {start : Nat} {xs : LibcScan.Bytes n}
    (paid : Admitted ctx n) (s : LibcDifference.Slice w ref start xs) (i : Fin n) :
    CContext.Satisfies ({ctx with} : ScopedDraft ByteOffset.scope)
      (traversalSpec expr inv (fun _ => probe (n := n) ref (start+i.val) ref start))
      (fun _ _ => False) (traversals inv (body ref (start+i.val) ref start))
      (scanWork expr) (scanCells expr) (BoundedScan.charges expr n) :=
  searchAt (fun _ => by have := s.1; omega) s.1 (paid.locate (Nat.zero_lt_of_lt i.isLt))

end LeanC.RecordClient
