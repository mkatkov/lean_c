import LeanC.Allocation
import LeanC.Clight.Objects

/-!
Scalar heap layouts, contents and reads use only the original LeanC
declarations. Keep the existing public names when separating the proof.
-/
namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel
open LeanC.Clight.ScalarModel LeanC.Clight.FloatModel
namespace Aggregate

def scalarRange : ScalarKind → Int → Prop
  | .scalarInt k, z => InRange k z
  | .scalarFloat f, z => InRange (floatBitsKind f) z

end Aggregate
namespace Heap
open Aggregate

def stride (d : ScalarDecl) := (scalarObjectBytes d.kind).toNat

theorem stride_pos (d : ScalarDecl) : 0 < stride d := by
  cases d with
  | integer k => cases k with
    | character => decide
    | fixed k => cases k <;> decide
  | floating f => cases f <;> decide

def scalarLayout (d : ScalarDecl) : CObjectLayout :=
  ⟨stride d, stride d, stride_pos d, stride_pos d, Nat.dvd_refl _⟩

def scalarTarget : CAllocationTarget ScalarDecl :=
  ⟨fun d => some (scalarLayout d), 18446744073709551615⟩

def offset (d : ScalarDecl) (j : Nat) := j * stride d

/-- Partial source contents indexed by allocation generation and element.
An absent entry makes no claim about the corresponding bytes. -/
abbrev Contents := Nat → Nat → Option Int

variable {h : CHeap scalarTarget} {d : ScalarDecl} {n z x : Int}
    {ref : CDynamicMemoryBlock h ⟨d,n⟩} {contents : Contents}

def read? (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩) (x : Int) :=
  (ref.atIndex? x).bind fun j => contents ref.id j.val

theorem read_some : read? contents ref x = some z ↔
    ∃ j : Fin n.toNat, x = (j.val : Int) ∧ contents ref.id j.val = some z := by
  rw [read?, CDynamicMemoryBlock.atIndex?, Option.bind_eq_some_iff]
  simp only [boundedIndex?_some]

def write (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) (z : Int) :
    Contents := fun g j => if g = ref.id ∧ j = i.val then some z else contents g j

theorem read_write (contents : Contents) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (z : Int) : read? (write contents ref i z) ref i.val = some z :=
  read_some.mpr ⟨i, rfl, ite_eq_left ⟨rfl,rfl⟩⟩

/-- A partial memory description promises only known values of live,
in-bounds elements. Retired generations impose no value requirements. -/
def ValidContents (h : CHeap scalarTarget) (contents : Contents) : Prop :=
  ∀ {d : ScalarDecl} {n : Int} (ref : CDynamicMemoryBlock h ⟨d,n⟩) (i : Fin n.toNat) {z},
    contents ref.id i.val = some z → scalarRange d.kind z

theorem ValidContents.empty (h : CHeap scalarTarget) : ValidContents h (fun _ _ => none) :=
  by intro _ _ _ _ _ bad; contradiction

theorem ValidContents.write (ok : ValidContents h contents) (r : CDynamicMemoryBlock h ⟨d,n⟩)
    (i : Fin n.toNat) (range : scalarRange d.kind z) :
    ValidContents h (Heap.write contents r i z) := by
  intro other count q j value known
  unfold Heap.write at known
  split at known
  · rename_i same
    have live := q.live
    rw [same.1,r.live] at live
    cases live
    cases known
    exact range
  · exact ok q j known

/-- A source pointer in the named input slot denotes an element of an
existing live generation. The count, index and contents can all vary. -/
structure Input (d : ScalarDecl) where
  heap : CHeap scalarTarget
  count : Int
  ref : CDynamicMemoryBlock heap ⟨d,count⟩
  contents : Contents
  index : Int
  value : Int
  read : read? contents ref index = some value
  range : scalarRange d.kind value

end Heap
end LeanC.Native
