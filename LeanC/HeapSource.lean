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

section
variable {h' : CHeap scalarTarget} {prev : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}

def forget (contents : Contents) (g : Nat) : Contents :=
  fun i j => if i = g then none else contents i j

/-- A new generation inherits known values only for a matching
representation and complete elements in the common extent. Unknown
elements stay unknown even if an earlier heap used the same index. -/
def resizedContents (contents : Contents) (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (d : ScalarDecl) (count : Int) : Contents := fun g j =>
  if g = h.nextId then
    if prev.kind = d.kind ∧ j < old.toNat ∧ j < count.toNat then contents original.id j else none
  else contents g j

theorem read_resized (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref) {x z : Int} :
    read? (resizedContents contents original d count) ref x = some z ↔
      prev.kind = d.kind ∧ x < count ∧ read? contents original x = some z := by
  have idx := (outcome.fresh_generation grant).1
  rw [read_some,read_some]
  simp only [resizedContents,idx,ite_true]
  constructor
  · rintro ⟨j,rfl,known⟩
    split at known
    · rename_i eq
      exact ⟨eq.1,by omega,⟨j.val,eq.2.1⟩,rfl,known⟩
    · contradiction
  · rintro ⟨kind,inside,i,rfl,known⟩
    have fits : i.val < count.toNat := by omega
    exact ⟨⟨i.val,fits⟩,rfl,by rw [ite_eq_left ⟨kind,i.isLt,fits⟩]; exact known⟩

end

end Heap

/-- Scalar parameter bytes in the source layout. Count unused declarations
as well. The Clight allocation proof uses this same fold. -/
def Parameters.frameSize {K : Type} (decl : K → ScalarDecl) (ks : List K) :=
  ks.foldr (fun k n => Heap.stride (decl k) + n) 0

end LeanC.Native
