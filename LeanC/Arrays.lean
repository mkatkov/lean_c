import LeanC.Allocation
import LeanC.Types
import LeanC.TypeClasses
import LeanC.Values

/-!
Static blocks have an extent fixed by their type. A raw pointer carries no
liveness evidence. Dynamic and fixed-count heap allocations both use
`CHeap.allocate` and a state-indexed `CDynamicMemoryBlock` from
`LeanC.Allocation`. A computed signed index is checked by `atIndex?`.
-/

namespace LeanC
universe u

/-- A static index descriptor with its known numeric value. -/
class CIndex (α : Type u) where
  isIndex : Prop
  value : Nat

/-- CArray defines a set of propositions to ensure arrays is well behaving -/
class CArray (α:Type u) where
  /-- when accessing, reallocating and freeing array we need to be sure it is allocated.
    when allocating array we need to be sure it is not yet allocated, otherwise we get a memory leak.
  -/
  isAllocated : Prop
  /-- for free and reallocation operation we need to be sure the array is still allocated
    and it was dynamically allocated -/
  isDynamicallyAllocated : Prop
  /-- for accessing elements of an array we need to be sure the array is allocated and
    the indexed element is within allocated region. -/
  within_bounds (β  : Type ) [CIndex β ] : Prop

instance {α : Type u}  [IsPointedCType α] : CArray (CPointerType α ) where
  isAllocated := False
  isDynamicallyAllocated := False
  within_bounds (β  : Type ) [CIndex β] := False


/-- an implementation of constant index as a natural number -/
inductive CConstIndex (n:Nat) : Type (u+1) where
| mk
instance {n:Nat} : CIndex (CConstIndex n) where
  isIndex := True
  value := n

/-- Fixed index descriptor retained for code using statically known counts. -/
inductive CFixedIndex (n : Nat) : Type (u+1) where
  | mk
instance {n : Nat} : CIndex (CFixedIndex n) where
  isIndex := True
  value := n

/-- Fixed array shape with a statically known extent. A global literal
is initialized with the program. An array field has the lifetime of
its enclosing object. Bounds alone do not establish a live Clight load. -/
inductive CGlobalStaticMemoryBlock (α : Type u) [IsPointedCType α] (n:Nat) where
| mk
instance (α : Type u) [IsPointedCType α] (n:Nat) :
  IsCType (CGlobalStaticMemoryBlock α n) where
  isCType := True
instance {α : Type u}  [IsPointedCType α] {n:Nat} : CArray (CGlobalStaticMemoryBlock α n) where
  isAllocated := True
  isDynamicallyAllocated := False
  within_bounds (β  : Type ) [CIndex β] := CIndex.value β < n

/-- Alternate static array descriptor for scopes using a type-level index. -/
inductive CArrayType (α : Type u) [IsPointedCType α] : Type (u+1) → Type (u+1) where
  | global_static (n : Nat) : CArrayType α (CConstIndex n)

instance {α : Type u} [IsPointedCType α] {n:Type (u+1)} : IsCType (CArrayType α n) where
  isCType := True

instance {α:Type u} [IsPointedCType α] {n:Type (u+1)}: CoeOut (CArrayType α n) (CPointerType α) where
  coe := fun _ => CPointerType.mk

instance {α : Type u} [IsPointedCType α] {i:Nat} : CArray (CArrayType α (CConstIndex i)) where
  isAllocated := True
  isDynamicallyAllocated := False
  within_bounds (γ : Type) [CIndex γ] := CIndex.value γ < i

end LeanC
