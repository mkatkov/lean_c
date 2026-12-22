import LeanC.Expr

/-!
Can the same pointee qualification occur in multiple library parameters
while void remains unavailable to an object operation? Exercise the
ordinary declaration and expression rules with the standard instances.
-/
namespace LeanC.Tests.LibcTypes

abbrev ConstVoid := CTypeQualificationConst CVoidType
abbrev ReadPtr := CPointerType ConstVoid
abbrev VoidPtr := CPointerType CVoidType

/-- The same const void pointer can occur at both positions of memcmp. -/
def compareParams : CVarScope [ReadPtr,ReadPtr,CUInt64Type] :=
  .cons ReadPtr (.cons ReadPtr (.cons CUInt64Type .nil))

example : CFunctionType compareParams false CInt32Type := .mk

-- The qualification stays on the pointee. The three declarations
-- below all use different types at slot zero.
example : CVarRef (ScopedDraft [ReadPtr]) ReadPtr := by
  fail_if_success have _ : CVarRef (ScopedDraft [ReadPtr]) VoidPtr := ⟨0,rfl⟩
  fail_if_success have _ : CVarRef (ScopedDraft [ReadPtr]) (CTypeQualificationConst VoidPtr) :=
    ⟨0,rfl⟩
  exact ⟨0,rfl⟩

-- Const object pointees retain their original object evidence.
example {α : Type} [IsCType α] : IsCType (CTypeQualificationConst α) := inferInstance
example {α : Type} [IsCType α] : IsCType (CPointerType (CTypeQualificationConst α)) :=
  inferInstance

-- The expression rules require object evidence for both a load and
-- element-wise pointer arithmetic. A byte is a positive control.
example {Γ : Type u} [CContext Γ] (_p : CExpr Γ ReadPtr) (bytes : CExpr Γ (CPointerType CUInt8Type))
    (i : CExpr Γ CUInt64Type) : CExpr Γ CUInt8Type := by
  fail_if_success have _ : CExpr Γ ConstVoid := .deref _p
  fail_if_success have _ : CExpr Γ ReadPtr := .ptrAdd _p i rfl
  exact .deref (.ptrAdd bytes i rfl)

-- Both static array descriptors require an object element type. Pointers
-- to void are objects even though their targets cannot be array elements.
example : IsCType (CGlobalStaticMemoryBlock ReadPtr 2) := by
  fail_if_success have _ : IsCType CVoidType := inferInstance
  fail_if_success have _ : IsCType ConstVoid := inferInstance
  fail_if_success have _ : IsStructType ConstVoid := inferInstance
  fail_if_success have _ : CVarScope [ConstVoid] := .cons ConstVoid .nil
  fail_if_success have _ : Type := CGlobalStaticMemoryBlock CVoidType 2
  fail_if_success have _ : Type := CGlobalStaticMemoryBlock ConstVoid 2
  fail_if_success have _ : Type := CGlobalStaticMemoryBlock (CFunctionType compareParams false CInt32Type) 2
  exact inferInstance

example : CArrayType ReadPtr (CConstIndex 2) := by
  fail_if_success have _ : CArrayType ConstVoid (CConstIndex 2) := .global_static 2
  exact .global_static 2

end LeanC.Tests.LibcTypes
