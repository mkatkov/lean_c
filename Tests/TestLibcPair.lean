import Examples.SourceCall
import LeanC.Contract.BoundedScan
import LeanC.PointerConstruction
import Tests.TestLibcScan

/-! Source pricing shared by the one-buffer and two-buffer scans. -/
namespace Tests.LibcLimits
open LeanC LeanC.BoundedScan
open Examples.CopyIndex (leafCounts countLaw)

/-- Both example expressions are call-free. For a caller, this model
would additionally need a proof of the callees' read prices. -/
def loads : SourceCharges ExactCount :=
  { leafCounts with load := fun _ => ⟨1⟩, returning := fun _ => ⟨0⟩, store := fun _ => ⟨0⟩ }

theorem counted {scope : List Type} {β : Type} [IsCType β]
    (e : CExpr (ScopedDraft scope) β) (n : Nat) :
    (charges e n loads).val = n * (e.operationCharges none loads).val := by
  have eq : (remaining e loads n).val = n * (e.operationCharges none loads).val := by
    induction n with
    | zero => rw [Nat.zero_mul]; rfl
    | succ n ih =>
      let k := (e.operationCharges none loads).val
      change 0 + (k + Nat.max 0 (0 + (remaining e loads n).val)) = (n+1) * k
      rw [ih,Nat.succ_mul]
      simp [k,Nat.add_comm]
  change 0 + (remaining e loads n).val = _
  rw [Nat.zero_add,eq]

/-- The two-buffer expression prices both loads even if the pointers
alias. This is a resource regression, separate from pointer validity. -/
abbrev pairSlots := [CPointerType CUInt8Type,CPointerType CUInt8Type,CUInt64Type]

end Tests.LibcLimits

namespace Tests.LibcDifference
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Heap Tests.LibcLimits
abbrev byte := ScalarDecl.integer (.fixed .u8)

abbrev Root := CVarRef (ScopedDraft pairSlots) (CPointerType byte.type)
def index : IntegerTerm (ScopedDraft pairSlots) (.fixed .u64) := .temp ⟨2,rfl⟩
def path (base : Root) := (Pointer.var (d := byte) base).add
  (.integer index)

def sub {a b : CExpr (ScopedDraft pairSlots) (CPointerType CUInt8Type)}
    (_ : Pointer byte a) (_ : Pointer byte b) : CExpr (ScopedDraft pairSlots) CInt32Type :=
  .binop CSubOp.sub (.deref a) (.deref b)

end Tests.LibcDifference

namespace Tests.LibcLimits
open LeanC LeanC.BoundedScan LeanC.Native.Heap Tests.LibcDifference

/-- The source heap bounds every fitting slice, including the empty suffix. -/
theorem extent_bound {h : CHeap scalarTarget} {count : Int} {start n : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (fits : start + n ≤ count.toNat) :
    start + n ≤ 18446744073709551615 := by
  obtain ⟨allocation⟩ := h.valid _ _ ref.live
  have layout : scalarLayout byte = allocation.layout := Option.some.inj allocation.layoutOf
  have bound := allocation.fits
  rw [← layout] at bound
  change count.toNat * 1 ≤ 18446744073709551615 at bound
  omega

/-- Derive the expression from the same pointer paths whose evaluation
occurs in the comparison contract. -/
def difference := sub (path ⟨0,rfl⟩) (path ⟨1,rfl⟩)

theorem two_buffers (n : Nat) : (charges difference n loads).val = n * 2 := counted difference n

end Tests.LibcLimits
