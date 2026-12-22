import Examples.SourceCall
import LeanC.Contract.BoundedScan
import LeanC.PointerConstruction
import Tests.TestLibcScan

/-! Source pricing shared by the one-buffer and two-buffer scans. -/
namespace LeanC.LibcLimits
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


theorem two_buffers (n : Nat) : (charges difference n loads).val = n * 2 := counted difference n

end LeanC.LibcLimits
