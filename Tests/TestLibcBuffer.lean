import LeanC.Native.SearchBinding
namespace LeanC.LibcBuffer

open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.Heap LeanC.Native.Aggregate

variable {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte, count⟩) (xs : Fin n → Int)
variable (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))

abbrev limits := ((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
  (.memory MemoryComplexity_O1)

/-- The live generation supplies the size bound for the unsigned index.
No read certificate is needed or supplied for an empty search. -/
theorem prepared [Nonempty (Fin n)] :
    Pointer.PreparedRead limits path bindings (fun _ => start) (input ref xs fits range) := by
  obtain ⟨allocation⟩ := h.valid _ _ ref.live
  have layout : scalarLayout byte = allocation.layout := Option.some.inj allocation.layoutOf
  have bound := allocation.fits
  rw [← layout] at bound
  change count.toNat * 1 ≤ 18446744073709551615 at bound
  let ix : CheckedInteger (ScopedDraft scope) bindings (.fixed .u64) (fun i : Fin n => i.val) :=
    .temp _ ⟨1,rfl⟩ (fun _ => rfl) (fun i => by
      change 0 ≤ (i.val : Int) ∧ (i.val : Int) < 18446744073709551616
      omega)
  apply path.prepareReadConstant
  · apply path.defineAt
    intro i
    simp only [input, Int.toNat_natCast]
    exact ⟨_, .add (.var (by omega)) (.checked ix i) (by omega) (by omega)⟩
  · exact fun _ => valid ref xs start range

/-- Reuse the delivered Clight read for every index. -/
def readElement [Nonempty (Fin n)] (fits : start + n ≤ count.toNat)
    (range : ∀ i, InRange .u8 (xs i)) :=
  ((prepared ref xs fits range).covered (fun _ => n) .nil).deliver

end LeanC.LibcBuffer
