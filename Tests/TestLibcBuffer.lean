import LeanC.Native.ByteBuffer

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

open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events

variable {ids : Blocks} {m : mem}
theorem address_null (b : block) (result : Option (Fin n)) :
    address b start result = Vnullptr ↔ result = none := by
  cases result
  · exact iff_of_true rfl rfl
  · constructor <;> intro e <;> cases e


include fits range in
/-- Transfer both matches and earlier mismatches. Comparing the target
datum requires that the needle has already been converted to a byte. -/
theorem load_eq_iff (world : Realizes h ids m)
    (agree : Agrees h (contents ref xs start) ids m) (i : Fin n)
    {z : Int} (needle : InRange .u8 z) :
    Mem.loadv .Mint8unsigned m (address (ids ref.id) start (some i)) =
      some (scalarDatum byte.kind z) ↔ xs i = z := by
  rw [load ref xs fits world agree i, Option.some.injEq]
  constructor
  · intro eq
    have decoded := congrArg (readBack byte.kind) eq
    rw [read_back (k := byte.kind) (range i), read_back (k := byte.kind) needle] at decoded
    exact Option.some.inj decoded
  · exact congrArg _

end LeanC.LibcBuffer
