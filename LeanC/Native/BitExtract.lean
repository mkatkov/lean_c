import LeanC.Native.BitInsert

namespace LeanC.Native.Aggregate
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Lib
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel

namespace Packed

variable {sz : intsize} {sg : signedness} {p w : Z} {x y : Int.int}

theorem carrier_limit (sz : intsize) : intOfZ (Cop.bitsize_carrier sz) ≤ 32 := by
  cases sz <;> decide

theorem normalize_congr (sz : intsize) (sg : signedness)
    (width : 0 < intOfZ w ∧ intOfZ w ≤ 32)
    (agree : ∀ i : Z, 0 ≤ intOfZ i → intOfZ i < intOfZ w → Int.testbit x i = Int.testbit y i) :
    Cop.bitfield_normalize sz sg w x = Cop.bitfield_normalize sz sg w y := by
  apply Int.same_bits_eq_proof
  intro i valid
  change Position i at valid
  rw [Cop.bitfield_normalize, Cop.bitfield_normalize]
  split
  · rw [zero_bit _ _ valid.1, zero_bit _ _ valid.1]
    split
    · exact agree i valid.1 ‹_›
    · rfl
  · rw [sign_bit _ _ valid, sign_bit _ _ valid]
    split
    · exact agree i valid.1 ‹_›
    · apply agree <;> rw [Layout.minus, intOfZ_zOfInt] <;> omega

private theorem extract_eq (sz : intsize) (sg : signedness) (p w : Z) (x : Int.int) :
    Cop.bitfield_extract sz sg p w x =
      Cop.bitfield_normalize sz sg w (Int.shru x (Integers.Int.repr p)) := by
  rw [Cop.bitfield_extract, Cop.bitfield_normalize]
  split <;> rfl

private theorem shifted_agree (pos : 0 ≤ intOfZ p) (width : 0 < intOfZ w)
    (limit : intOfZ p + intOfZ w ≤ 32) (i : Z) (lo : 0 ≤ intOfZ i) (hi : intOfZ i < intOfZ w) :
    Occupies p w (ZArith.BinInt.Z.add i p) ∧ Position (ZArith.BinInt.Z.add i p) ∧
    ∀ x, Int.testbit (Int.shru x (Integers.Int.repr p)) i =
      Int.testbit x (ZArith.BinInt.Z.add i p) := by
  unfold Occupies Position
  rw [Layout.plus]
  exact ⟨by omega, by omega, fun x => shru_bit x ⟨pos,by omega⟩ ⟨lo,by omega⟩ (by omega)⟩

/-- The sign bit of a packed field lies within its own slice. Therefore
every bit of the extracted register is determined by the occupied bits. -/
theorem extract_local (sz : intsize) (sg : signedness)
    (pos : 0 ≤ intOfZ p) (width : 0 < intOfZ w) (limit : intOfZ p + intOfZ w ≤ 32)
    (same : ∀ i, Occupies p w i → Int.testbit x i = Int.testbit y i) :
    Cop.bitfield_extract sz sg p w x = Cop.bitfield_extract sz sg p w y := by
  rw [extract_eq, extract_eq]
  apply normalize_congr _ _ ⟨width, by omega⟩
  intro i lo hi
  obtain ⟨inside, _, shifted⟩ := shifted_agree pos width limit i lo hi
  rw [shifted, shifted, same _ inside]

theorem extract_insert (sz : intsize) (sg : signedness) (old x : Int.int)
    (pos : 0 ≤ intOfZ p) (width : 0 < intOfZ w) (limit : intOfZ p + intOfZ w ≤ 32) :
    Cop.bitfield_extract sz sg p w (Int.bitfield_insert p w old x) =
      Cop.bitfield_normalize sz sg w x := by
  rw [extract_eq]
  apply normalize_congr _ _ ⟨width, by omega⟩
  intro i lo hi
  obtain ⟨inside, valid, shifted⟩ := shifted_agree pos width limit i lo hi
  rw [shifted, inserted_bit old x ⟨pos,by omega⟩ (by omega) valid, ite_eq_left inside]
  have cancel : ZArith.BinInt.Z.sub (ZArith.BinInt.Z.add i p) p = i := by
    unfold ZArith.BinInt.Z.sub
    rw [Layout.plus, Int.add_sub_cancel, zOfInt_intOfZ]
  rw [cancel]

theorem extract_other (sz : intsize) (sg : signedness) (old x : Int.int)
    (pos : 0 ≤ intOfZ p) (width : 0 < intOfZ w) (limit : intOfZ p + intOfZ w ≤ 32)
    {q n : Z} (other : 0 ≤ intOfZ q) (positive : 0 < intOfZ n) (fits : intOfZ q + intOfZ n ≤ 32)
    (apart : intOfZ p + intOfZ w ≤ intOfZ q ∨ intOfZ q + intOfZ n ≤ intOfZ p) :
    Cop.bitfield_extract sz sg q n (Int.bitfield_insert p w old x) =
      Cop.bitfield_extract sz sg q n old := by
  apply extract_local _ _ other positive fits
  intro i inside
  unfold Occupies at inside
  have valid : Position i := by unfold Position; omega
  rw [inserted_bit old x ⟨pos,by omega⟩ (by omega) valid, ite_eq_right (by unfold Occupies; omega)]

end Packed
end LeanC.Native.Aggregate
