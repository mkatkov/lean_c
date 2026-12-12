import LeanC.Native.IntegerShift
import LeanC.Native.FloatRound
import LeanC.FieldValue

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib

variable {w x p : Int}

theorem shifted_carrier (raw : 0 ≤ x ∧ x ≤ 4294967295) (pos : 0 ≤ p ∧ p < 32) :
    Integers.Int.shru (word x) (word p) = word (x.fdiv (shiftScale p)) := by
  change Integers.Int.repr (ZArith.BinInt.Z.shiftr (Integers.Int.unsigned (word x))
    (Integers.Int.unsigned (word p))) = _
  rw [unsigned_word raw, unsigned_word (by omega), shift_right _ pos.1]
  rfl

theorem unsigned_window (positive : 0 < w) (raw : 0 ≤ x ∧ x ≤ 4294967295) :
    Integers.Int.zero_ext (zOfInt w) (word x) = word (windowValue false w x) := by
  change Integers.Int.repr (Zbits.Zzero_ext (zOfInt w) (Integers.Int.unsigned (word x))) = _
  rw [unsigned_word raw, Zbits.Zzero_ext_mod _ _ (by
    change 0 ≤ intOfZ (zOfInt w)
    rw [intOfZ_zOfInt]; omega)]
  have power : ZArith.Zpower.two_p (zOfInt w) = zOfInt (shiftScale w) := FloatRound.pow_shift positive
  change Integers.Int.repr (ZArith.BinInt.Z.modulo (zOfInt x) (ZArith.Zpower.two_p (zOfInt w))) = _
  rw [power]
  have modEq : ZArith.BinInt.Z.modulo (zOfInt x) (zOfInt (shiftScale w)) =
      zOfInt (x.fmod (shiftScale w)) := FloatRound.zmod _ _ (scale_pos _)
  rw [modEq]
  change word (x.fmod (shiftScale w)) = word ((x - 0).fmod (shiftScale w) + 0)
  rw [Int.sub_zero, Int.add_zero]

private theorem signed_scaled (width : 0 < w ∧ w ≤ 32) (x : Int) :
    Fits (windowValue true w x * shiftScale (32 - w)) ∧
    word (x * shiftScale (32 - w)) = word (windowValue true w x * shiftScale (32 - w)) := by
  obtain ⟨lo, hi, eq⟩ := window_bounds true w x
  change -shiftScale (w-1) ≤ _ at lo
  change _ < -shiftScale (w-1) + shiftScale w at hi
  have full : shiftScale (32-w) * shiftScale w = 4294967296 := by
    rw [scale_mul (by omega) (by omega), Int.sub_add_cancel]; rfl
  have half : shiftScale (w-1) * shiftScale (32-w) = 2147483648 := by
    rw [scale_mul (by omega) (by omega), show w-1+(32-w) = 31 by omega]; rfl
  have pos := scale_pos (32-w)
  constructor
  · have low := Int.mul_le_mul_of_nonneg_right lo (Int.le_of_lt pos)
    have high := Int.mul_lt_mul_of_pos_right hi pos
    rw [Int.neg_mul, half] at low
    rw [Int.add_mul, Int.neg_mul, half, Int.mul_comm (shiftScale w), full] at high
    unfold Fits
    omega
  · apply word_congr
    rw [← full, Int.mul_comm x, Int.mul_comm (windowValue true w x),
      Int.mul_emod_mul_of_pos _ _ pos, Int.mul_emod_mul_of_pos _ _ pos, eq]


theorem signed_window (width : 0 < w ∧ w ≤ 32) (x : Int) :
    Integers.Int.sign_ext (zOfInt w) (word x) = word (windowValue true w x) := by
  obtain ⟨fit, eq⟩ := signed_scaled width x
  rw [Integers.Int.sign_ext_shr_shl_proof _ _ (by
    change 0 < intOfZ (zOfInt w) ∧ intOfZ (zOfInt w) ≤ 32
    rw [intOfZ_zOfInt]; exact width)]
  have sub : ZArith.BinInt.Z.sub Integers.Int.zwordsize (zOfInt w) = zOfInt (32-w) := by
    unfold ZArith.BinInt.Z.sub
    rw [intOfZ_zOfInt]
    rfl
  have count : Integers.Int.unsigned (word (32-w)) = zOfInt (32-w) := unsigned_word (by omega)
  have factor : Integers.Int.shl Integers.Int.one (word (32-w)) = word (shiftScale (32-w)) := by
    change Integers.Int.repr (ZArith.BinInt.Z.shiftl (zOfInt 1) (Integers.Int.unsigned (word (32-w)))) = _
    rw [count, shift_left _ (by omega), Int.one_mul]
    rfl
  have countEq := congrArg Integers.Int.repr sub
  rw [countEq]
  change Integers.Int.shr (Integers.Int.shl (word x) (word (32-w))) (word (32-w)) = _
  rw [Integers.Int.shl_mul_proof, factor, word_mul, eq]
  change Integers.Int.repr (ZArith.BinInt.Z.shiftr
    (Integers.Int.signed (word (windowValue true w x * shiftScale (32-w))))
    (Integers.Int.unsigned (word (32-w)))) = _
  rw [signed_word fit, count, shift_right _ (by omega),
    Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt (scale_pos _)),
    Int.mul_ediv_cancel _ (Int.ne_of_gt (scale_pos _))]
  rfl

/-- The x86 target numbers bits from the low end. The shared source model
shifts the unsigned carrier, then selects a signed or unsigned window. -/
theorem extract_window (signed : Bool) (raw : 0 ≤ x ∧ x ≤ 4294967295)
    (pos : 0 ≤ p ∧ p < 32) (width : 0 < w ∧ w ≤ 32) :
    (if signed then Integers.Int.signed_bitfield_extract (zOfInt p) (zOfInt w) (word x)
      else Integers.Int.unsigned_bitfield_extract (zOfInt p) (zOfInt w) (word x)) =
      word (windowValue signed w (x.fdiv (shiftScale p))) := by
  cases signed
  · change Integers.Int.zero_ext _ (Integers.Int.shru (word x) (word p)) = _
    rw [shifted_carrier raw pos]
    apply unsigned_window width.1
    have nonneg := Int.le_of_lt (scale_pos p)
    rw [Int.fdiv_eq_ediv_of_nonneg _ nonneg]
    exact ⟨Int.ediv_nonneg raw.1 nonneg, Int.le_trans (Int.ediv_le_self _ raw.1) raw.2⟩
  · change Integers.Int.sign_ext _ (Integers.Int.shru (word x) (word p)) = _
    rw [shifted_carrier raw pos]
    exact signed_window width _

end LeanC.Native.Aggregate
