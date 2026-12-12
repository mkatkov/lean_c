import LeanC.Native.FloatRound

namespace LeanC.Native.FloatRound
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754

abbrev Number (fmt : BinaryFloatFormat) := Binary.binary_float (precision fmt) (emax fmt)

def payload (fmt : BinaryFloatFormat) (x : Number fmt) :=
  Bits.bits_of_binary_float (mantissaWidth fmt) (exponentWidth fmt) x

/-- The exact bit vector stored in a Clight register by the port. -/
def pack (fmt : BinaryFloatFormat) (x : Number fmt) :=
  BitVec.ofNat fmt.width (ZArith.BinInt.Z.to_nat (payload fmt x))

private theorem mw_positive (fmt : BinaryFloatFormat) : Bits.Zlt Bits.Z0 (mantissaWidth fmt) := by
  change (0 : Int) < intOfZ (mantissaWidth fmt)
  cases fmt <;> decide

private theorem ew_positive (fmt : BinaryFloatFormat) : Bits.Zlt Bits.Z0 (exponentWidth fmt) := by
  change (0 : Int) < intOfZ (exponentWidth fmt)
  cases fmt <;> decide

private theorem max_precision (fmt : BinaryFloatFormat) : Bits.Zlt (precision fmt) (emax fmt) := by
  change intOfZ (precision fmt) < intOfZ (emax fmt)
  cases fmt <;> decide

theorem pack_value (fmt : BinaryFloatFormat) (x : Number fmt)
    (valid : Binary.BinaryFloatCertificate x) :
    ((pack fmt x).toNat : Int) = intOfZ (payload fmt x) := by
  obtain ⟨lo, hi⟩ := Bits.bits_of_binary_float_range _ _ (mw_positive fmt)
    (ew_positive fmt) ⟨x, valid⟩
  change 0 ≤ intOfZ (payload fmt x) at lo
  have upper : intOfZ (payload fmt x) < ↑(2 ^ fmt.width : Nat) := by
    cases fmt <;> exact hi
  unfold pack
  rw [BitVec.toNat_ofNat]
  change (((intOfZ (payload fmt x)).toNat % 2 ^ fmt.width : Nat) : Int) = _
  rw [Nat.mod_eq_of_lt (by omega), Int.toNat_of_nonneg lo]

theorem decode_pack (fmt : BinaryFloatFormat) (x : Number fmt)
    (valid : Binary.BinaryFloatCertificate x) :
    decodeBits fmt (pack fmt x).toNat = fullClass (Binary.B2FF x) := by
  rw [← decoded_class, pack_value fmt x valid]
  unfold decodedFloat
  rw [zOfInt_intOfZ]
  have inv := Bits.binary_float_of_bits_of_binary_float _ _ (mw_positive fmt)
    (ew_positive fmt) (max_precision fmt) ⟨x, valid⟩
  change Binary.FF2B_unchecked (prec := precision fmt) (emax := emax fmt)
    (Bits.binary_float_of_bits_aux (mantissaWidth fmt) (exponentWidth fmt) (payload fmt x)) = x at inv
  apply congrArg fullClass
  conv => rhs; rw [← inv]
  cases Bits.binary_float_of_bits_aux (mantissaWidth fmt) (exponentWidth fmt) (payload fmt x) <;> rfl

theorem normalized_bits (fmt : BinaryFloatFormat) (z e : Int) (zeroSign : Bool) :
    decodeBits fmt (pack fmt (normalize fmt z e zeroSign)).toNat =
      normalizeDyadic fmt (if z = 0 then zeroSign else decide (z < 0)) z.natAbs e := by
  rw [decode_pack _ _ (normalize_valid _ _ _ _), normalize_eq]


end LeanC.Native.FloatRound
