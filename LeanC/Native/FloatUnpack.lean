import LeanC.Native.FloatPack

namespace LeanC.Native.FloatArithmetic
open LeanC.Clight LeanC.Clight.FloatModel
open _root_.Float.Model _root_.Float.Model.UnpackedFloat
open FloatFields

/-- Arithmetic uses the unpacked finite operands. The port separately
selects NaNs from the original, still packed inputs. -/
inductive Operand (fmt : BinaryFloatFormat) : UnpackedFloat → FloatClass → Prop
  | zero (s) : Operand fmt (.zero s) (.ieeeZero (negative s))
  | infinity (s) : Operand fmt (.infinity s) (.ieeeInfinity (negative s))
  | finite (s) (m : Nat) (e : Int) (p : 0 < m) (lo : leastExponent fmt ≤ e)
      (hi : e ≤ topExponent fmt) (small : m < 2^(spec fmt).mantissaBits) :
      Operand fmt (.finite s m e p) (.ieeeFinite (negative s) m e)

theorem finite_matches (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int) (p : 0 < m)
    (lo : leastExponent fmt ≤ e) (hi : e ≤ topExponent fmt) (small : m < 2^(spec fmt).mantissaBits) :
    Matches fmt (.finite s m e p) (.ieeeFinite (negative s) m e) := by
  refine ⟨⟨lo, small⟩, ?_⟩
  change fitDyadic _ _ _ _ = _
  unfold fitDyadic
  rw [ite_eq_right (show ¬decide ((m : Int) = 0) = true by simp [Nat.ne_of_gt p]),
    ite_eq_left (decide_eq_true hi)]

def unpacked (fmt : BinaryFloatFormat) (x : BitVec fmt.width) :=
  UnpackedFloat.unpack (spec fmt) (x.cast (width_eq fmt).symm)

private theorem unpack_sign (fmt : BinaryFloatFormat) (x : BitVec fmt.width) :
    sign fmt x.toNat = negative (Sign.ofBitVec
      (unpackSign (spec := spec fmt) (x.cast (width_eq fmt).symm))) := by
  have shift : (spec fmt).mantissaBitsWithoutImplicit + (spec fmt).exponentBits = fmt.width-1 := by
    cases fmt <;> rfl
  unfold Sign.ofBitVec sign
  split <;> rename_i h
  all_goals simp only [← BitVec.toNat_inj, unpackSign, BitVec.extractLsb', BitVec.toNat_ofNat, BitVec.toNat_cast, shift,
    Nat.shiftRight_eq_div_pow, Nat.pow_one, Nat.zero_mod] at h
  all_goals simp [negative] <;> omega

private theorem raw_operand (fmt : BinaryFloatFormat) (s : Sign)
    (m : BitVec (spec fmt).mantissaBitsWithoutImplicit) (e : BitVec (spec fmt).exponentBits)
    (ok : ¬(e.toNat = (exponentSpan fmt).toNat-1 ∧ m.toNat ≠ 0)) :
    let exp := (e.toNat : Int) - ((spec fmt).exponentBias + (spec fmt).mantissaBitsWithoutImplicit : Int)
    let v := if e = -1#_ then if m = 0#_ then UnpackedFloat.infinity s else .notANumber
      else if e = 0#_ then if h : m = 0#_ then .zero s
          else .finite s m.toNat (exp+1) (by simpa [BitVec.toNat_pos, BitVec.pos_iff_ne_zero])
        else .finite s (1#1 ++ m).toNat exp (by simp)
    Operand fmt v (decodeFields fmt (negative s) m.toNat e.toNat) := by
  have base : ((spec fmt).exponentBias : Int) + (spec fmt).mantissaBitsWithoutImplicit =
      1 - leastExponent fmt := by cases fmt <;> decide
  have ep : ((2^(spec fmt).exponentBits : Nat) : Int) = exponentSpan fmt := by cases fmt <;> rfl
  have fp : ((2^(spec fmt).mantissaBitsWithoutImplicit : Nat) : Int) = fractionSpan fmt := by
    cases fmt <;> rfl
  have top : topExponent fmt = leastExponent fmt + exponentSpan fmt - 3 := by cases fmt <;> decide
  have large : 3 ≤ exponentSpan fmt := by cases fmt <;> decide
  have em := e.isLt
  have mm := m.isLt
  have full : e = -1#_ ↔ (e.toNat : Int) = exponentSpan fmt - 1 := by
    rw [← BitVec.toNat_inj, BitVec.neg_one_eq_allOnes, BitVec.toNat_allOnes]
    omega
  have ez : e = 0#_ ↔ (e.toNat : Int) = 0 := by rw [← BitVec.toNat_inj, BitVec.toNat_zero]; omega
  have mz : m = 0#_ ↔ (m.toNat : Int) = 0 := by rw [← BitVec.toNat_inj, BitVec.toNat_zero]; omega
  dsimp only
  change Operand fmt _ (if decide ((e.toNat : Int) = 0) then
    if decide ((m.toNat : Int) = 0) then .ieeeZero _ else .ieeeFinite _ _ (leastExponent fmt)
    else if decide ((e.toNat : Int) = exponentSpan fmt - 1) then
      if decide ((m.toNat : Int) = 0) then .ieeeInfinity _ else .ieeeNaN _ _
    else .ieeeFinite _ (m.toNat + fractionSpan fmt) (e.toNat + leastExponent fmt - 1))
  simp only [decide_eq_true_eq, ← full, ← ez, ← mz]
  have size : 2^(spec fmt).mantissaBits = 2^(spec fmt).mantissaBitsWithoutImplicit * 2 := by
    cases fmt <;> rfl
  by_cases he : e = -1#_
  · have ne : e ≠ 0#_ := fun h => by have := ez.mp h; have := full.mp he; omega
    have h := full.mp he
    have hm : m = 0#_ := mz.mpr (by omega)
    rw [ite_eq_left he, ite_eq_right ne, ite_eq_left he, ite_eq_left hm, ite_eq_left hm]
    exact .infinity s
  rw [ite_eq_right he, ite_eq_right he]
  by_cases z : e = 0#_
  · rw [ite_eq_left z, ite_eq_left z]
    by_cases h : m = 0#_
    · rw [dite_eq_left h, ite_eq_left h]
      exact .zero s
    · rw [dite_eq_right h, ite_eq_right h]
      have eq := ez.mp z
      have exp : (e.toNat : Int) - ((spec fmt).exponentBias + (spec fmt).mantissaBitsWithoutImplicit : Int) + 1 =
          leastExponent fmt := by omega
      rw [exp]
      exact .finite _ _ _ _ (by omega) (by omega) (by omega)
  · rw [ite_eq_right z, ite_eq_right z]
    have hn := mt full.mpr he
    have nz := mt ez.mpr z
    have man : ((1#1 ++ m).toNat : Int) = m.toNat + fractionSpan fmt := by
      rw [BitVec.toNat_append_eq_mul_add, show (1#1).toNat = 1 by rfl, Nat.one_mul]
      omega
    have exp : (e.toNat : Int) - ((spec fmt).exponentBias + (spec fmt).mantissaBitsWithoutImplicit : Int) =
        e.toNat + leastExponent fmt - 1 := by omega
    rw [exp, ← man]
    exact .finite _ _ _ _ (by omega) (by omega) (by omega)

theorem unpack_model (fmt : BinaryFloatFormat) (x : BitVec fmt.width)
    (ok : ¬ FloatFields.isNaN fmt x.toNat) :
    Operand fmt (unpacked fmt x) (decodeBits fmt x.toNat) := by
  let b := x.cast (width_eq fmt).symm
  have m : frac fmt x.toNat = (unpackMantissa (spec := spec fmt) b).toNat := by
    simp only [b, unpackMantissa, BitVec.extractLsb', BitVec.toNat_ofNat, BitVec.toNat_cast,
      Nat.shiftRight_zero]
    cases fmt <;> rfl
  have e : expField fmt x.toNat = (unpackExponent (spec := spec fmt) b).toNat := by
    simp only [b, unpackExponent, BitVec.extractLsb', BitVec.toNat_ofNat, BitVec.toNat_cast,
      Nat.shiftRight_eq_div_pow]
    cases fmt <;> rfl
  simp only [FloatFields.isNaN, Bool.and_eq_true, beq_iff_eq, bne_iff_ne, m, e] at ok
  rw [fields, m, e, unpack_sign]
  exact raw_operand fmt _ _ _ ok

end LeanC.Native.FloatArithmetic
