import LeanC.Native.FloatModelRound

namespace LeanC.Native.FloatArithmetic
open LeanC.Clight LeanC.Clight.FloatModel
open _root_.Float.Model _root_.Float.Model.UnpackedFloat
open FloatFields

theorem width_eq (fmt : BinaryFloatFormat) : (spec fmt).numBits = fmt.width := by
  cases fmt <;> rfl

def packed (fmt : BinaryFloatFormat) (v : UnpackedFloat) : BitVec fmt.width :=
  (pack (spec fmt) v).cast (width_eq fmt)

def finishBits (fmt : BinaryFloatFormat) (b : BitVec fmt.width) : BitVec fmt.width :=
  if FloatFields.isNaN fmt b.toNat then defaultBits fmt else b

private theorem components (fmt : BinaryFloatFormat) (s : Sign)
    (e : BitVec (spec fmt).exponentBits) (m : BitVec (spec fmt).mantissaBitsWithoutImplicit)
    (bound : e.toNat + 1 < 2^(spec fmt).exponentBits) :
    let b := (packComponents (spec fmt) s e m).cast (width_eq fmt)
    FloatFields.isNaN fmt b.toNat = false ∧
    fieldBits fmt (negative s) m.toNat e.toNat = (b.toNat : Int) := by
  have eb := e.isLt
  have mb := m.isLt
  dsimp only
  rw [BitVec.toNat_cast, packComponents, BitVec.toNat_append_eq_mul_add, BitVec.toNat_append_eq_mul_add]
  let f := 2^(spec fmt).mantissaBitsWithoutImplicit
  let z := 2^(spec fmt).exponentBits
  let n := (s.toBitVec.toNat * z + e.toNat) * f + m.toNat
  have ep : (exponentSpan fmt).toNat = z := by cases fmt <;> rfl
  have fp : (fractionSpan fmt).toNat = f := by cases fmt <;> rfl
  have good : expField fmt n = e.toNat := by
    unfold expField n
    rw [ep, fp, Nat.mul_comm _ f, Nat.mul_add_div (by cases fmt <;> decide : 0 < f),
      Nat.div_eq_of_lt mb, Nat.add_zero, Nat.mul_comm _ z, Nat.mul_add_mod, Nat.mod_eq_of_lt eb]
  refine ⟨?_, ?_⟩
  · change FloatFields.isNaN fmt n = false
    have h : e.toNat ≠ z - 1 := by unfold z; omega
    simp [FloatFields.isNaN, good, ep, h]
  · change ((if negative s then exponentSpan fmt else 0) + e.toNat) * fractionSpan fmt + m.toNat =
      (n : Int)
    unfold n z f
    cases fmt <;> cases s <;> simp [negative, Sign.toBitVec, spec, Format.binary32, Format.binary64,
      exponentSpan, fractionSpan] <;> omega

private theorem pack_finite (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int)
    (hm : 0 < m) (lo : leastExponent fmt ≤ e) (hi : m < 2^(spec fmt).mantissaBits) :
    encodeClass fmt (fitDyadic fmt (negative s) m e) =
      (finishBits fmt (packed fmt (.finite s m e hm))).toNat := by
  let b := (e + (spec fmt).exponentBias + (spec fmt).mantissaBitsWithoutImplicit).toNat
  let f := (fractionSpan fmt).toNat
  let mvec := BitVec.ofNat (spec fmt).mantissaBitsWithoutImplicit m
  have fp : 2^(spec fmt).mantissaBitsWithoutImplicit = f := by cases fmt <;> rfl
  have bn : (b : Int) = e - leastExponent fmt + 1 := by
    unfold b
    have bias : ((spec fmt).exponentBias : Int) + (spec fmt).mantissaBitsWithoutImplicit =
        1 - leastExponent fmt := by cases fmt <;> decide
    omega
  have maxb : (2^(spec fmt).exponentBits : Nat) = (topExponent fmt - leastExponent fmt + 3).toNat := by
    cases fmt <;> rfl
  have cap : leastExponent fmt ≤ topExponent fmt := by cases fmt <;> decide
  have ft : (f : Int) = fractionSpan fmt := by cases fmt <;> rfl
  have mv : mvec.toNat = m % f := by rw [← fp]; exact BitVec.toNat_ofNat _ _
  have pos : ¬decide ((m : Int) = 0) = true := by simp [Nat.ne_of_gt hm]
  unfold fitDyadic packed
  rw [ite_eq_right pos, UnpackedFloat.pack]
  by_cases over : 2^(spec fmt).exponentBits ≤ b + 1
  · have gt : ¬decide (e ≤ topExponent fmt) = true := by rw [decide_eq_true_eq]; omega
    rw [ite_eq_right gt, ite_eq_left over]
    cases fmt <;> cases s <;> rfl
  have fits : decide (e ≤ topExponent fmt) = true := by rw [decide_eq_true_eq]; omega
  rw [ite_eq_left fits, ite_eq_right over]
  have small := (Nat.log2_lt (Nat.ne_of_gt hm)).mpr hi
  have normal := Nat.le_log2 (n := m) (k := (spec fmt).mantissaBitsWithoutImplicit) (Nat.ne_of_gt hm)
  rw [fp] at normal
  unfold Format.mantissaBits at small
  change (if decide ((m : Int) < fractionSpan fmt) then fieldBits fmt (negative s) m 0 else
      fieldBits fmt (negative s) (m - fractionSpan fmt) (e - leastExponent fmt + 1)) = _
  by_cases norm : m.log2 + 1 = (spec fmt).mantissaBits
  · have nm : f ≤ m := normal.mp (by unfold Format.mantissaBits at norm; omega)
    have ge : ¬decide ((m : Int) < fractionSpan fmt) = true := by rw [decide_eq_true_eq]; omega
    have upper : m < 2*f := by rw [← fp, ← Nat.pow_one 2, ← Nat.pow_add]; exact hi
    let ev := BitVec.ofNat (spec fmt).exponentBits b
    have evn : ev.toNat = b := by
      unfold ev
      rw [BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega)]
    obtain ⟨no, eq⟩ := components fmt s ev mvec (by omega)
    have mm : (mvec.toNat : Int) = m - fractionSpan fmt := by
      rw [mv, Nat.mod_eq_sub_mod nm, Nat.mod_eq_of_lt (by omega)]
      omega
    rw [ite_eq_right ge, ite_eq_left norm, finishBits, ite_eq_right (by exact Bool.eq_false_iff.mp no)]
    rw [mm, evn, bn] at eq
    exact eq
  · have sub : m < f := by unfold Format.mantissaBits at norm; omega
    have lt : decide ((m : Int) < fractionSpan fmt) = true := by rw [decide_eq_true_eq]; omega
    obtain ⟨no, eq⟩ := components fmt s 0 mvec (by cases fmt <;> decide)
    rw [ite_eq_left lt, ite_eq_right norm, finishBits, ite_eq_right (by exact Bool.eq_false_iff.mp no)]
    rw [mv, Nat.mod_eq_of_lt sub] at eq
    exact eq

theorem pack_model (fmt : BinaryFloatFormat) (v : UnpackedFloat) (h : Bounded fmt v) :
    encodeClass fmt (view fmt v) = (finishBits fmt (packed fmt v)).toNat := by
  cases v with
  | notANumber => cases fmt <;> rfl
  | finite s m e hm => exact pack_finite fmt s m e hm h.1 h.2
  | zero s | infinity s => cases fmt <;> cases s <;> rfl

end LeanC.Native.FloatArithmetic
