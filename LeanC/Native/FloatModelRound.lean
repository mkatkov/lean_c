import LeanC.Native.FloatResidual

namespace LeanC.Native.FloatArithmetic
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open _root_.Float.Model _root_.Float.Model.UnpackedFloat
open FloatFields

def spec : BinaryFloatFormat → Format
  | .binary32 => .binary32
  | .binary64 => .binary64

def negative : Sign → Bool
  | .negative => true
  | .positive => false

/-- The arithmetic model defers exponent overflow until packing. -/
def view (fmt : BinaryFloatFormat) : UnpackedFloat → FloatClass
  | .notANumber => defaultClass fmt
  | .zero s => .ieeeZero (negative s)
  | .infinity s => .ieeeInfinity (negative s)
  | .finite s m e _ => fitDyadic fmt (negative s) m e

def Bounded (fmt : BinaryFloatFormat) : UnpackedFloat → Prop
  | .finite _ m e _ => leastExponent fmt ≤ e ∧ m < 2^(spec fmt).mantissaBits
  | _ => True

def Matches (fmt : BinaryFloatFormat) (v : UnpackedFloat) (x : FloatClass) : Prop :=
  Bounded fmt v ∧ view fmt v = x

def count (fmt : BinaryFloatFormat) (m : Nat) (e : Int) :=
  ((spec fmt).targetExponent (totalExponent m e) - e).toNat

theorem exponent (fmt : BinaryFloatFormat) (m : Nat) (e : Int) (hm : 0 < m) :
    (spec fmt).targetExponent (totalExponent m e) = preferredExponent fmt m e := by
  change max ((m.log2 : Int) + 1 + e - (spec fmt).mantissaBits) (spec fmt).minExponent =
    max ((if decide ((m : Int) = 0) then 0 else ((m : Int).natAbs.log2 : Int)+1) + e -
      floatPrecision fmt) (leastExponent fmt)
  rw [ite_eq_right (by simp [Nat.ne_of_gt hm])]
  cases fmt <;> rfl

theorem count_eq (fmt : BinaryFloatFormat) (m : Nat) (e : Int) :
    dropCount fmt m e = (count fmt m e : Int) := by
  change max 0 (preferredExponent fmt m e - e) = _
  unfold count
  by_cases hm : 0 < m
  · rw [exponent _ _ _ hm, Int.ofNat_toNat, Int.max_comm]
  · have eq : m = 0 := by omega
    rw [eq, Int.ofNat_toNat]
    change max 0 (max (0 + e - floatPrecision fmt) (leastExponent fmt) - e) =
      max (max (0 + 1 + e - (spec fmt).mantissaBits) (spec fmt).minExponent - e) 0
    have p : (spec fmt).minExponent = leastExponent fmt := by cases fmt <;> rfl
    have b : ((spec fmt).mantissaBits : Int) = floatPrecision fmt := by cases fmt <;> rfl
    have bound : 1 ≤ floatPrecision fmt := by cases fmt <;> decide
    rw [p, b]
    omega

private theorem shift_bounds (fmt : BinaryFloatFormat) (m : Nat) (e : Int) :
    leastExponent fmt ≤ e + ↑(count fmt m e) ∧ m / 2^count fmt m e < 2^(spec fmt).mantissaBits := by
  have p : (spec fmt).minExponent = leastExponent fmt := by cases fmt <;> rfl
  have h : m.log2 + 1 ≤ (spec fmt).mantissaBits + count fmt m e ∧
      leastExponent fmt ≤ e + ↑(count fmt m e) := by
    unfold count Format.targetExponent totalExponent
    rw [p]
    omega
  refine ⟨h.2, (Nat.div_lt_iff_lt_mul (Nat.pow_pos (by decide))).mpr ?_⟩
  rw [← Nat.pow_add]
  exact Nat.lt_of_lt_of_le Nat.lt_log2_self (Nat.pow_le_pow_right (by decide) h.1)

private theorem finish (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int) :
    let shifted := shiftToTargetExponent (spec fmt) m e .exact
    let out := if h : shifted.1.mantissa = 0 then UnpackedFloat.zero s
      else UnpackedFloat.finite s shifted.1.mantissa shifted.2 (Nat.pos_of_ne_zero h)
    Matches fmt out (normalizeCarry fmt (negative s) m e) := by
  let k := count fmt m e
  let q := m / 2^k
  have bounds := shift_bounds fmt m e
  have sh : (shiftToTargetExponent (spec fmt) m e .exact).1.mantissa = q := shift_mantissa m k
  have fit : normalizeCarry fmt (negative s) m e = fitDyadic fmt (negative s) q (e+k) := by
    unfold normalizeCarry
    rw [count_eq]
    change fitDyadic fmt _ ((m : Int).fdiv (shiftScale k)) _ = _
    rw [scale_nat, floor_nat]
  dsimp only
  rw [fit]
  split
  · next h =>
    rw [sh] at h
    rw [h]
    exact ⟨trivial, rfl⟩
  · exact ⟨⟨bounds.1, sh ▸ bounds.2⟩, by simp only [view, sh]; rfl⟩

theorem round_model (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int) (a : Accuracy) :
    Matches fmt (roundWithAccuracy (spec fmt) s m e a)
      (normalizeCarry fmt (negative s)
        (ExtendedMantissa.ofMantissaAndAccuracy m a >>> count fmt m e).roundedMantissa
        (e + count fmt m e)) :=
  finish fmt s _ _

theorem aligned (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int) :
    Matches fmt (roundWithAccuracy (spec fmt) s m e .exact)
      (roundAligned fmt (negative s) m e) := by
  have h := round_model fmt s m e .exact
  rw [exact_round] at h
  unfold roundAligned
  rw [count_eq]
  exact h

theorem quotient (fmt : BinaryFloatFormat) (s : Sign) (q r n : Nat) (e : Int) (hn : 0 < n) :
    Matches fmt (roundWithAccuracy (spec fmt) s q e (accuracyOfFraction r n))
      (quotientRound fmt (negative s) q r n e) := by
  have h := round_model fmt s q e (accuracyOfFraction r n)
  rw [residual_round _ _ _ _ hn] at h
  unfold quotientRound
  rw [count_eq]
  exact h

theorem shifted (m : Nat) (k : Int) :
    ((m <<< k.toNat : Nat) : Int) = (m : Int) * shiftScale k := by
  rw [Nat.shiftLeft_eq, Int.natCast_mul]
  rfl

private theorem rounded (fmt : BinaryFloatFormat) (s : Sign) (m : Nat) (e : Int) (hm : 0 < m) :
    Matches fmt (round (spec fmt) s m e) (normalizeDyadic fmt (negative s) m e) := by
  have nz : ¬decide ((m : Int) = 0) = true := by simp [Nat.ne_of_gt hm]
  unfold round normalizeDyadic
  rw [exponent fmt m e hm, ite_eq_right nz]
  let t := preferredExponent fmt m e
  change Matches fmt (roundWithAccuracy (spec fmt) s (m <<< (e - t).toNat) (e - ↑(e-t).toNat) .exact)
    (if decide (t < e) then roundAligned fmt _ ((m : Int) * shiftScale (e - t)) t
     else roundAligned fmt _ m e)
  split
  · next h =>
    have sub : e - ↑(e-t).toNat = t := by simp only [decide_eq_true_eq] at h; omega
    rw [sub, ← shifted]
    exact aligned _ _ _ _
  · next h =>
    have zero : (e-t).toNat = 0 := by simp only [decide_eq_true_eq] at h; omega
    rw [zero, Nat.shiftLeft_zero, Int.natCast_zero, Int.sub_zero]
    exact aligned _ _ _ _

theorem normalize_sum (fmt : BinaryFloatFormat) (m e : Int) :
    Matches fmt (normalize (spec fmt) m e .positive) (normalizedSum fmt m e) := by
  change Matches _ _ (normalizeDyadic _ (decide (m < 0)) m.natAbs e)
  unfold normalize
  rw [Int.compare_eq_ite_lt]
  by_cases h : m < 0
  · rw [ite_eq_left h]
    have eq : (-m).toNat = m.natAbs := by omega
    rw [decide_eq_true h, eq]
    exact rounded _ .negative _ _ (by omega)
  · rw [ite_eq_right h, decide_eq_false h]
    by_cases pos : 0 < m
    · rw [ite_eq_left pos]
      have eq : m.toNat = m.natAbs := by omega
      rw [eq]
      exact rounded _ .positive _ _ (by omega)
    · have eq : m = 0 := by omega
      rw [eq]
      exact ⟨trivial, rfl⟩

end LeanC.Native.FloatArithmetic
