import LeanC.Native.FloatUnpack

namespace LeanC.Native.FloatArithmetic
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open _root_.Float.Model _root_.Float.Model.UnpackedFloat

private theorem decrease (s : Sign) (m : Nat) (e base : Int) :
    s.apply (decreaseExponent m e base).1 = alignedMantissa (negative s) m e base := by
  change s.apply ↑(m <<< (e - base).toNat) = _
  rw [shifted]
  cases s <;> rfl

private theorem add_finite (fmt : BinaryFloatFormat) (s t : Sign) (m n : Nat) (e f base : Int) :
    Matches fmt (normalize (spec fmt)
      (s.apply (decreaseExponent m e base).1 + t.apply (decreaseExponent n f base).1) base .positive)
      (addFiniteAt fmt (negative s) m e (negative t) n f base) := by
  rw [decrease, decrease]
  exact normalize_sum _ _ _

private theorem sub_finite (fmt : BinaryFloatFormat) (s t : Sign) (m n : Nat) (e f base : Int) :
    Matches fmt (normalize (spec fmt)
      (s.apply (decreaseExponent m e base).1 - t.apply (decreaseExponent n f base).1) base .positive)
      (addFiniteAt fmt (negative s) m e (!negative t) n f base) := by
  have flip (z : Int) : -(t.apply z) = (-t).apply z := by cases t <;> simp [Sign.apply] <;> rfl
  have sign : (!negative t) = negative (-t) := by cases t <;> rfl
  rw [Int.sub_eq_add_neg, flip, sign]
  exact add_finite _ _ _ _ _ _ _ _

private theorem divide_finite (fmt : BinaryFloatFormat) (s t : Sign) (m n : Nat) (e f : Int)
    (p : 0 < m) (q : 0 < n) :
    let v := divCore (spec fmt) m e n f
    Matches fmt (roundWithAccuracy (spec fmt) (s/t) v.1 v.2.1 v.2.2)
      (divideFiniteAt fmt (negative s ^^ negative t) m e n f (quotientExponent fmt m e n f)) := by
  have digits (a : Nat) (z : Int) (h : 0 < a) : totalExponent a z = digitsOf a + z := by
    change _ = (if decide ((a : Int) = 0) then 0 else ((a : Int).natAbs.log2 : Int)+1) + z
    rw [ite_eq_right (show ¬decide ((a : Int) = 0) = true by simp [Nat.ne_of_gt h])]
    rfl
  let base := quotientExponent fmt m e n f
  have exp : min (e - f) ((spec fmt).targetExponent (totalExponent m e - totalExponent n f)) =
      base := by
    rw [digits m e p, digits n f q, Int.min_comm]
    cases fmt <;> rfl
  have sign : (negative s ^^ negative t) = negative (s/t) := by cases s <;> cases t <;> rfl
  dsimp only [divCore]
  rw [exp, sign]
  change Matches _ _ (divideScaled fmt _ ((m : Int) * shiftScale (e-f-base)) n base)
  rw [← shifted]
  unfold divideScaled Model.floorDiv Model.zmod
  rw [floor_nat, mod_nat]
  exact quotient _ _ _ _ _ _ q

variable {fmt : BinaryFloatFormat} {u v : UnpackedFloat} {x y : FloatClass}

theorem add_model (a : Operand fmt u x) (b : Operand fmt v y) :
    Matches fmt (add (spec fmt) u v) (ringClassesFor .x86_64 .sumOp fmt x y) := by
  cases a <;> cases b
  case finite.finite => exact add_finite _ _ _ _ _ _ _ _
  case zero.finite => exact finite_matches _ _ _ _ _ (by assumption) (by assumption) (by assumption)
  case finite.zero => exact finite_matches _ _ _ _ _ (by assumption) (by assumption) (by assumption)
  case zero.zero s t | infinity.infinity s t => cases s <;> cases t <;> exact ⟨trivial, rfl⟩
  all_goals exact ⟨trivial, rfl⟩

theorem sub_model (a : Operand fmt u x) (b : Operand fmt v y) :
    Matches fmt (sub (spec fmt) u v) (ringClassesFor .x86_64 .differenceOp fmt x y) := by
  cases a <;> cases b
  case finite.finite => exact sub_finite _ _ _ _ _ _ _ _
  case zero.finite s t m e p lo hi small => cases t <;> exact finite_matches _ _ _ _ _ lo hi small
  case finite.zero => exact finite_matches _ _ _ _ _ (by assumption) (by assumption) (by assumption)
  case zero.zero s t | infinity.infinity s t => cases s <;> cases t <;> exact ⟨trivial, rfl⟩
  case zero.infinity s t | finite.infinity _ _ _ _ _ _ _ t => cases t <;> exact ⟨trivial, rfl⟩
  all_goals exact ⟨trivial, rfl⟩

theorem mul_model (a : Operand fmt u x) (b : Operand fmt v y) :
    Matches fmt (mul (spec fmt) u v) (ringClassesFor .x86_64 .productOp fmt x y) := by
  cases a <;> cases b
  case finite.finite s m e _ _ _ _ t n f _ _ _ _ =>
    have h := aligned fmt (s*t) (m*n) (e+f)
    rw [Int.natCast_mul] at h
    cases s <;> cases t <;> exact h
  case zero.zero s t | zero.infinity s t | infinity.zero s t | infinity.infinity s t
    | zero.finite s t _ _ _ _ _ _ | infinity.finite s t _ _ _ _ _ _
    | finite.zero s _ _ _ _ _ _ t | finite.infinity s _ _ _ _ _ _ t =>
    cases s <;> cases t <;> exact ⟨trivial, rfl⟩

theorem div_model (a : Operand fmt u x) (b : Operand fmt v y) :
    Matches fmt (div (spec fmt) u v) (divideClassesFor .x86_64 fmt x y) := by
  cases a <;> cases b
  case finite.finite s m e p _ _ _ t n f q _ _ _ => exact divide_finite fmt s t m n e f p q
  case zero.zero s t | zero.infinity s t | infinity.zero s t | infinity.infinity s t
    | zero.finite s t _ _ _ _ _ _ | infinity.finite s t _ _ _ _ _ _
    | finite.zero s _ _ _ _ _ _ t | finite.infinity s _ _ _ _ _ _ t =>
    cases s <;> cases t <;> exact ⟨trivial, rfl⟩

end LeanC.Native.FloatArithmetic
