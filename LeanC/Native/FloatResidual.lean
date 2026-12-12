import LeanC.Native.FloatBinaryNaN

/- CompCert4Lean uses the Lean IEEE model for arithmetic. Relate the
model's two residual bits to LeanC's integer quotient and remainder. -/
namespace LeanC.Native.FloatArithmetic
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open _root_.Float.Model _root_.Float.Model.UnpackedFloat
open ExtendedMantissa

theorem shift_succ (em : ExtendedMantissa) (k : Nat) :
    (em >>> (k+1)) = (em >>> k).shiftRightOne := by
  change Nat.repeat shiftRightOne (k+1) em = shiftRightOne (Nat.repeat shiftRightOne k em)
  rw [Nat.repeat]

private theorem shift_inv (em : ExtendedMantissa) (k : Nat) :
    (em >>> k).mantissa = em.mantissa / 2^k ∧
    (((em >>> k).roundBit || (em >>> k).stickyBit) = false ↔
      em.mantissa % 2^k = 0 ∧ (em.roundBit || em.stickyBit) = false) := by
  induction k with
  | zero =>
    have eq : em >>> 0 = em := by
      change Nat.repeat shiftRightOne 0 em = em
      rw [Nat.repeat]
    simp [eq, Nat.mod_one]
  | succ k ih =>
    rw [shift_succ, Nat.pow_succ]
    refine ⟨by simp only [shiftRightOne, ih.1, Nat.div_div_eq_div_mul], ?_⟩
    change ((em >>> k).mantissa % 2 != 0 || ((em >>> k).roundBit || (em >>> k).stickyBit)) = false ↔ _
    rw [ih.1, Bool.or_eq_false_iff, ih.2, Nat.mod_mul (a := 2^k)]
    simp [Nat.add_eq_zero_iff, Nat.mul_eq_zero, and_assoc, and_comm]

theorem shift_mantissa (m k : Nat) :
    (ofMantissaAndAccuracy m .exact >>> k).mantissa = m / 2^k :=
  (shift_inv _ _).1

private theorem no_shift (m r n : Nat) (hn : 0 < n) :
    ((ofMantissaAndAccuracy m (accuracyOfFraction r n) >>> 0).roundedMantissa : Int) =
      nearestQuotient m r n := by
  change ((Nat.repeat shiftRightOne 0 _).roundedMantissa : Int) = _
  rw [Nat.repeat]
  change _ = if decide ((r : Int) + r < n) then (m : Int) else
    if decide ((n : Int) < (r : Int) + r) then (m : Int)+1 else
    if decide ((m : Int).fmod 2 = 0) then (m : Int) else (m : Int)+1
  simp only [accuracyOfFraction, Nat.compare_eq_ite_lt, Int.fmod_eq_emod_of_nonneg _ (by decide : (0:Int) ≤ 2),
    decide_eq_true_eq]
  repeat' first | split | rfl | omega
  all_goals change ((m + m % 2 : Nat) : Int) = _ <;> omega

private theorem rounded_one (em : ExtendedMantissa) :
    em.shiftRightOne.roundedMantissa =
      if em.mantissa % 2 = 0 then em.mantissa / 2 else
      if (em.roundBit || em.stickyBit) = false then em.mantissa / 2 + em.mantissa / 2 % 2
      else em.mantissa / 2 + 1 := by
  cases em with
  | mk m rb sb =>
    have h : m % 2 = 0 ∨ m % 2 = 1 := by omega
    rcases h with h|h <;> cases rb <;> cases sb <;>
      simp [shiftRightOne, roundedMantissa, accuracy, Accuracy.roundToNearestEven, h]

private theorem shift_round (m r n k : Nat) :
    (ofMantissaAndAccuracy m (accuracyOfFraction r n) >>> (k+1)).roundedMantissa =
      let q := m / 2^k
      if q % 2 = 0 then q / 2 else
      if m % 2^k = 0 ∧ r = 0 then q / 2 + q / 2 % 2 else q / 2 + 1 := by
  rw [shift_succ, rounded_one]
  let em := ofMantissaAndAccuracy m (accuracyOfFraction r n)
  have init : em.mantissa = m ∧ ((em.roundBit || em.stickyBit) = false ↔ r = 0) := by
    unfold em accuracyOfFraction
    split
    · simp_all [ofMantissaAndAccuracy]
    · cases compare (2*r) n <;> simp_all [ofMantissaAndAccuracy]
  obtain ⟨mant, residual⟩ := shift_inv em k
  rw [init.1] at mant residual
  rw [init.2] at residual
  simp only [em] at mant residual
  simp only [mant, residual]

theorem scale_nat (n : Nat) : shiftScale n = ((2^n : Nat) : Int) := by
  change ((2^(n : Int).toNat : Nat) : Int) = _
  rw [Int.toNat_natCast]

theorem floor_nat (m d : Nat) : (m : Int).fdiv d = ↑(m/d) := by
  rw [Int.fdiv_eq_ediv_of_nonneg _ (Int.natCast_nonneg d), Int.natCast_ediv]

theorem mod_nat (m d : Nat) : (m : Int).fmod d = ↑(m%d) := by
  rw [Int.fmod_eq_emod_of_nonneg _ (Int.natCast_nonneg d), Int.natCast_emod]

/-- The last discarded bit determines the half-way threshold. Every
earlier discarded bit and the original remainder contribute to stickiness. -/
theorem residual_round (m r n k : Nat) (hn : 0 < n) :
    ((ofMantissaAndAccuracy m (accuracyOfFraction r n) >>> k).roundedMantissa : Int) =
      chooseQuotient m r n k := by
  cases k with
  | zero => exact no_shift m r n hn
  | succ k =>
    rw [shift_round]
    have nz : (k.succ : Int) ≠ 0 := by omega
    unfold chooseQuotient
    rw [ite_eq_right (show ¬decide ((k.succ : Int) = 0) = true from fun h => nz (of_decide_eq_true h)), scale_nat]
    let d := 2^k
    let q := m/d
    change _ = if decide ((r : Int) = 0) then
      roundedQuotient m ((d*2 : Nat) : Int) else stickyQuotient m ((d*2 : Nat) : Int)
    unfold roundedQuotient stickyQuotient
    unfold Model.floorDiv Model.zmod
    rw [floor_nat, mod_nat, ← Nat.div_div_eq_div_mul, Nat.mod_mul (a := d)]
    change ↑(if q % 2 = 0 then q / 2 else
      if m % d = 0 ∧ r = 0 then q / 2 + q / 2 % 2 else q / 2 + 1) =
      if decide ((r : Int) = 0) then
        nearestQuotient (q/2 : Nat) (m % d + d * (q % 2) : Nat) (d*2 : Nat) else
        if decide ((2:Int) * ↑(m % d + d * (q % 2)) < ↑(d*2 : Nat)) then ↑(q/2 : Nat) else ↑(q/2 : Nat)+1
    have bound : m % d < d := Nat.mod_lt _ (Nat.pow_pos (by decide))
    have bit : q % 2 = 0 ∨ q % 2 = 1 := by omega
    have nearest_eq (x y z : Int) : nearestQuotient x y z =
        if decide (y+y < z) then x else if decide (z < y+y) then x+1 else
        if decide (x.fmod 2 = 0) then x else x+1 := rfl
    rw [nearest_eq]
    rw [Int.fmod_eq_emod_of_nonneg _ (by decide : (0:Int) ≤ 2)]
    rcases bit with bit|bit <;> simp only [bit, Nat.mul_zero, Nat.mul_one, Nat.add_zero, decide_eq_true_eq, ite_true, ite_false, Nat.one_ne_zero]
    all_goals repeat' first | split | rfl | omega

theorem exact_round (m k : Nat) :
    ((ofMantissaAndAccuracy m .exact >>> k).roundedMantissa : Int) =
      roundedQuotient m (shiftScale k) := by
  have h := residual_round m 0 1 k (by decide)
  change ((ofMantissaAndAccuracy m .exact >>> k).roundedMantissa : Int) = chooseQuotient m 0 1 k at h
  cases k with
  | succ k => exact h
  | zero =>
    rw [h]
    change nearestQuotient m 0 1 = roundedQuotient m 1
    unfold roundedQuotient Model.floorDiv Model.zmod
    rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide : (0:Int) ≤ 1),
      Int.fmod_eq_emod_of_nonneg _ (by decide : (0:Int) ≤ 1), Int.ediv_one, Int.emod_one]

end LeanC.Native.FloatArithmetic
