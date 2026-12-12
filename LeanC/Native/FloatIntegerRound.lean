import LeanC.Native.FloatEncode

namespace LeanC.Native.FloatRound
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.FloatModel

private theorem spacing (fmt : BinaryFloatFormat) (m : Int) :
    spacingExponent fmt m = (m.natAbs.log2 : Int) + 1 - floatPrecision fmt := rfl

private theorem spaced (fmt : BinaryFloatFormat) {m : Int} (pos : 0 < m) (e : Int)
    (he : 0 ≤ e) : spacingExponent fmt (m * shiftScale e) = spacingExponent fmt m + e := by
  have lg (k : Nat) : (m.natAbs * 2 ^ k).log2 = m.natAbs.log2 + k := by
    induction k with
    | zero => simp
    | succ k ih =>
      have nz : m.natAbs * 2 ^ k ≠ 0 := Nat.ne_of_gt (Nat.mul_pos (by omega) (Nat.pow_pos (by decide)))
      rw [Nat.pow_succ, ← Nat.mul_assoc, Nat.mul_comm _ 2, Nat.log2_two_mul nz, ih]
      omega
  rw [spacing, spacing, Int.natAbs_mul]
  change (((m.natAbs * 2 ^ e.toNat).log2 : Nat) : Int) + 1 - _ = _
  rw [lg]
  omega

private theorem canonical (fmt : BinaryFloatFormat) {m : Int} (pos : 0 < m) :
    spacingExponent fmt m = 0 ↔ fractionSpan fmt ≤ m ∧ m < 2 * fractionSpan fmt := by
  have nz : m.natAbs ≠ 0 := by omega
  rw [spacing]
  cases fmt
  · have l := Nat.le_log2 (k := 23) nz
    have u := Nat.log2_lt (k := 24) nz
    simp only [floatPrecision, fractionSpan]
    omega
  · have l := Nat.le_log2 (k := 52) nz
    have u := Nat.log2_lt (k := 53) nz
    simp only [floatPrecision, fractionSpan]
    omega

private theorem spacing_bounds (fmt : BinaryFloatFormat) {m : Int} (pos : 0 < m)
    (limit : m < 18446744073709551616) :
    leastExponent fmt ≤ spacingExponent fmt m ∧ spacingExponent fmt m + 1 ≤ topExponent fmt := by
  have hi := (Nat.log2_lt (k := 64) (by omega : m.natAbs ≠ 0)).mpr (by omega)
  rw [spacing]
  cases fmt <;> simp only [floatPrecision, leastExponent, topExponent]
  · change -149 ≤ _ ∧ _; omega
  · change -1074 ≤ _ ∧ _; omega

private theorem pref (fmt : BinaryFloatFormat) {m : Int} (pos : 0 < m) {e : Int}
    (lo : leastExponent fmt ≤ spacingExponent fmt m + e) :
    preferredExponent fmt m e = spacingExponent fmt m + e := by
  change max ((digitsOf m + e) - floatPrecision fmt) (leastExponent fmt) = _
  rw [spacing] at lo ⊢
  have dig : digitsOf m = (m.natAbs.log2 : Int) + 1 := by
    unfold digitsOf
    exact ite_eq_right (fun h => (Int.ne_of_gt pos) (of_decide_eq_true h))
  rw [dig, Int.max_eq_left (by omega)]
  omega

private theorem no_drop (fmt : BinaryFloatFormat) {m e : Int} (pos : 0 < m)
    (digits : spacingExponent fmt m = 0) (lo : leastExponent fmt ≤ e) :
    dropCount fmt m e = 0 := by
  change max 0 (preferredExponent fmt m e - e) = 0
  rw [pref fmt pos (by omega), digits, Int.zero_add, Int.sub_self]
  rfl


private theorem fit_exact (fmt : BinaryFloatFormat) (s : Bool) {m e : Int} (pos : 0 < m)
    (hi : e ≤ topExponent fmt) : fitDyadic fmt s m e = .ieeeFinite s m e := by
  unfold fitDyadic
  rw [ite_eq_right (fun h => (Int.ne_of_gt pos) (of_decide_eq_true h)), ite_eq_left (decide_eq_true hi)]

private theorem carry_exact (fmt : BinaryFloatFormat) (s : Bool) {m e : Int}
    (pos : 0 < m) (digits : spacingExponent fmt m = 0)
    (lo : leastExponent fmt ≤ e) (hi : e ≤ topExponent fmt) :
    normalizeCarry fmt s m e = .ieeeFinite s m e := by
  rw [normalizeCarry, no_drop fmt pos digits lo]
  change fitDyadic fmt s (m.fdiv 1) (e + 0) = _
  rw [Int.add_zero, Int.fdiv_eq_ediv_of_nonneg _ (by decide), Int.ediv_one]
  exact fit_exact fmt s pos hi

private theorem aligned_exact (fmt : BinaryFloatFormat) (s : Bool) {m e : Int}
    (pos : 0 < m) (digits : spacingExponent fmt m = 0)
    (lo : leastExponent fmt ≤ e) (hi : e ≤ topExponent fmt) :
    roundAligned fmt s m e = .ieeeFinite s m e := by
  rw [roundAligned, no_drop fmt pos digits lo]
  change normalizeCarry fmt s (roundedQuotient m 1) (e + 0) = _
  rw [round_one, Int.add_zero]
  exact carry_exact fmt s pos digits lo hi

private theorem start (fmt : BinaryFloatFormat) (s : Bool) {m : Int} (pos : 0 < m)
    (lo : leastExponent fmt ≤ spacingExponent fmt m) :
    normalizeDyadic fmt s m 0 =
      if spacingExponent fmt m < 0 then
        roundAligned fmt s (m * shiftScale (-spacingExponent fmt m)) (spacingExponent fmt m)
      else roundAligned fmt s m 0 := by
  have eq := pref fmt pos (e := 0) (by omega)
  rw [Int.add_zero] at eq
  rw [normalizeDyadic, ite_eq_right (fun h => (Int.ne_of_gt pos) (of_decide_eq_true h)), eq]
  change (if decide (spacingExponent fmt m < 0) then
    roundAligned fmt s (m * shiftScale (0 - spacingExponent fmt m)) (spacingExponent fmt m)
    else roundAligned fmt s m 0) = _
  simp only [Int.zero_sub, decide_eq_true_eq]

private theorem normalized_multiple (fmt : BinaryFloatFormat) (s : Bool) {m e : Int}
    (pos : 0 < m) (digits : spacingExponent fmt m = 0) (lo : 0 ≤ e) (hi : e ≤ topExponent fmt) :
    normalizeDyadic fmt s (m * shiftScale e) 0 = .ieeeFinite s m e := by
  have least : leastExponent fmt ≤ 0 := by cases fmt <;> decide
  have posD := scale_pos e
  have posM := Int.mul_pos pos posD
  have spacedM := spaced fmt pos e lo
  rw [digits, Int.zero_add] at spacedM
  have drop : dropCount fmt (m * shiftScale e) 0 = e := by
    change max 0 (preferredExponent fmt (m * shiftScale e) 0 - 0) = e
    rw [pref fmt posM (by omega), spacedM, Int.add_zero, Int.sub_zero, Int.max_eq_right lo]
  have quotient : roundedQuotient (m * shiftScale e) (shiftScale e) = m := by
    let d := shiftScale e
    obtain ⟨hq, hr⟩ := (Int.fdiv_fmod_unique (a := m*d) (q := m) (r := 0) posD).mpr
      ⟨by rw [Int.zero_add, Int.mul_comm], Int.le_refl _, posD⟩
    change nearestQuotient ((m*d).fdiv d) ((m*d).fmod d) d = _
    rw [hq, hr, nearestQuotient]
    exact ite_eq_left (decide_eq_true posD)
  rw [start fmt s posM (by omega), spacedM, ite_eq_right (by omega), roundAligned, drop]
  change normalizeCarry fmt s (roundedQuotient _ _) (0 + e) = _
  rw [quotient, Int.zero_add]
  exact carry_exact fmt s pos digits (by omega) hi

private theorem trunc_exact (s : Bool) (m : Int) {e : Int} (lo : 0 ≤ e) :
    truncateClass (.ieeeFinite s m e) = some (signMagnitude s (m * shiftScale e)) := by
  change some (signMagnitude s (truncatedMagnitude m e)) = _
  unfold truncatedMagnitude
  rw [ite_eq_right (fun h => (Int.not_lt.mpr lo) (of_decide_eq_true h))]


private theorem frac_pos (fmt : BinaryFloatFormat) : 0 < fractionSpan fmt := by
  cases fmt <;> decide

private theorem frac_spacing (fmt : BinaryFloatFormat) : spacingExponent fmt (fractionSpan fmt) = 0 :=
  (canonical fmt (frac_pos fmt)).mpr ⟨Int.le_refl _, by have := frac_pos fmt; omega⟩

private theorem double_spacing (fmt : BinaryFloatFormat) :
    spacingExponent fmt (2 * fractionSpan fmt) = 1 := by
  rw [Int.mul_comm]
  have h := spaced fmt (frac_pos fmt) 1 (by decide)
  rw [frac_spacing] at h
  exact h

private theorem round_bounds (fmt : BinaryFloatFormat) {m e : Int} (pos : 0 < m)
    (space : spacingExponent fmt m = e) (lo : 0 ≤ e) :
    fractionSpan fmt ≤ roundedQuotient m (shiftScale e) ∧
    roundedQuotient m (shiftScale e) ≤ 2 * fractionSpan fmt := by
  let f := fractionSpan fmt
  let d := shiftScale e
  have pf : 0 < f := frac_pos fmt
  have pd : 0 < d := scale_pos e
  have bound : f * d ≤ m ∧ m < (2 * f) * d := by
    have nz : m.natAbs ≠ 0 := by omega
    have hp : 1 ≤ floatPrecision fmt := by cases fmt <;> decide
    rw [spacing] at space
    have log : m.natAbs.log2 = (floatPrecision fmt - 1).toNat + e.toNat := by omega
    have val : f*d = ↑(2 ^ m.natAbs.log2 : Nat) := by
      rw [log, Nat.pow_add, Int.natCast_mul]
      unfold f d
      cases fmt <;> rfl
    rw [Int.mul_assoc, val]
    have low := (Nat.le_log2 nz).mp (Nat.le_refl _)
    have high := Nat.lt_log2_self (n := m.natAbs)
    rw [Nat.pow_succ] at high
    omega
  have hq : f ≤ m.fdiv d ∧ m.fdiv d < 2 * f := by
    rw [Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt pd)]
    exact ⟨(Int.le_ediv_iff_mul_le pd).mpr bound.1, (Int.ediv_lt_iff_lt_mul pd).mpr bound.2⟩
  let q := m.fdiv d
  have step : roundedQuotient m d = q ∨ roundedQuotient m d = q + 1 := by
    change nearestQuotient q _ _ = q ∨ nearestQuotient q _ _ = q + 1
    unfold nearestQuotient
    split
    · exact .inl rfl
    split
    · exact .inr rfl
    split
    · exact .inl rfl
    · exact .inr rfl
  change f ≤ roundedQuotient m d ∧ roundedQuotient m d ≤ 2*f
  unfold q at step
  omega


private theorem carry_overflow (fmt : BinaryFloatFormat) (s : Bool) (e : Int) (lo : 0 ≤ e)
    (hi : e + 1 ≤ topExponent fmt) :
    normalizeCarry fmt s (2 * fractionSpan fmt) e = .ieeeFinite s (fractionSpan fmt) (e+1) := by
  have least : leastExponent fmt ≤ 0 := by cases fmt <;> decide
  have pos : 0 < 2 * fractionSpan fmt := by have := frac_pos fmt; omega
  have drop : dropCount fmt (2 * fractionSpan fmt) e = 1 := by
    change max 0 (preferredExponent fmt (2 * fractionSpan fmt) e - e) = 1
    rw [pref fmt pos (by rw [double_spacing]; omega), double_spacing]
    omega
  rw [normalizeCarry, drop]
  change fitDyadic fmt s ((2 * fractionSpan fmt).fdiv 2) (e+1) = _
  rw [Int.mul_comm, Int.mul_fdiv_cancel _ (by decide : (2 : Int) ≠ 0)]
  exact fit_exact fmt s (frac_pos fmt) hi

private theorem large (fmt : BinaryFloatFormat) (s : Bool) {m : Int} (pos : 0 < m)
    (limit : m < 18446744073709551616) (wide : 0 < spacingExponent fmt m) :
    ∃ p t, 0 < p ∧ spacingExponent fmt p = 0 ∧ 0 ≤ t ∧ t ≤ topExponent fmt ∧
      roundInteger fmt m = p * shiftScale t ∧
      normalizeDyadic fmt s m 0 = .ieeeFinite s p t := by
  let e := spacingExponent fmt m
  let q := roundedQuotient m (shiftScale e)
  have ⟨lo, hi⟩ := spacing_bounds fmt pos limit
  have pow : 0 < e := wide
  have rounded : roundInteger fmt m = q * shiftScale e := by
    unfold roundInteger
    exact ite_eq_right (fun h => Int.not_le.mpr wide (of_decide_eq_true h))
  have drop : dropCount fmt m 0 = e := by
    change max 0 (preferredExponent fmt m 0 - 0) = e
    rw [pref fmt pos (by omega), Int.add_zero, Int.sub_zero, Int.max_eq_right (Int.le_of_lt wide)]
  have normalized : normalizeDyadic fmt s m 0 = normalizeCarry fmt s q e := by
    rw [start fmt s pos lo, ite_eq_right (by omega), roundAligned, drop]
    change normalizeCarry fmt s q (0 + e) = _
    rw [Int.zero_add]
  obtain ⟨l, u⟩ := round_bounds fmt pos (e := e) rfl (Int.le_of_lt pow)
  change fractionSpan fmt ≤ q at l
  change q ≤ 2 * fractionSpan fmt at u
  have fp := frac_pos fmt
  by_cases over : q = 2 * fractionSpan fmt
  · refine ⟨fractionSpan fmt, e+1, fp, frac_spacing fmt, by omega, hi, ?_, ?_⟩
    · have scale : shiftScale (e+1) = 2 * shiftScale e := by
        change (↑(2 ^ (e+1).toNat : Nat) : Int) = 2 * ↑(2 ^ e.toNat : Nat)
        rw [show (e+1).toNat = e.toNat + 1 by omega, Nat.pow_succ, Nat.mul_comm, Int.natCast_mul]
        rfl
      rw [rounded, over, scale, Int.mul_comm 2 (fractionSpan fmt), Int.mul_assoc]
    · rw [normalized, over]
      exact carry_overflow fmt s _ (Int.le_of_lt pow) hi
  · have qpos : 0 < q := by omega
    have digits := (canonical fmt qpos).mpr ⟨l, by omega⟩
    refine ⟨q, e, qpos, digits, by omega, by omega, rounded, ?_⟩
    rw [normalized]
    exact carry_exact fmt s qpos digits lo (by omega)

private theorem small (fmt : BinaryFloatFormat) (s : Bool) {m : Int} (pos : 0 < m)
    (limit : m < 18446744073709551616) (fits : spacingExponent fmt m ≤ 0) :
    truncateClass (normalizeDyadic fmt s m 0) = some (signMagnitude s m) := by
  have ⟨lo, hi⟩ := spacing_bounds fmt pos limit
  rw [start fmt s pos lo]
  split
  next neg =>
    have p := Int.mul_pos pos (scale_pos (-spacingExponent fmt m))
    have digits := spaced fmt pos (-spacingExponent fmt m) (by omega)
    rw [Int.add_right_neg] at digits
    rw [aligned_exact fmt s p digits lo (by omega)]
    change some (signMagnitude s (truncatedMagnitude _ _)) = _
    unfold truncatedMagnitude
    rw [ite_eq_left (decide_eq_true neg)]
    change some (signMagnitude s ((m * shiftScale (-spacingExponent fmt m)).fdiv
      (shiftScale (-spacingExponent fmt m)))) = _
    rw [Int.mul_fdiv_cancel _ (Int.ne_of_gt (scale_pos _))]
  next =>
    have eq : spacingExponent fmt m = 0 := by omega
    rw [aligned_exact fmt s pos eq (by omega) (by omega), trunc_exact s _ (by decide),
      show shiftScale 0 = 1 by rfl, Int.mul_one]


private theorem magnitude (fmt : BinaryFloatFormat) (s : Bool) {m : Int} (pos : 0 < m)
    (limit : m < 18446744073709551616) :
    0 < roundInteger fmt m ∧
    normalizeDyadic fmt s m 0 = normalizeDyadic fmt s (roundInteger fmt m) 0 ∧
    truncateClass (normalizeDyadic fmt s m 0) = some (signMagnitude s (roundInteger fmt m)) := by
  by_cases fits : spacingExponent fmt m ≤ 0
  · have eq : roundInteger fmt m = m := by
      unfold roundInteger
      exact ite_eq_left (decide_eq_true fits)
    rw [eq]
    exact ⟨pos, rfl, small fmt s pos limit fits⟩
  obtain ⟨p, t, hp, digits, lo, hi, rounded, norm⟩ := large fmt s pos limit (Int.not_le.mp fits)
  rw [rounded, norm, normalized_multiple fmt s hp digits lo hi, trunc_exact _ _ lo]
  exact ⟨Int.mul_pos hp (scale_pos t), rfl, rfl⟩

private theorem opposite (q r d : Int) :
    nearestQuotient (-q-1) (d-r) d = -nearestQuotient q r d := by
  change (if decide (d-r+(d-r) < d) then -q-1 else if decide (d < d-r+(d-r)) then -q-1+1
    else if decide ((-q-1).fmod 2 = 0) then -q-1 else -q-1+1) =
    -(if decide (r+r < d) then q else if decide (d < r+r) then q+1
      else if decide (q.fmod 2 = 0) then q else q+1)
  simp only [decide_eq_true_eq, Int.fmod_eq_emod_of_nonneg _ (by decide : (0 : Int) ≤ 2)]
  split <;> split <;> repeat' first | omega | split

private theorem quotient_neg (m d : Int) (pos : 0 < d) :
    roundedQuotient (-m) d = -roundedQuotient m d := by
  let q := m.fdiv d
  let r := m.fmod d
  have eq : r + d*q = m := Int.fmod_add_mul_fdiv m d
  have lo : 0 ≤ r := Int.fmod_nonneg_of_pos _ pos
  have hi : r < d := Int.fmod_lt_of_pos _ pos
  change nearestQuotient ((-m).fdiv d) ((-m).fmod d) d = -nearestQuotient q r d
  by_cases zero : r = 0
  · obtain ⟨a, b⟩ := (Int.fdiv_fmod_unique (a := -m) (q := -q) (r := 0) pos).mpr
      ⟨by rw [Int.mul_neg]; omega, by omega, pos⟩
    rw [a, b, zero]
    have exactZero (x : Int) : nearestQuotient x 0 d = x := by
      unfold nearestQuotient
      exact ite_eq_left (decide_eq_true pos)
    rw [exactZero, exactZero]
  obtain ⟨a, b⟩ := (Int.fdiv_fmod_unique (a := -m) (q := -q-1) (r := d-r) pos).mpr
    ⟨by rw [Int.mul_sub, Int.mul_neg, Int.mul_one]; omega, by omega, by omega⟩
  rw [a, b]
  exact opposite q r d

theorem round_neg (fmt : BinaryFloatFormat) (m : Int) :
    roundInteger fmt (-m) = -roundInteger fmt m := by
  have eq : spacingExponent fmt (-m) = spacingExponent fmt m := by
    rw [spacing, spacing, Int.natAbs_neg]
  unfold roundInteger
  rw [eq]
  split
  · rfl
  let d := shiftScale (spacingExponent fmt m)
  change roundedQuotient (-m) d * d = -(roundedQuotient m d * d)
  rw [quotient_neg _ d (scale_pos _), Int.neg_mul]

theorem integer_round (fmt : BinaryFloatFormat) (z : Int)
    (limit : z.natAbs < 18446744073709551616) :
    let result := normalizeDyadic fmt (decide (z < 0)) z.natAbs 0
    observationClass fmt (integerObservation fmt z) = result ∧
    truncateClass result = some (roundInteger fmt z) := by
  dsimp only
  by_cases zero : z = 0
  · subst z; cases fmt <;> exact ⟨rfl, rfl⟩
  have pos : (0 : Int) < z.natAbs := by omega
  obtain ⟨gt, norm, trunc⟩ := magnitude fmt (decide (z < 0)) pos (by omega)
  have eq : signMagnitude (decide (z < 0)) (roundInteger fmt z.natAbs) = roundInteger fmt z := by
    by_cases neg : z < 0
    · rw [show (z.natAbs : Int) = -z by omega, round_neg, decide_eq_true neg]
      exact Int.neg_neg _
    · rw [Int.natAbs_of_nonneg (by omega), decide_eq_false neg]
      rfl
  refine ⟨?_, trunc.trans (congrArg some eq)⟩
  have nz : roundInteger fmt z ≠ 0 := by
    rw [← eq]
    cases decide (z < 0)
    · exact Int.ne_of_gt gt
    · exact Int.ne_of_lt (Int.neg_neg_of_pos gt)
  change (if decide (roundInteger fmt z = 0) then _ else
    normalizeDyadic fmt (decide (roundInteger fmt z < 0)) (roundInteger fmt z).natAbs 0) = _
  rw [decide_eq_false nz, norm, ← eq]
  cases decide (z < 0)
  · change normalizeDyadic fmt (decide (roundInteger fmt z.natAbs < 0))
      (roundInteger fmt z.natAbs).natAbs 0 = _
    rw [decide_eq_false (by omega : ¬roundInteger fmt z.natAbs < 0), Int.natAbs_of_nonneg (by omega)]
  · change normalizeDyadic fmt (decide (-roundInteger fmt z.natAbs < 0))
      (-roundInteger fmt z.natAbs).natAbs 0 = _
    rw [decide_eq_true (by omega : -roundInteger fmt z.natAbs < 0), Int.natAbs_neg,
      Int.natAbs_of_nonneg (by omega)]

end LeanC.Native.FloatRound
