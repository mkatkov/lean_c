import LeanC.Native.FloatDecode

namespace LeanC.Native.FloatRound
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq
open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Lib.Floats.Model.Rocq.Coq.Floats.SpecFloat (posSucc zsub shiftPos)

abbrev precision (fmt : BinaryFloatFormat) := Bits.prec (mantissaWidth fmt)
abbrev emax (fmt : BinaryFloatFormat) := Bits.emax (exponentWidth fmt)

instance precision_positive (fmt : BinaryFloatFormat) : Core.FLX.Prec_gt_0 (precision fmt) := by
  change (0 : Int) < intOfZ (precision fmt)
  cases fmt <;> decide

instance prec_lt_emax (fmt : BinaryFloatFormat) :
    BinarySingleNaN.Prec_lt_emax (precision fmt) (emax fmt) := by
  constructor
  change intOfZ (precision fmt) < intOfZ (emax fmt)
  cases fmt <;> decide

instance normalization (fmt : BinaryFloatFormat) :
    Binary.BinaryNormalizeCertificate (precision fmt) (emax fmt) := by
  cases fmt
  · exact Binary.binary32_normalize_certificate_proof
  · exact Binary.binary64_normalize_certificate_proof

private theorem digits_pos (p : positive) :
    posToNat (Core.Digits.digits2_pos p) = (posToNat p).log2 + 1 := by
  induction p with
  | xH => rfl
  | xO p ih =>
    change posToNat (posSucc (Core.Digits.digits2_pos p)) = Nat.log2 (2 * posToNat p) + 1
    rw [PArith.BinPos.Pos.posToNat_succ, ih, Nat.log2_two_mul (Nat.ne_of_gt (posToNat_positive p))]
  | xI p ih =>
    change posToNat (posSucc (Core.Digits.digits2_pos p)) = Nat.log2 (2 * posToNat p + 1) + 1
    have pos := posToNat_positive p
    rw [PArith.BinPos.Pos.posToNat_succ, ih, Nat.log2_def (2 * posToNat p + 1),
      ite_eq_left (by omega), show (2 * posToNat p + 1) / 2 = posToNat p by omega]

private theorem digit_count (m : Z) :
    intOfZ (Core.Digits.Zdigits2 m) = digitsOf (intOfZ m) := by
  cases m with
  | Z0 => rfl
  | Zpos p | Zneg p =>
    change (posToNat (Core.Digits.digits2_pos p) : Int) =
      if decide (intOfZ _ = 0) then 0 else ((intOfZ _).natAbs.log2 : Int) + 1
    rw [digits_pos]
    have pos := posToNat_positive p
    simp [intOfZ, Nat.ne_of_gt pos]

private theorem exp_eq (fmt : BinaryFloatFormat) (m e : Z) :
    BinarySingleNaN.fexp0 (precision fmt) (emax fmt)
      (Bits.Zadd (Core.Digits.Zdigits2 m) e) =
        zOfInt (preferredExponent fmt (intOfZ m) (intOfZ e)) := by
  let x := intOfZ (Core.Digits.Zdigits2 m) + intOfZ e
  have pr : intOfZ (precision fmt) = floatPrecision fmt := by cases fmt <;> rfl
  have lo : Bits.emin (mantissaWidth fmt) (exponentWidth fmt) = zOfInt (leastExponent fmt) := by
    cases fmt <;> rfl
  change (if intOfZ (zOfInt (intOfZ (zOfInt x) - intOfZ (precision fmt))) ≤
        intOfZ (Bits.emin (mantissaWidth fmt) (exponentWidth fmt)) then
        Bits.emin (mantissaWidth fmt) (exponentWidth fmt)
      else zOfInt (intOfZ (zOfInt x) - intOfZ (precision fmt))) = _
  rw [lo, intOfZ_zOfInt, intOfZ_zOfInt, intOfZ_zOfInt, pr]
  unfold x
  rw [digit_count]
  change (if _ then _ else _) = zOfInt (max (digitsOf (intOfZ m) + intOfZ e -
    floatPrecision fmt) (leastExponent fmt))
  split
  · rw [Int.max_eq_right (by omega)]
  · rw [Int.max_eq_left (by omega)]

private theorem zdiv (m d : Int) (pos : 0 < d) :
    Bits.Zdiv (zOfInt m) (zOfInt d) = zOfInt (m.fdiv d) := by
  change zOfInt (if intOfZ (zOfInt d) = 0 then 0
    else if 0 < intOfZ (zOfInt d) then intOfZ (zOfInt m) / intOfZ (zOfInt d) else _) = _
  simp only [intOfZ_zOfInt, Int.ne_of_gt pos, pos, ite_true, ite_false,
    Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt pos)]

private theorem zmod (m d : Int) (pos : 0 < d) :
    Bits.Zmod (zOfInt m) (zOfInt d) = zOfInt (m.fmod d) := by
  change zOfInt (if intOfZ (zOfInt d) = 0 then intOfZ (zOfInt m)
    else if 0 < intOfZ (zOfInt d) then intOfZ (zOfInt m) % intOfZ (zOfInt d) else _) = _
  simp only [intOfZ_zOfInt, Int.ne_of_gt pos, pos, ite_true, ite_false,
    Int.fmod_eq_emod_of_nonneg _ (Int.le_of_lt pos)]

private theorem pow_shift {k : Int} (pos : 0 < k) :
    Bits.Zpower Bits.Ztwo (zOfInt k) = zOfInt (shiftScale k) := by
  change (if intOfZ (zOfInt k) < 0 then _ else zOfInt ((2 : Int) ^ (intOfZ (zOfInt k)).toNat)) =
    zOfInt ((↑((2 : Nat) ^ k.toNat)) : Int)
  rw [intOfZ_zOfInt, ite_eq_right (by omega), Int.natCast_pow]
  rfl


private theorem even_eq {z : Int} (lo : 0 ≤ z) :
    BinarySingleNaN.Zeven (zOfInt z) = decide (z.fmod 2 = 0) := by
  change decide ((intOfZ (zOfInt z)).natAbs % 2 = 0) = _
  rw [intOfZ_zOfInt, Int.fmod_eq_emod_of_nonneg _ (by decide)]
  apply decide_eq_decide.mpr
  have eq : ((z.natAbs % 2 : Nat) : Int) = z % 2 := by
    rw [Int.natCast_emod, Int.natAbs_of_nonneg lo]
    rfl
  omega

private theorem even_power {k : Int} (pos : 0 < k) :
    Calc.Bracket.Zeven (zOfInt (shiftScale k)) = true := by
  change BinarySingleNaN.Zeven _ = true
  rw [even_eq (Int.le_of_lt (scale_pos _))]
  apply decide_eq_true
  rw [Int.fmod_eq_emod_of_nonneg _ (by decide)]
  change (↑(2 ^ k.toNat : Nat) : Int) % 2 = 0
  rw [Int.natCast_pow, show k.toNat = (k.toNat - 1) + 1 by omega, Int.pow_succ]
  exact Int.mul_emod_left _ _

private theorem compare_half (r d : Int) :
    Calc.Bracket.Zcompare (Calc.Bracket.Zmul Calc.Bracket.Ztwo (zOfInt r)) (zOfInt d) =
      (if r + r < d then .Lt else if r + r = d then .Eq else .Gt) := by
  let t := intOfZ (zOfInt (2 * intOfZ (zOfInt r)))
  change (if t < intOfZ (zOfInt d) then _ else if t = intOfZ (zOfInt d) then _ else _) = _
  unfold t
  rw [intOfZ_zOfInt, intOfZ_zOfInt, intOfZ_zOfInt, Int.two_mul]

private theorem nearest (s : Bool) (q r k : Int) (hq : 0 ≤ q) (hk : 0 < k) :
    BinarySingleNaN.choice_mode .mode_NE s (zOfInt q)
      (Calc.Bracket.new_location (zOfInt (shiftScale k)) (zOfInt r) .loc_Exact) =
      zOfInt (nearestQuotient q r (shiftScale k)) := by
  let d := shiftScale k
  have pos : 0 < d := scale_pos k
  have zero : Calc.Bracket.Zeq_bool (zOfInt r) Calc.Bracket.Z0 = decide (r = 0) := by
    apply decide_eq_decide.mpr
    exact ⟨fun eq => by simpa only [intOfZ_zOfInt, show intOfZ Calc.Bracket.Z0 = 0 by rfl] using congrArg intOfZ eq, fun eq => by subst r; rfl⟩
  have inc : Calc.Round.Zadd (zOfInt q) Calc.Round.Zone = zOfInt (q+1) := by
    change zOfInt (intOfZ (zOfInt q) + 1) = _
    rw [intOfZ_zOfInt]
  rw [Calc.Bracket.new_location, even_power hk, ite_eq_left rfl, Calc.Bracket.new_location_even,
    zero, compare_half, BinarySingleNaN.choice_mode]
  rw [even_eq hq]
  change Calc.Round.cond_incr _ _ =
    zOfInt (if decide (r+r < d) then q else if decide (d < r+r) then q+1
      else if decide (q.fmod 2 = 0) then q else q+1)
  by_cases z : r = 0
  · rw [ite_eq_left (decide_eq_true z), ite_eq_left (decide_eq_true (by omega : r+r < d))]
    rfl
  rw [ite_eq_right (show ¬decide (r = 0) = true by simpa using z)]
  by_cases lt : r+r < d
  · rw [ite_eq_left lt, ite_eq_left (decide_eq_true lt)]
    rfl
  rw [ite_eq_right lt, ite_eq_right (show ¬decide (r+r < d) = true by simpa using lt)]
  by_cases eq : r+r = d
  · rw [ite_eq_left eq, ite_eq_right (show ¬decide (d < r+r) = true by simp [eq])]
    cases decide (q.fmod 2 = 0) <;> first | exact inc | rfl
  rw [ite_eq_right eq, ite_eq_left (decide_eq_true (by omega : d < r+r))]
  exact inc

theorem round_one (m : Int) : roundedQuotient m 1 = m := by
  change nearestQuotient (m.fdiv 1) (m.fmod 1) 1 = _
  rw [Int.fdiv_eq_ediv_of_nonneg _ (by decide), Int.fmod_eq_emod_of_nonneg _ (by decide),
    Int.ediv_one, Int.emod_one]
  rfl


/-- CompCert's exact, below-half, halfway and above-half cases give the same
integer as the LeanC nearest-even formula. The exponent records the shift. -/
theorem shrink (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) (nonneg : 0 ≤ m) :
    let k := dropCount fmt m e
    let r := BinarySingleNaN.shr_fexp (prec := precision fmt) (emax := emax fmt)
      (zOfInt m) (zOfInt e) .loc_Exact
    (BinarySingleNaN.shr_m r.1) = zOfInt (m.fdiv (shiftScale k)) ∧ r.2 = zOfInt (e + k) ∧
    BinarySingleNaN.choice_mode .mode_NE s (BinarySingleNaN.shr_m r.1) (BinarySingleNaN.loc_of_shr_record r.1) =
      zOfInt (roundedQuotient m (shiftScale k)) := by
  have nn : BinarySingleNaN.Zle BinarySingleNaN.Z0 (zOfInt m) := by
    change 0 ≤ intOfZ (zOfInt m)
    rwa [intOfZ_zOfInt]
  dsimp only
  rw [BinarySingleNaN.shr_fexp_truncate _ _ _ nn]
  let d := preferredExponent fmt m e - e
  have diff :
      Calc.Round.Zsub (BinarySingleNaN.fexp (prec := precision fmt) (emax := emax fmt)
        (Calc.Round.Zadd (Calc.Round.Zdigits BinarySingleNaN.radix2 (zOfInt m)) (zOfInt e)))
        (zOfInt e) = zOfInt d := by
    change Bits.Zsub (BinarySingleNaN.fexp0 (precision fmt) (emax fmt)
      (Bits.Zadd (Core.Digits.Zdigits Core.Digits.radix2 (zOfInt m)) (zOfInt e))) _ = _
    rw [← Core.Digits.Zdigits2_Zdigits, exp_eq, intOfZ_zOfInt, intOfZ_zOfInt]
    change zOfInt (intOfZ (zOfInt _) - intOfZ (zOfInt _)) = _
    rw [intOfZ_zOfInt, intOfZ_zOfInt]
  have cond : Calc.Round.Zlt_bool Calc.Round.Z0 (zOfInt d) = true ↔ 0 < d := by
    change (if 0 < intOfZ (zOfInt d) then true else false) = true ↔ _
    rw [intOfZ_zOfInt]
    split <;> simp_all
  unfold BinarySingleNaN.truncate Calc.Round.truncate
  dsimp only
  rw [diff]
  by_cases pos : 0 < d
  · have count : dropCount fmt m e = d := Int.max_eq_right (Int.le_of_lt pos)
    rw [ite_eq_left (cond.mpr pos), count]
    have parts : Calc.Round.truncate_aux BinarySingleNaN.radix2
        ((zOfInt m, zOfInt e), .loc_Exact) (zOfInt d) =
        ((zOfInt (m.fdiv (shiftScale d)), zOfInt (e + d)),
          Calc.Bracket.new_location (zOfInt (shiftScale d))
            (zOfInt (m.fmod (shiftScale d))) .loc_Exact) := by
      change ((Bits.Zdiv (zOfInt m) (Bits.Zpower Bits.Ztwo (zOfInt d)),
        zOfInt (intOfZ (zOfInt e) + intOfZ (zOfInt d))),
        Calc.Bracket.new_location (Bits.Zpower Bits.Ztwo (zOfInt d))
          (Bits.Zmod (zOfInt m) (Bits.Zpower Bits.Ztwo (zOfInt d))) .loc_Exact) = _
      rw [pow_shift pos, zdiv _ _ (scale_pos d), zmod _ _ (scale_pos d),
        intOfZ_zOfInt, intOfZ_zOfInt]
    rw [parts]
    dsimp only
    rw [BinarySingleNaN.shr_m_shr_record_of_loc, BinarySingleNaN.loc_of_shr_record_of_loc]
    exact ⟨rfl, rfl, nearest _ _ _ _ (Int.fdiv_nonneg nonneg (Int.le_of_lt (scale_pos _))) pos⟩
  · have count : dropCount fmt m e = 0 := Int.max_eq_left (Int.not_lt.mp pos)
    rw [ite_eq_right (mt cond.mp pos), count, show shiftScale 0 = 1 by rfl,
      round_one, Int.add_zero, Int.fdiv_eq_ediv_of_nonneg _ (by decide), Int.ediv_one]
    exact ⟨rfl, rfl, rfl⟩


theorem rounded_nonneg {m d : Int} (lo : 0 ≤ m) (pos : 0 < d) : 0 ≤ roundedQuotient m d := by
  have h := Int.fdiv_nonneg lo (Int.le_of_lt pos)
  change 0 ≤ nearestQuotient (m.fdiv d) _ _
  unfold nearestQuotient
  split
  · exact h
  split
  · exact Int.le_add_one h
  split <;> first | exact h | exact Int.le_add_one h

private def singleClass {p mx : Z} : BinarySingleNaN.binary_float p mx → Option FloatClass
  | .B754_finite s m e => some (.ieeeFinite s (posToNat m) (intOfZ e))
  | .B754_infinity s => some (.ieeeInfinity s)
  | .B754_zero s => some (.ieeeZero s)
  | .B754_nan => none

private def specClass (fmt : BinaryFloatFormat) (x : BinarySingleNaN.spec_float) :=
  singleClass (BinarySingleNaN.SF2B (prec := precision fmt) (emax := emax fmt) x)

private theorem fit (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) (lo : 0 ≤ m) :
    specClass fmt (match zOfInt m with
      | .Z0 => .S754_zero s
      | .Zpos p => BinarySingleNaN.binary_fit_aux (prec := precision fmt) (emax := emax fmt)
          .mode_NE s p (zOfInt e)
      | .Zneg _ => .S754_nan) = some (fitDyadic fmt s m e) := by
  by_cases zero : m = 0
  · subst m; rfl
  obtain ⟨p, hp, value⟩ := z_as_pos (x := m) (by omega)
  rw [hp]
  have cond : BinarySingleNaN.Zle_bool (zOfInt e)
      (Bits.Zsub (emax fmt) (precision fmt)) = decide (e ≤ topExponent fmt) := by
    change (if intOfZ (zOfInt e) ≤ intOfZ (Bits.Zsub (emax fmt) (precision fmt)) then true else false) = _
    rw [intOfZ_zOfInt, show intOfZ (Bits.Zsub (emax fmt) (precision fmt)) = topExponent fmt by
      cases fmt <;> rfl]
    simp
  change specClass fmt (BinarySingleNaN.binary_fit_aux _ _ _ _) =
    some (if decide (m = 0) then .ieeeZero s else if decide (e ≤ topExponent fmt) then
      .ieeeFinite s m e else .ieeeInfinity s)
  rw [BinarySingleNaN.binary_fit_aux, cond, decide_eq_false zero]
  cases decide (e ≤ topExponent fmt)
  · rfl
  · change some (FloatClass.ieeeFinite s (posToNat p) (intOfZ (zOfInt e))) = some (.ieeeFinite s m e)
    rw [value, intOfZ_zOfInt]

private theorem round_aligned (fmt : BinaryFloatFormat) (s : Bool) (m e : Int) (lo : 0 ≤ m) :
    specClass fmt (BinarySingleNaN.binary_round_aux (prec := precision fmt) (emax := emax fmt)
      .mode_NE s (zOfInt m) (zOfInt e) .loc_Exact) = some (roundAligned fmt s m e) := by
  have h := shrink fmt s m e lo
  let k := dropCount fmt m e
  let q := roundedQuotient m (shiftScale k)
  have hq : 0 ≤ q := rounded_nonneg lo (scale_pos k)
  have carry := shrink fmt s q (e + k) hq
  unfold BinarySingleNaN.binary_round_aux
  dsimp only
  rw [h.2.2, h.2.1, carry.1, carry.2.1]
  exact fit _ _ _ _ (Int.fdiv_nonneg hq (Int.le_of_lt (scale_pos _)))


private theorem aligned_pos (fmt : BinaryFloatFormat) (s : Bool) (p : positive) (e : Z) :
    specClass fmt (BinarySingleNaN.binary_round_aux (prec := precision fmt) (emax := emax fmt)
      .mode_NE s (Zpos p) e .loc_Exact) = some (roundAligned fmt s (posToNat p) (intOfZ e)) := by
  have h := round_aligned fmt s (intOfZ (Zpos p)) (intOfZ e) (Int.natCast_nonneg _)
  rw [zOfInt_intOfZ, zOfInt_intOfZ] at h
  exact h

private theorem round_aligned_at (fmt : BinaryFloatFormat) (s : Bool) (p : positive) (e t : Int) :
    let aligned := BinarySingleNaN.shl_align p (zOfInt e) (zOfInt t)
    specClass fmt (BinarySingleNaN.binary_round_aux (prec := precision fmt) (emax := emax fmt)
      .mode_NE s (Zpos aligned.1) aligned.2 .loc_Exact) =
        some (alignDyadic fmt s (posToNat p) e t) := by
  dsimp only
  rw [aligned_pos]
  change some (roundAligned fmt s _ _) =
    some (if decide (t < e) then roundAligned fmt s ((posToNat p : Int) * shiftScale (e-t)) t
      else roundAligned fmt s (posToNat p) e)
  have diff : zsub (zOfInt t) (zOfInt e) = zOfInt (t-e) := by
    change zOfInt (intOfZ (zOfInt t) - intOfZ (zOfInt e)) = _
    rw [intOfZ_zOfInt, intOfZ_zOfInt]
  unfold BinarySingleNaN.shl_align CompCert4Lean.Lib.Floats.Model.Rocq.Coq.Floats.SpecFloat.shl_align
  by_cases lt : t < e
  · obtain ⟨q, _, eq⟩ := z_as_pos (x := e-t) (by omega)
    have sub : zsub (zOfInt t) (zOfInt e) = Zneg q := by
      apply intOfZ_injective
      rw [diff, intOfZ_zOfInt]
      change t-e = -(posToNat q : Int)
      omega
    have shift : (posToNat (shiftPos q p) : Int) =
        (posToNat p : Int) * shiftScale (e-t) := by
      change (posToNat (posOfNat (posToNat p * 2 ^ posToNat q)) : Int) =
        (posToNat p : Int) * ↑(2 ^ (e-t).toNat : Nat)
      rw [posToNat_posOfNat (Nat.mul_pos (posToNat_positive _) (Nat.pow_pos (by decide))),
        Int.natCast_mul, ← eq]
      rfl
    rw [sub]
    dsimp only
    rw [shift, intOfZ_zOfInt, ite_eq_left (decide_eq_true lt)]
  · have d := Int.not_lt.mp lt
    rw [ite_eq_right (show ¬decide (t < e) = true by simpa using lt)]
    rw [diff]
    cases h : zOfInt (t-e) with
    | Z0 | Zpos => dsimp only; rw [intOfZ_zOfInt]
    | Zneg q =>
      have val := congrArg intOfZ h
      rw [intOfZ_zOfInt] at val
      change t-e = -(posToNat q : Int) at val
      have := posToNat_positive q
      omega

private theorem round_pos (fmt : BinaryFloatFormat) (s : Bool) (p : positive) (e : Int) :
    specClass fmt (BinarySingleNaN.binary_round (prec := precision fmt) (emax := emax fmt)
      .mode_NE s p (zOfInt e)) = some (normalizeDyadic fmt s (posToNat p) e) := by
  have exp := exp_eq fmt (Zpos p) (zOfInt e)
  rw [intOfZ_zOfInt] at exp
  have pos := posToNat_positive p
  unfold BinarySingleNaN.binary_round BinarySingleNaN.shl_align_fexp normalizeDyadic
  change BinarySingleNaN.fexp0 _ _ (BinarySingleNaN.Zadd
    (BinarySingleNaN.Zpos (BinarySingleNaN.digits2_pos p)) (zOfInt e)) = _ at exp
  rw [exp, ite_eq_right (fun h => (by omega : (posToNat p : Int) ≠ 0) (of_decide_eq_true h))]
  exact round_aligned_at _ _ _ _ _

/-- The primitive used by CompCert4Lean for integer conversions and finite
precision changes. Its existing normalization certificate supplies validity. -/
def normalize (fmt : BinaryFloatFormat) (z e : Int) (zeroSign : Bool) :=
  Binary.binary_normalize (prec := precision fmt) (emax := emax fmt)
    .mode_NE (zOfInt z) (zOfInt e) zeroSign

theorem normalize_valid (fmt : BinaryFloatFormat) (z e : Int) (zeroSign : Bool) :
    Binary.BinaryFloatCertificate (normalize fmt z e zeroSign) :=
  Binary.binary_normalize_result_obligation_proof _ _ _ _

private theorem lift_class {p mx : Z} (x : BinarySingleNaN.binary_float p mx)
    (noNan : BinarySingleNaN.is_nan x = false) :
    singleClass x = some (fullClass (Binary.B2FF (Binary.BSN2B' x noNan))) := by
  cases x <;> first | rfl | contradiction

/-- The source's mathematical normalization agrees with the port for any
dyadic input, including underflow, ties, carry into a new binade and overflow. -/
theorem normalize_eq (fmt : BinaryFloatFormat) (z e : Int) (zeroSign : Bool) :
    fullClass (Binary.B2FF (normalize fmt z e zeroSign)) =
      normalizeDyadic fmt (if z = 0 then zeroSign else decide (z < 0)) z.natAbs e := by
  unfold normalize Binary.binary_normalize
  apply Option.some.inj
  rw [← lift_class]
  generalize hx : zOfInt z = a
  have hz := congrArg intOfZ hx
  rw [intOfZ_zOfInt] at hz
  subst z
  cases a with
  | Z0 => rfl
  | Zpos p =>
    have pos := posToNat_positive p
    have gt : 0 < intOfZ (Zpos p) := Int.natCast_pos.mpr pos
    rw [ite_eq_right (Int.ne_of_gt gt), decide_eq_false (by omega : ¬intOfZ (Zpos p) < 0)]
    exact round_pos fmt false p e
  | Zneg p =>
    have pos := posToNat_positive p
    have lt : intOfZ (Zneg p) < 0 := by change -(posToNat p : Int) < 0; omega
    rw [ite_eq_right (Int.ne_of_lt lt), decide_eq_true lt]
    change specClass fmt _ = some (normalizeDyadic fmt true (-(posToNat p : Int)).natAbs e)
    rw [Int.natAbs_neg]
    exact round_pos fmt true p e

end LeanC.Native.FloatRound
