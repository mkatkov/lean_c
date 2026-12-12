import LeanC.Clight.ScalarModel
import LeanC.Native.FloatLiteral

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel
open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Foundation.Numbers.Rocq.Coq

def mantissaWidth (fmt : BinaryFloatFormat) : Z :=
  match fmt with | .binary32 => zOfInt 23 | .binary64 => zOfInt 52

def exponentWidth (fmt : BinaryFloatFormat) : Z :=
  match fmt with | .binary32 => zOfInt 8 | .binary64 => zOfInt 11

def decodedFloat (fmt : BinaryFloatFormat) (x : Int) :=
  Bits.binary_float_of_bits_aux (mantissaWidth fmt) (exponentWidth fmt) (zOfInt x)

def fullClass : Binary.full_float → FloatClass
  | .F754_zero s => .ieeeZero s
  | .F754_infinity s => .ieeeInfinity s
  | .F754_nan s p => .ieeeNaN s (posToNat p)
  | .F754_finite s m e => .ieeeFinite s (posToNat m) (intOfZ e)

private theorem split_fields (fmt : BinaryFloatFormat) (x : Int) :
    let f := fractionSpan fmt
    let e := exponentSpan fmt
    Bits.split_bits (mantissaWidth fmt) (exponentWidth fmt) (zOfInt x) =
      ((decide (f * e ≤ x), zOfInt (x.fmod f)), zOfInt ((x.fdiv f).fmod e)) := by
  have fpos : 0 ≤ fractionSpan fmt := by cases fmt <;> decide
  have epos : 0 ≤ exponentSpan fmt := by cases fmt <;> decide
  dsimp only
  rw [Int.fmod_eq_emod_of_nonneg _ fpos, Int.fmod_eq_emod_of_nonneg _ epos,
    Int.fdiv_eq_ediv_of_nonneg _ fpos]
  let f := fractionSpan fmt
  let e := exponentSpan fmt
  have eq : Bits.split_bits (mantissaWidth fmt) (exponentWidth fmt) (zOfInt x) =
      ((if f * e ≤ intOfZ (zOfInt x) then true else false,
        zOfInt (intOfZ (zOfInt x) % f)),
        zOfInt (intOfZ (zOfInt (intOfZ (zOfInt x) / f)) % e)) := by
    unfold f e
    cases fmt <;> rfl
  rw [eq, intOfZ_zOfInt, intOfZ_zOfInt]
  simp [f, e]

private theorem zeq (x y : Int) : Bits.Zeq_bool (zOfInt x) (zOfInt y) = decide (x = y) := by
  apply decide_eq_decide.mpr
  exact ⟨fun h => by simpa only [intOfZ_zOfInt] using congrArg intOfZ h, congrArg _⟩

theorem z_as_pos {x : Int} (pos : 0 < x) :
    ∃ p, zOfInt x = Zpos p ∧ (posToNat p : Int) = x := by
  cases x with
  | negSucc => omega
  | ofNat n =>
    cases n with
    | zero => exact (Int.lt_irrefl 0 pos).elim
    | succ n => exact ⟨posOfNat (n+1), rfl, intOfZ_zOfInt (Int.ofNat (n+1))⟩

private theorem decoded_fields (fmt : BinaryFloatFormat) (sign : Bool) (m e : Int)
    (lo : 0 ≤ m) :
    let f := fractionSpan fmt
    let emax := exponentSpan fmt - 1
    let emin := leastExponent fmt
    fullClass (if Bits.Zeq_bool (zOfInt e) (zOfInt 0) then
      match zOfInt m with
      | .Z0 => Binary.F754_zero sign
      | .Zpos p => Binary.F754_finite sign p (zOfInt emin)
      | .Zneg _ => Binary.F754_nan false .xH
    else if Bits.Zeq_bool (zOfInt e) (zOfInt emax) then
      match zOfInt m with
      | .Z0 => Binary.F754_infinity sign
      | .Zpos p => Binary.F754_nan sign p
      | .Zneg _ => Binary.F754_nan false .xH
    else
      match zOfInt (m + f) with
      | .Zpos p => Binary.F754_finite sign p (zOfInt (e + emin - 1))
      | _ => Binary.F754_nan false .xH) = decodeFields fmt sign m e := by
  dsimp only
  rw [zeq, zeq]
  unfold decodeFields
  by_cases ez : e = 0
  · rw [ite_eq_left (decide_eq_true ez), ite_eq_left (decide_eq_true ez)]
    by_cases mz : m = 0
    · subst m; rfl
    obtain ⟨p, hp, eq⟩ := z_as_pos (x := m) (by omega)
    rw [hp, ite_eq_right (fun h => mz (of_decide_eq_true h))]
    simp [fullClass, eq, intOfZ_zOfInt]
  have ne : ¬decide (e = 0) = true := by simpa using ez
  rw [ite_eq_right ne, ite_eq_right ne]
  by_cases max : e = exponentSpan fmt - 1
  · rw [ite_eq_left (decide_eq_true max), ite_eq_left (decide_eq_true max)]
    by_cases mz : m = 0
    · subst m; rfl
    obtain ⟨p, hp, eq⟩ := z_as_pos (x := m) (by omega)
    rw [hp, ite_eq_right (fun h => mz (of_decide_eq_true h))]
    simp [fullClass, eq]
  have nm : ¬decide (e = exponentSpan fmt - 1) = true := by simpa using max
  rw [ite_eq_right nm, ite_eq_right nm]
  have fpos : 0 < fractionSpan fmt := by cases fmt <;> decide
  obtain ⟨p, hp, eq⟩ := z_as_pos (x := m + fractionSpan fmt) (by omega)
  rw [hp]
  simp only [fullClass, eq, intOfZ_zOfInt]

/-- The port's Flocq decoder and the LeanC evaluator agree on all fields,
including the sign and the full payload of a NaN. -/
theorem decoded_class (fmt : BinaryFloatFormat) (x : Int) :
    fullClass (decodedFloat fmt x) = decodeBits fmt x := by
  have fpos : 0 < fractionSpan fmt := by cases fmt <;> decide
  have lo : 0 ≤ x.fmod (fractionSpan fmt) := Int.fmod_nonneg_of_pos _ fpos
  have plus (m : Int) :
      Bits.Zadd (zOfInt m) (Bits.Zpower Bits.Ztwo (mantissaWidth fmt)) =
        zOfInt (m + fractionSpan fmt) := by
    change zOfInt (intOfZ (zOfInt m) + _) = _
    rw [intOfZ_zOfInt]
    cases fmt <;> rfl
  have exp (e : Int) :
      Bits.Zsub (Bits.Zadd (zOfInt e) (Bits.emin (mantissaWidth fmt) (exponentWidth fmt))) Bits.Zone =
        zOfInt (e + leastExponent fmt - 1) := by
    change zOfInt (intOfZ (zOfInt (intOfZ (zOfInt e) + _)) - _) = _
    rw [intOfZ_zOfInt, intOfZ_zOfInt]
    cases fmt <;> rfl
  unfold decodedFloat Bits.binary_float_of_bits_aux
  rw [split_fields]
  dsimp only
  rw [plus, exp]
  have h := decoded_fields fmt (decide (fractionSpan fmt * exponentSpan fmt ≤ x))
    _ ((x.fdiv (fractionSpan fmt)).fmod (exponentSpan fmt)) lo
  cases fmt <;> exact h

end LeanC.Native
