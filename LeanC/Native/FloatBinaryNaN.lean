import LeanC.Native.FloatNaN

namespace LeanC.Native.FloatFields
open LeanC.Clight LeanC.Clight.FloatModel
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib
open CompCert4Lean.X86_64

def defaultBits : (fmt : BinaryFloatFormat) → BitVec fmt.width
  | .binary32 => Floats.default_nan_32.bits
  | .binary64 => Floats.default_nan_64.bits

def defaultClass (fmt : BinaryFloatFormat) : FloatClass :=
  .ieeeNaN true ((fractionSpan fmt).fdiv 2)

theorem default_bits (fmt : BinaryFloatFormat) :
    encodeClass fmt (defaultClass fmt) = (defaultBits fmt).toNat := by
  cases fmt <;> decide +kernel

def nanBits : (fmt : BinaryFloatFormat) → BitVec fmt.width → BitVec fmt.width → BitVec fmt.width
  | .binary32, x, y => (Floats.Float32.binop_nan ⟨x⟩ ⟨y⟩).bits
  | .binary64, x, y => (Floats.Float.binop_nan ⟨x⟩ ⟨y⟩).bits

private def candidates (fmt : BinaryFloatFormat) (x : BitVec fmt.width)
    (xs : List (Bool × positive)) :=
  if isNaN fmt x.toNat then (sign fmt x.toNat, posOfNat (frac fmt x.toNat)) :: xs else xs

private def winner (fmt : BinaryFloatFormat) (xs : List (Bool × positive)) : BitVec fmt.width :=
  match fmt with
  | .binary32 => (Floats.quiet_nan_32 (Archi.choose_nan_32 xs)).bits
  | .binary64 => (Floats.quiet_nan_64 (Archi.choose_nan_64 xs)).bits

private theorem winner_head (fmt : BinaryFloatFormat) (s : Bool) (m : Nat) (h : 0 < m)
    (xs : List (Bool × positive)) :
    encodeClass fmt (quietClass fmt s m) = (winner fmt ((s, posOfNat m) :: xs)).toNat := by
  have eq := quiet_bits fmt s (posOfNat m)
  rw [posToNat_posOfNat h] at eq
  cases fmt <;> exact eq.symm

theorem nan_decoded (fmt : BinaryFloatFormat) (x : BitVec fmt.width) :
    nanInfo (decodeBits fmt x.toNat) =
      if isNaN fmt x.toNat then some (sign fmt x.toNat, (frac fmt x.toNat : Int)) else none := by
  rw [← decoded_class]
  exact nan_info _ _

private theorem selection (fmt : BinaryFloatFormat) (x y : FloatClass) :
    binaryNaNFor .x86_64 fmt x y =
      match nanInfo x, nanInfo y with
      | some (s,p), _ => quietClass fmt s p
      | _, some (s,p) => quietClass fmt s p
      | _, _ => defaultClass fmt := by
  cases x <;> cases y <;> rfl

/-- x86-64 takes the first NaN, even when the second is signaling. If the
operation itself is invalid, the default quiet NaN has its sign bit set. -/
theorem binary_nan (fmt : BinaryFloatFormat) (x y : BitVec fmt.width) :
    encodeClass fmt (binaryNaNFor .x86_64 fmt (decodeBits fmt x.toNat) (decodeBits fmt y.toNat)) =
      (nanBits fmt x y).toNat := by
  have choice : nanBits fmt x y = winner fmt (candidates fmt x (candidates fmt y [])) := by
    cases fmt <;> rfl
  rw [choice, selection, nan_decoded, nan_decoded]
  have pos (z : BitVec fmt.width) (h : isNaN fmt z.toNat) : 0 < frac fmt z.toNat :=
    Nat.pos_of_ne_zero (bne_iff_ne.mp (Bool.and_eq_true_iff.mp h).2)
  by_cases hx : isNaN fmt x.toNat
  · rw [ite_eq_left hx, candidates, ite_eq_left hx]
    exact winner_head fmt _ _ (pos x hx) _
  · rw [ite_eq_right hx, candidates, ite_eq_right hx]
    by_cases hy : isNaN fmt y.toNat
    · rw [ite_eq_left hy, candidates, ite_eq_left hy]
      exact winner_head fmt _ _ (pos y hy) _
    · rw [ite_eq_right hy, candidates, ite_eq_right hy]
      cases fmt <;> exact default_bits _

end LeanC.Native.FloatFields
