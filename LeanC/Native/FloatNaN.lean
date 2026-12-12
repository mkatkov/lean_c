import LeanC.Native.FloatUnary

namespace LeanC.Native.FloatFields
open LeanC.Clight LeanC.Clight.FloatModel
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754

def frac (fmt : BinaryFloatFormat) (n : Nat) := n % (fractionSpan fmt).toNat
def expField (fmt : BinaryFloatFormat) (n : Nat) :=
  n / (fractionSpan fmt).toNat % (exponentSpan fmt).toNat
def sign (fmt : BinaryFloatFormat) (n : Nat) := n / (2 ^ (fmt.width-1)) % 2 == 1
def isNaN (fmt : BinaryFloatFormat) (n : Nat) :=
  expField fmt n == (exponentSpan fmt).toNat - 1 && frac fmt n != 0

private theorem fields (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) :
    decodeBits fmt bits.toNat =
      decodeFields fmt (sign fmt bits.toNat) (frac fmt bits.toNat) (expField fmt bits.toNat) := by
  let x := bits.toNat
  let f := fractionSpan fmt
  let e := exponentSpan fmt
  have fp : 0 ≤ f := by unfold f; cases fmt <;> decide
  have ep : 0 ≤ e := by unfold e; cases fmt <;> decide
  have s : decide (f * e ≤ (x : Int)) = sign fmt x := by
    have b : x < 2 ^ fmt.width := bits.isLt
    apply Bool.eq_iff_iff.mpr
    simp only [sign, beq_iff_eq, decide_eq_true_eq]
    unfold f e
    cases fmt <;> simp only [fractionSpan, exponentSpan, BinaryFloatFormat.width] at b ⊢ <;> omega
  change decodeFields _ (decide (f * e ≤ (x : Int))) ((x : Int).fmod f)
    (((x : Int).fdiv f).fmod e) = decodeFields _ _ ↑(x % f.toNat) ↑(x / f.toNat % e.toNat)
  rw [s, Int.fmod_eq_emod_of_nonneg _ fp, Int.fmod_eq_emod_of_nonneg _ ep, Int.fdiv_eq_ediv_of_nonneg _ fp,
    Int.natCast_emod, Int.natCast_emod, Int.natCast_ediv, Int.toNat_of_nonneg fp, Int.toNat_of_nonneg ep]

def nanInfo : FloatClass → Option (Bool × Int)
  | .ieeeNaN s p => some (s, p)
  | _ => none

theorem nan_info (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) :
    nanInfo (fullClass (decodedFloat fmt bits.toNat)) =
      if isNaN fmt bits.toNat then some (sign fmt bits.toNat, (frac fmt bits.toNat : Int)) else none := by
  rw [decoded_class, fields]
  let m := frac fmt bits.toNat
  let e := expField fmt bits.toNat
  have large : 1 < exponentSpan fmt := by cases fmt <;> decide
  have cond : isNaN fmt bits.toNat = true ↔ (e : Int) = exponentSpan fmt - 1 ∧ (m : Int) ≠ 0 := by
    change ((e == (exponentSpan fmt).toNat - 1) && m != 0) = true ↔ _
    simp only [Bool.and_eq_true, beq_iff_eq, bne_iff_ne]
    omega
  let s := sign fmt bits.toNat
  change nanInfo (if decide ((e : Int) = 0) then
      if decide ((m : Int) = 0) then .ieeeZero s else .ieeeFinite s m (leastExponent fmt)
    else if decide ((e : Int) = exponentSpan fmt - 1) then
      if decide ((m : Int) = 0) then .ieeeInfinity s else .ieeeNaN s m
    else .ieeeFinite s (m + fractionSpan fmt) (e + leastExponent fmt - 1)) = _
  simp only [cond, decide_eq_true_eq]
  split <;> split <;> repeat' first | rfl | omega | split

private theorem positive_nat (n : Nat) : (posToNat (posOfNat n) : Int) = max 1 (n : Int) := by
  cases n with
  | zero => rfl
  | succ n => rw [posToNat_posOfNat (by omega)]; omega

def quiet (fmt : BinaryFloatFormat) (p : positive) : positive :=
  match fmt with
  | .binary32 => Floats.quiet_nan_32_payload p
  | .binary64 => Floats.quiet_nan_64_payload p

theorem quiet_eq (fmt : BinaryFloatFormat) (p : positive) :
    (posToNat (quiet fmt p) : Int) = quietPayload fmt (posToNat p) := by
  let f := fractionSpan fmt
  have fp : 0 ≤ f := by unfold f; cases fmt <;> decide
  let n := Nat.lor (posToNat p) (f.fdiv 2).toNat
  have eq : quiet fmt p = posOfNat (n % f.toNat) := by cases fmt <;> rfl
  rw [eq, positive_nat, Int.natCast_emod, Int.toNat_of_nonneg fp]
  change _ = max 1 ((n : Int).fmod f)
  rw [Int.fmod_eq_emod_of_nonneg _ fp]

theorem quiet_lt (fmt : BinaryFloatFormat) (p : positive) :
    (posToNat (quiet fmt p) : Int) < fractionSpan fmt := by
  rw [quiet_eq]
  have large : 1 < fractionSpan fmt := by cases fmt <;> decide
  change max 1 (Int.fmod _ (fractionSpan fmt)) < fractionSpan fmt
  exact Int.max_lt.mpr ⟨large, Int.fmod_lt_of_pos _ (by omega)⟩


def quietBits (fmt : BinaryFloatFormat) (s : Bool) (p : positive) : BitVec fmt.width :=
  match fmt with
  | .binary32 => (Floats.quiet_nan_32 (s, p)).bits
  | .binary64 => (Floats.quiet_nan_64 (s, p)).bits

theorem quiet_bits (fmt : BinaryFloatFormat) (s : Bool) (p : positive) :
    ((quietBits fmt s p).toNat : Int) =
      encodeClass fmt (.ieeeNaN s (quietPayload fmt (posToNat p))) := by
  rw [← quiet_eq]
  let f := fractionSpan fmt
  let e := exponentSpan fmt
  let q := posToNat (quiet fmt p)
  have bound : (q : Int) < f := quiet_lt _ _
  have same : quietBits fmt s p = BitVec.ofNat fmt.width
      ((if s then 2^(fmt.width-1) else 0) + (e.toNat-1)*f.toNat + q % f.toNat) := by
    cases fmt <;> rfl
  rw [same, BitVec.toNat_ofNat, Nat.mod_eq_of_lt (by omega : q < f.toNat)]
  change _ = ((if s then e else 0) + (e-1))*f + (q : Int)
  simp only [f, e] at bound ⊢
  cases fmt <;> cases s <;>
    simp [BinaryFloatFormat.width, fractionSpan, exponentSpan] at bound ⊢ <;> omega

theorem widen_nan (s : Bool) (n : Nat) (pos : 0 < n) :
    ((Floats.quiet_nan_64 (s, Floats.Float.expand_nan_payload (posOfNat n))).bits.toNat : Int) =
      encodeClass .binary64 (.ieeeNaN s (widenPayload n)) := by
  have eq : (posToNat (Floats.Float.expand_nan_payload (posOfNat n)) : Int) =
      (n : Int) * 536870912 := by
    change (posToNat (posOfNat (posToNat (posOfNat n) * 2^29)) : Int) = _
    rw [posToNat_posOfNat pos, posToNat_posOfNat (Nat.mul_pos pos (Nat.pow_pos (by decide))),
      Int.natCast_mul]
    rfl
  exact (quiet_bits .binary64 s (Floats.Float.expand_nan_payload (posOfNat n))).trans
    (by rw [eq]; rfl)

theorem narrow_nan (s : Bool) (n : Nat) (pos : 0 < n) :
    ((Floats.quiet_nan_32 (s, Floats.Float.reduce_nan_payload (posOfNat n))).bits.toNat : Int) =
      encodeClass .binary32 (.ieeeNaN s (narrowPayload n)) := by
  have eq : (posToNat (Floats.Float.reduce_nan_payload (posOfNat n)) : Int) =
      max 1 ((quietPayload .binary64 n).fdiv 536870912) := by
    change (posToNat (posOfNat (posToNat (quiet .binary64 (posOfNat n)) / 2^29)) : Int) = _
    rw [positive_nat, Int.natCast_ediv, quiet_eq, posToNat_posOfNat pos,
      Int.fdiv_eq_ediv_of_nonneg _ (by decide)]
    rfl
  exact (quiet_bits .binary32 s (Floats.Float.reduce_nan_payload (posOfNat n))).trans
    (by rw [eq]; rfl)

end LeanC.Native.FloatFields
