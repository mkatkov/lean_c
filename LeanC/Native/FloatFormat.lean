import LeanC.Native.FloatNaN
import LeanC.Native.FloatEncode
import LeanC.Native.FloatComparison

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754
open CompCert4Lean.Lib
open FloatFields
attribute [local instance] Binary.binary64_normalize_certificate_proof Binary.binary32_normalize_certificate_proof

namespace FloatFields

def other : BinaryFloatFormat → BinaryFloatFormat
  | .binary32 => .binary64
  | .binary64 => .binary32

def convertBits : (fmt : BinaryFloatFormat) → BitVec fmt.width → BitVec (other fmt).width
  | .binary32, bits => (Floats.Float.of_single ⟨bits⟩).bits
  | .binary64, bits => (Floats.Float.to_single ⟨bits⟩).bits

private def finiteBits (fmt : BinaryFloatFormat) (s : Bool) (p : positive) (e : Z) :=
  FloatRound.pack fmt (Binary.binary_normalize
    (prec := FloatRound.precision fmt) (emax := FloatRound.emax fmt)
    .mode_NE (CompCert4Lean.Flocq.Core.Zaux.cond_Zopp s (Zpos p)) e s)

private theorem finite_correct (fmt : BinaryFloatFormat) (s : Bool) (p : positive) (e : Z) :
    encodeClass fmt (normalizeDyadic fmt s (posToNat p) (intOfZ e)) =
      (finiteBits fmt s p e).toNat := by
  let z := signMagnitude s (posToNat p)
  have pos := posToNat_positive p
  have abs : z.natAbs = posToNat p := by
    unfold z
    cases s
    · rfl
    · exact Int.natAbs_neg _
  have sg : (if z = 0 then s else decide (z < 0)) = s := by
    cases s
    · change (if (posToNat p : Int) = 0 then false else decide ((posToNat p : Int) < 0)) = false
      simp
    · change (if -(posToNat p : Int) = 0 then true else decide (-(posToNat p : Int) < 0)) = true
      rw [decide_eq_true (by omega : -(posToNat p : Int) < 0), ite_self]
  have n := FloatRound.normalized_bits fmt z (intOfZ e) s
  rw [sg, abs] at n
  have signed : zOfInt z = CompCert4Lean.Flocq.Core.Zaux.cond_Zopp s (Zpos p) := by
    cases s
    · exact zOfInt_intOfZ (Zpos p)
    · rfl
  unfold FloatRound.normalize at n
  rw [signed, zOfInt_intOfZ] at n
  rw [← n, encode_decode]
  rfl

private theorem finite_path (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) (s : Bool)
    (p : positive) (e : Z) (h : decodedFloat fmt bits.toNat = .F754_finite s p e)
    (ok : ¬isNaN fmt bits.toNat = true) :
    convertBits fmt bits = finiteBits (other fmt) s p e := by
  have hd := congrArg (Binary.FF2B_unchecked (prec := FloatRound.precision fmt)
    (emax := FloatRound.emax fmt)) h
  cases fmt with
  | binary32 =>
    rw [convertBits, Floats.Float.of_single]
    split
    next nan => exact (ok nan).elim
    split
    next sign m ex eq =>
      change Bits.b32_of_bits_unchecked (zOfInt bits.toNat) = .B754_finite s p e at hd
      cases eq.symm.trans hd
      rfl
    next bad => exact (bad s p e hd).elim
  | binary64 =>
    rw [convertBits, Floats.Float.to_single]
    split
    next nan => exact (ok nan).elim
    split
    next sign m ex eq =>
      change Bits.b64_of_bits_unchecked (zOfInt bits.toNat) = .B754_finite s p e at hd
      cases eq.symm.trans hd
      rfl
    next bad => exact (bad s p e hd).elim


private theorem nan_path (fmt : BinaryFloatFormat) (bits : BitVec fmt.width)
    (nan : isNaN fmt bits.toNat = true) :
    encodeClass (other fmt) (.ieeeNaN (sign fmt bits.toNat)
      (convertPayload (other fmt) (frac fmt bits.toNat))) = (convertBits fmt bits).toNat := by
  have pos : 0 < frac fmt bits.toNat := by
    unfold isNaN at nan
    exact Nat.pos_of_ne_zero (bne_iff_ne.mp (Bool.and_eq_true_iff.mp nan).2)
  cases fmt with
  | binary32 =>
    rw [convertBits, Floats.Float.of_single]
    split
    · rw [Floats.Float.of_single_nan]
      split
      · exact (widen_nan _ _ pos).symm
      next no => exact (no nan).elim
    next no => exact (no nan).elim
  | binary64 =>
    rw [convertBits, Floats.Float.to_single]
    split
    · rw [Floats.Float.to_single_nan]
      split
      · exact (narrow_nan _ _ pos).symm
      next no => exact (no nan).elim
    next no => exact (no nan).elim

/-- Finite values use Flocq normalization. For NaNs the port separately
transfers the payload and sets the quiet bit. Zero and infinity retain sign. -/
theorem converted (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) :
    encodeClass (other fmt) (convertClass (other fmt) (decodeBits fmt bits.toNat)) =
      (convertBits fmt bits).toNat := by
  have exactBits := encode_decode fmt bits
  rw [← decoded_class] at exactBits ⊢
  have nan := nan_info fmt bits
  cases h : decodedFloat fmt bits.toNat with
  | F754_finite s p e =>
    rw [h] at nan
    have ok : ¬isNaN fmt bits.toNat = true := by
      intro bad
      rw [ite_eq_left bad] at nan
      contradiction
    rw [finite_path _ _ _ _ _ h ok]
    exact finite_correct _ _ _ _
  | F754_nan s p =>
    rw [h] at nan
    change some (s, (posToNat p : Int)) = _ at nan
    split at nan
    next flag =>
      obtain ⟨hs, hp⟩ := Prod.mk.inj (Option.some.inj nan)
      change encodeClass (other fmt) (.ieeeNaN s (convertPayload _ (posToNat p))) = _
      rw [hs, hp]
      exact nan_path _ _ flag
    next => contradiction
  | F754_zero s | F754_infinity s =>
    rw [h] at exactBits
    have eq := congrArg Int.toNat exactBits
    rw [Int.toNat_natCast] at eq
    have beq := congrArg (BitVec.ofNat fmt.width) eq
    rw [BitVec.ofNat_toNat, BitVec.setWidth_eq] at beq
    rw [← beq]
    cases fmt <;> cases s <;> rfl

end FloatFields

def formatBits : (src dst : BinaryFloatFormat) → BitVec src.width → BitVec dst.width
  | .binary32, .binary32, b => b
  | .binary64, .binary64, b => b
  | .binary32, .binary64, b => convertBits .binary32 b
  | .binary64, .binary32, b => convertBits .binary64 b

theorem float_format_cast (src dst : BinaryFloatFormat) (bits : BitVec src.width)
    (m : CompCert4Lean.Common.Memory.mem) :
    Cop.sem_cast (floatValue src bits) (floatType src) (floatType dst) m =
      some (floatValue dst (formatBits src dst bits)) := by
  cases src <;> cases dst <;> rfl

theorem FloatRep.change {src : BinaryFloatFormat} {v : FloatObservation} {bits : BitVec src.width}
    (h : FloatRep src v bits) (dst : BinaryFloatFormat) :
    FloatRep dst (changeFormat src dst v) (formatBits src dst bits) := by
  have eq := converted src bits
  rw [← h.decoded] at eq
  cases src <;> cases dst <;> first | exact h | exact eq

variable {Γ : Type u} [CContext Γ] {Input : Type v} {bindings : Input → IntegerBindings}
    {src dst : BinaryFloatFormat} {f g : Input → FloatObservation}

theorem ScalarRunIn.castFloat {P x v} (dst : BinaryFloatFormat) (ty : typeof x = floatType src)
    (arg : ScalarRunIn P x (.floating src) (.floatResult v)) :
    ScalarRunIn P (floatCastCode dst x) (.floating dst) (.floatResult (changeFormat src dst v)) := by
  obtain ⟨_, rep, run⟩ := arg
  refine ⟨_, rep.change dst, ?_⟩
  intro ge e le m init
  apply cast_exact _ (run init)
  rw [ty]
  exact float_format_cast _ _ _ _

def FloatCode.cast (dst : BinaryFloatFormat)
    {a : CheckedScalarExpr Γ bindings (.floating src) f} (compiled : FloatCode a) :
    FloatCode (a.floatCast dst) :=
  ⟨floatCastCode dst compiled.code,rfl,
    fun i => ScalarRunIn.castFloat dst compiled.type_correct (compiled.evaluate i)⟩

/-- Each comparison uses the common precision of the existing source
constructor. This includes widening either operand of a mixed pair. -/
def FloatCode.compareMixed (op : CmpOp)
    {a : CheckedScalarExpr Γ bindings (.floating src) f}
    {b : CheckedScalarExpr Γ bindings (.floating dst) g}
    (l : FloatCode a) (r : FloatCode b) : ScalarIntegerCode (a.floatCompare op b) :=
  compareConverted op (a := a) (b := b) (l.cast _) (r.cast _)

/-- Even equal formats carry explicit conversions in the source comparison.
Use the mixed-format rule so these casts cannot drift apart. -/
abbrev FloatCode.castSame {a : CheckedScalarExpr Γ bindings (.floating src) f}
    (compiled : FloatCode a) : FloatCode (a.floatCast src) :=
  compiled.cast src

abbrev FloatCode.compare (op : CmpOp)
    {a : CheckedScalarExpr Γ bindings (.floating src) f}
    {b : CheckedScalarExpr Γ bindings (.floating src) g}
    (l : FloatCode a) (r : FloatCode b) : ScalarIntegerCode (a.floatCompare op b) :=
  compareMixed op l r

end LeanC.Native
