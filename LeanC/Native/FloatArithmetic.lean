import LeanC.Native.FloatOperations
import LeanC.Native.FloatFormat

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Flocq.IEEE754.Binary
open CompCert4Lean.Common.Memory (mem)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace FloatArithmetic
open _root_.Float.Model (UnpackedFloat)
open FloatFields

def resultBits (fmt : BinaryFloatFormat) (op : UnpackedFloat → UnpackedFloat → UnpackedFloat)
    (x y : BitVec fmt.width) : BitVec fmt.width :=
  if isNaN fmt x.toNat || isNaN fmt y.toNat then nanBits fmt x y
  else finishBits fmt (packed fmt (op (unpacked fmt x) (unpacked fmt y)))

private theorem binary_result (fmt : BinaryFloatFormat)
    (op : UnpackedFloat → UnpackedFloat → UnpackedFloat)
    (src : FloatClass → FloatClass → FloatClass)
    (ordinary : ∀ {u v a b}, Operand fmt u a → Operand fmt v b → Matches fmt (op u v) (src a b))
    (nan : ∀ a b, (nanInfo a ≠ none ∨ nanInfo b ≠ none) → src a b = binaryNaNFor .x86_64 fmt a b)
    (x y : BitVec fmt.width) :
    encodeClass fmt (src (decodeBits fmt x.toNat) (decodeBits fmt y.toNat)) =
      (resultBits fmt op x y).toNat := by
  unfold resultBits
  split
  · next h =>
    rw [nan _ _ (by simpa only [nan_decoded, ne_eq, ite_eq_right_iff, reduceCtorEq,
      imp_false, Classical.not_not, Bool.or_eq_true] using h)]
    exact binary_nan _ _ _
  · next h =>
    have hx : ¬ isNaN fmt x.toNat := fun eq => h (by simp [eq])
    have hy : ¬ isNaN fmt y.toNat := fun eq => h (by simp [eq])
    obtain ⟨bound, eq⟩ := ordinary (unpack_model _ _ hx) (unpack_model _ _ hy)
    rw [← eq]
    exact pack_model _ _ bound

def ringModel (fmt : BinaryFloatFormat) : RingOp → UnpackedFloat → UnpackedFloat → UnpackedFloat
  | .sumOp => UnpackedFloat.add (spec fmt)
  | .differenceOp => UnpackedFloat.sub (spec fmt)
  | .productOp => UnpackedFloat.mul (spec fmt)

theorem ring_result (fmt : BinaryFloatFormat) (op : RingOp) (x y : BitVec fmt.width) :
    encodeClass fmt (ringClassesFor .x86_64 op fmt (decodeBits fmt x.toNat) (decodeBits fmt y.toNat)) =
      (resultBits fmt (ringModel fmt op) x y).toNat := by
  apply binary_result
  · intro u v a b ha hb
    cases op
    · exact add_model ha hb
    · exact sub_model ha hb
    · exact mul_model ha hb
  · intro a b h
    cases a <;> cases b <;> simp only [nanInfo, ne_eq, not_true_eq_false, or_self] at h <;>
      first | contradiction | cases op <;> rfl

theorem div_result (fmt : BinaryFloatFormat) (x y : BitVec fmt.width) :
    encodeClass fmt (divideClassesFor .x86_64 fmt (decodeBits fmt x.toNat) (decodeBits fmt y.toNat)) =
      (resultBits fmt (UnpackedFloat.div (spec fmt)) x y).toNat := by
  apply binary_result _ _ _ (fun ha hb => div_model ha hb)
  intro a b h
  cases a <;> cases b <;> simp only [nanInfo, ne_eq, not_true_eq_false, or_self] at h <;>
    first | contradiction | rfl

open CompCert4Lean.Lib.Floats

private theorem result32 (op : UnpackedFloat → UnpackedFloat → UnpackedFloat)
    (x y : BitVec BinaryFloatFormat.binary32.width) :
    (⟨resultBits .binary32 op x y⟩ : float32) =
    let raw := packed .binary32 (op (unpacked .binary32 x) (unpacked .binary32 y))
    if isNaN .binary32 x.toNat || isNaN .binary32 y.toNat then Float32.binop_nan ⟨x⟩ ⟨y⟩
    else if isNaN .binary32 raw.toNat then default_nan_32 else ⟨raw⟩ := by
  unfold resultBits finishBits
  dsimp only
  split <;> first | rfl | split <;> rfl

private theorem result64 (op : UnpackedFloat → UnpackedFloat → UnpackedFloat)
    (x y : BitVec BinaryFloatFormat.binary64.width) :
    (⟨resultBits .binary64 op x y⟩ : float) =
    let raw := packed .binary64 (op (unpacked .binary64 x) (unpacked .binary64 y))
    if isNaN .binary64 x.toNat || isNaN .binary64 y.toNat then Float.binop_nan ⟨x⟩ ⟨y⟩
    else if isNaN .binary64 raw.toNat then default_nan_64 else ⟨raw⟩ := by
  unfold resultBits finishBits
  dsimp only
  split <;> first | rfl | split <;> rfl

end FloatArithmetic
open FloatArithmetic
variable {fmt : BinaryFloatFormat} {x y : FloatObservation} {l r : BitVec fmt.width}

theorem FloatRep.arithmetic (op : RingOp) (a : FloatRep fmt x l) (b : FloatRep fmt y r) :
    FloatRep fmt (floatRingFor .x86_64 op fmt x y) (resultBits fmt (ringModel fmt op) l r) := by
  change encodeClass fmt (ringClassesFor .x86_64 op fmt (observationClass fmt x) (observationClass fmt y)) = _
  rw [a.decoded, b.decoded]
  exact ring_result _ _ _ _

theorem FloatRep.divide (a : FloatRep fmt x l) (b : FloatRep fmt y r) :
    FloatRep fmt (floatQuotientFor .x86_64 fmt x y)
      (resultBits fmt (_root_.Float.Model.UnpackedFloat.div (spec fmt)) l r) := by
  change encodeClass fmt (divideClassesFor .x86_64 fmt (observationClass fmt x) (observationClass fmt y)) = _
  rw [a.decoded, b.decoded]
  exact div_result _ _ _

theorem float_arithmetic (ce : Ctypes.composite_env) (m : mem) (op : RingOp)
    (fmt : BinaryFloatFormat) (l r : BitVec fmt.width) :
    Cop.sem_binary_operation ce (ringOperator op)
      (floatValue fmt l) (floatType fmt) (floatValue fmt r) (floatType fmt) m =
      some (floatValue fmt (resultBits fmt (ringModel fmt op) l r)) := by
  cases fmt <;> simp only [floatValue, result32, result64] <;> cases op <;> rfl

theorem float_division (ce : Ctypes.composite_env) (m : mem)
    (fmt : BinaryFloatFormat) (l r : BitVec fmt.width) :
    Cop.sem_binary_operation ce .Odiv
      (floatValue fmt l) (floatType fmt) (floatValue fmt r) (floatType fmt) m =
      some (floatValue fmt (resultBits fmt (_root_.Float.Model.UnpackedFloat.div (spec fmt)) l r)) := by
  cases fmt <;> simp only [floatValue, result32, result64] <;> rfl

end LeanC.Native
