import LeanC.Native.IntegerArithmetic
import LeanC.Native.IntegerComparison

namespace LeanC.Native
open LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

theorem word_bits (x : Int) : (word x).val = (x % 4294967296).toNat := by
  change (intOfZ (Integers.Int.unsigned (word x))).toNat = _
  unfold word
  rw [Integers.Int.unsigned_repr_eq_proof]
  change (intOfZ (zOfInt (intOfZ (zOfInt x) % 4294967296))).toNat = _
  rw [intOfZ_zOfInt, intOfZ_zOfInt]

theorem long_bits (x : Int) : (longWord x).val = (x % 18446744073709551616).toNat := by
  change (intOfZ (Integers.Int64.unsigned (longWord x))).toNat = _
  unfold longWord
  rw [Integers.Int64.unsigned_repr_eq_proof]
  change (intOfZ (zOfInt (intOfZ (zOfInt x) % 18446744073709551616))).toNat = _
  rw [intOfZ_zOfInt, intOfZ_zOfInt]

theorem bits_mod (k : IntKind) (x : Int) : unsignedBits k x = (x % span k).toNat := by
  change (x.fmod (span k)).toNat = _
  rw [Int.fmod_eq_emod_of_nonneg _ (by cases k <;> decide)]

def bitOperator : BitOp → Cop.binary_operation
  | .bitAnd => .Oand | .bitOr => .Oor | .bitXor => .Oxor

theorem bit_correct (ce : Ctypes.composite_env) (m : mem) (op : BitOp)
    {k : IntKind} (wide : promoteInt k = k) (x y : Int) :
    Cop.sem_binary_operation ce (bitOperator op)
      (intValue k x) (intType k) (intValue k y) (intType k) m = some (intValue k (bitAt op k x y)) := by
  rw [bitAt, value_convert wide, bits_mod, bits_mod]
  cases k <;> try contradiction
  case s32 | u32 =>
    change _ = some (represent (bitValue op (x % 4294967296).toNat (y % 4294967296).toNat))
    rw [← word_bits, ← word_bits]
    cases op <;> rfl
  case s64 | u64 =>
    change _ = some (val.Vlong (longWord (bitValue op (x % 18446744073709551616).toNat
      (y % 18446744073709551616).toNat)))
    rw [← long_bits, ← long_bits]
    cases op <;> rfl

private theorem mask {x n : Nat} (r : x < 2^n) :
    (x ^^^ (2^n - 1)) = 2^n - 1 - x := by
  have h := congrArg BitVec.toNat (BitVec.xor_allOnes (x := BitVec.ofNat n x))
  simpa only [BitVec.toNat_xor, BitVec.toNat_allOnes, BitVec.toNat_not,
    BitVec.toNat_ofNat, Nat.mod_eq_of_lt r] using h

theorem word_not (x : Int) : Integers.Int.not (word x) = word (-x - 1) := by
  change word (Int.ofNat ((word x).val ^^^ (2^32 - 1))) = _
  rw [word_bits, mask (by change _ < 4294967296; omega)]
  apply word_congr
  change (Int.ofNat (4294967295 - (x % 4294967296).toNat)) % 4294967296 = _
  simp only [Int.ofNat_eq_natCast]
  omega

theorem long_not (x : Int) : Integers.Int64.not (longWord x) = longWord (-x - 1) := by
  change longWord (Int.ofNat ((longWord x).val ^^^ (2^64 - 1))) = _
  rw [long_bits, mask (by change _ < 18446744073709551616; omega)]
  apply long_congr
  change (Int.ofNat (18446744073709551615 - (x % 18446744073709551616).toNat)) % 18446744073709551616 = _
  simp only [Int.ofNat_eq_natCast]
  omega

def unaryOperator : UnaryIntOp → Cop.unary_operation
  | .opposite => .Oneg | .complement => .Onotint | .logicalNot => .Onotbool

theorem unary_int_correct (m : mem) (op : UnaryIntOp) {k : IntKind} {x z : Int}
    (wide : promoteInt k = k) (hx : InRange k x) (ok : unaryAt op k x = some z) :
    Cop.sem_unary_operation (unaryOperator op) (intValue k x) (intType k) m =
      some (intValue (unaryResultKind op k) z) := by
  cases op with
  | opposite =>
    change finishInt k (-x) = some z at ok
    change _ = some (intValue k z)
    rw [value_finish wide ok]
    cases k <;> try contradiction
    all_goals first
      | exact congrArg (fun i => some (val.Vint i)) (word_neg x)
      | exact congrArg (fun i => some (val.Vlong i)) (long_neg x)
  | complement =>
    change some (convertInt k (-x - 1)) = some z at ok
    cases ok
    change _ = some (intValue k _)
    rw [value_convert wide]
    cases k <;> try contradiction
    all_goals first
      | exact congrArg (fun i => some (val.Vint i)) (word_not x)
      | exact congrArg (fun i => some (val.Vlong i)) (long_not x)
  | logicalNot =>
    change some (truthInt (decide (x = 0))) = some z at ok
    cases ok
    have flag : Cop.bool_val (intValue k x) (intType k) m = some (!(eqAt k x 0)) := by
      cases k <;> rfl
    change (Cop.bool_val (intValue k x) (intType k) m).map
      (fun b => CompCert4Lean.Common.Values.Val.of_bool (!b)) = some (represent _)
    rw [flag, eq_correct hx (by cases k <;> decide), Option.map_some, Bool.not_not, of_bool_value]

end LeanC.Native
