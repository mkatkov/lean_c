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

def shiftOperator : ShiftOp → Cop.binary_operation
  | .shiftLeft => .Oshl | .shiftRight => .Oshr

private def shifted (op : ShiftOp) (k : IntKind) (x : Int)
    (i : Integers.Int.int) (l : Integers.Int64.int) : val :=
  match op, k with
  | .shiftLeft, .s64 | .shiftLeft, .u64 => .Vlong (Integers.Int64.shl (longWord x) l)
  | .shiftLeft, _ => .Vint (Integers.Int.shl (word x) i)
  | .shiftRight, .s64 => .Vlong (Integers.Int64.shr (longWord x) l)
  | .shiftRight, .u64 => .Vlong (Integers.Int64.shru (longWord x) l)
  | .shiftRight, .u32 => .Vint (Integers.Int.shru (word x) i)
  | .shiftRight, _ => .Vint (Integers.Int.shr (word x) i)

/-- The count can arrive in a different register width from the input.
The guard is always relative to the promoted left operand. -/
private theorem count_checked (ce : Ctypes.composite_env) (m : mem) (op : ShiftOp)
    {k : IntKind} (j : IntKind) (x : Int) {n : Int} (wide : promoteInt k = k)
    (count : 0 ≤ n ∧ n < width k) :
    Cop.sem_binary_operation ce (shiftOperator op) (intValue k x) (intType k) (intValue j n) (intType j) m =
      some (shifted op k x (word n) (longWord n)) := by
  have top : width k ≤ 64 := by cases k <;> decide
  have pos : 0 ≤ width k := by cases k <;> decide
  have small : Integers.Int.unsigned (word n) = zOfInt n := unsigned_word (by omega)
  have big : Integers.Int64.unsigned (longWord n) = zOfInt n := by
    apply unsigned_long
    change 0 ≤ n ∧ n < 18446744073709551616
    omega
  have short : (if ltAt .u32 n (width k) then some (shifted op k x (word n)
        (Integers.Int64.repr (Integers.Int.unsigned (word n)))) else none) =
      some (shifted op k x (word n) (longWord n)) := by
    rw [lt_correct rfl (by change 0 ≤ n ∧ n < 4294967296; omega)
      (by change 0 ≤ width k ∧ width k < 4294967296; omega), decide_eq_true count.2, small]
    rfl
  have long : (if ltAt .u64 n (width k) then some (shifted op k x
        (Integers.Int.repr (Integers.Int64.unsigned (longWord n))) (longWord n)) else none) =
      some (shifted op k x (word n) (longWord n)) := by
    rw [lt_correct rfl (by change 0 ≤ n ∧ n < 18446744073709551616; omega)
      (by change 0 ≤ width k ∧ width k < 18446744073709551616; omega), decide_eq_true count.2, big]
    rfl
  cases k <;> try contradiction
  all_goals cases op <;> cases j <;> first | exact short | exact long

open CompCert4Lean.Foundation.Numbers.Rocq.Coq.ZArith.BinInt
private theorem shift_left (x : Int) {n : Int} (pos : 0 ≤ n) :
    Z.shiftl (zOfInt x) (zOfInt n) = zOfInt (x * shiftScale n) := by
  rw [Z.shiftl, intOfZ_zOfInt, intOfZ_zOfInt, ite_eq_left pos]
  change zOfInt (x * (2 : Int) ^ n.toNat) = zOfInt (x * ((2 ^ n.toNat : Nat) : Int))
  rw [Int.natCast_pow]; rfl

private theorem shift_right (x : Int) {n : Int} (pos : 0 ≤ n) :
    Z.shiftr (zOfInt x) (zOfInt n) = zOfInt (x.fdiv (shiftScale n)) := by
  rw [Z.shiftr, intOfZ_zOfInt, intOfZ_zOfInt, ite_eq_left pos,
    Int.fdiv_eq_ediv_of_nonneg _ (Int.le_of_lt (scale_pos n))]
  change zOfInt (x / (2 : Int) ^ n.toNat) = zOfInt (x / ((2 ^ n.toNat : Nat) : Int))
  rw [Int.natCast_pow]; rfl

theorem shift_correct (ce : Ctypes.composite_env) (m : mem) (op : ShiftOp)
    {k : IntKind} (j : IntKind) {x n z : Int} (wide : promoteInt k = k)
    (hx : InRange k x) (ok : shiftAt op k x n = some z) :
    Cop.sem_binary_operation ce (shiftOperator op) (intValue k x) (intType k) (intValue j n) (intType j) m =
      some (intValue k z) := by
  unfold shiftAt at ok
  split at ok <;> try contradiction
  rename_i h
  have count := countOK_true.mp h
  have top : width k ≤ 64 := by cases k <;> decide
  rw [count_checked ce m op j x wide count]
  have lo := unsigned_word (x := n) (by omega)
  have hi := unsigned_long (x := n) (by change 0 ≤ n ∧ n < 18446744073709551616; omega)
  cases op with
  | shiftLeft =>
    change (if decide (0 ≤ x) then finishInt k (x * shiftScale n) else none) = some z at ok
    split at ok <;> try contradiction
    rename_i positive
    have nonneg := of_decide_eq_true positive
    rw [value_finish wide ok]
    cases k <;> try contradiction
    case s32 | u32 =>
      change some (val.Vint (Integers.Int.repr (Z.shiftl (Integers.Int.unsigned (word x))
        (Integers.Int.unsigned (word n))))) = _
      simp only [InRange, lowerBound, span] at hx
      rw [lo, unsigned_word (by omega), shift_left x count.1]
      rfl
    case s64 | u64 =>
      change some (val.Vlong (Integers.Int64.repr (Z.shiftl (Integers.Int64.unsigned (longWord x))
        (Integers.Int64.unsigned (longWord n))))) = _
      simp only [InRange, lowerBound, span] at hx
      rw [hi, unsigned_long (by change 0 ≤ x ∧ x < 18446744073709551616; omega), shift_left x count.1]
      rfl
  | shiftRight =>
    cases Option.some.inj ok
    cases k <;> try contradiction
    case s32 =>
      change some (val.Vint (Integers.Int.repr (Z.shiftr (Integers.Int.signed (word x))
        (Integers.Int.unsigned (word n))))) = _
      simp only [InRange, lowerBound, span] at hx
      rw [lo, signed_word (by unfold Fits; omega), shift_right x count.1]
      rfl
    case u32 =>
      change some (val.Vint (Integers.Int.repr (Z.shiftr (Integers.Int.unsigned (word x))
        (Integers.Int.unsigned (word n))))) = _
      simp only [InRange, lowerBound, span] at hx
      rw [lo, unsigned_word (by omega), shift_right x count.1]
      rfl
    case s64 =>
      change some (val.Vlong (Integers.Int64.repr (Z.shiftr (Integers.Int64.signed (longWord x))
        (Integers.Int64.unsigned (longWord n))))) = _
      rw [hi, signed_long hx, shift_right x count.1]
      rfl
    case u64 =>
      change some (val.Vlong (Integers.Int64.repr (Z.shiftr (Integers.Int64.unsigned (longWord x))
        (Integers.Int64.unsigned (longWord n))))) = _
      rw [hi, unsigned_long hx, shift_right x count.1]
      rfl

end LeanC.Native
