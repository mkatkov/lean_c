import LeanC.Native.IntegerValues

namespace LeanC.Native
open LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (intOfZ zOfInt intOfZ_zOfInt)
open CompCert4Lean.Lib
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The source guards signed overflow. After promotion, wrapping an unsigned
answer does not change the underlying CompCert register. -/
theorem value_convert {k : IntKind} (wide : promoteInt k = k) (z : Int) :
    intValue k (convertInt k z) = intValue k z := by
  cases k <;> try contradiction
  case s32 => exact congrArg val.Vint (word_congr (convert_mod .s32 z))
  case u32 => exact congrArg val.Vint (word_congr (convert_mod .u32 z))
  case s64 => exact congrArg val.Vlong (long_congr (convert_mod .s64 z))
  case u64 => exact congrArg val.Vlong (long_congr (convert_mod .u64 z))

theorem value_finish {k : IntKind} {x z : Int} (wide : promoteInt k = k)
    (ok : finishInt k x = some z) : intValue k z = intValue k x := by
  cases k <;> try contradiction
  all_goals first
    | cases (checkInt_some.mp ok).1; rfl
    | cases Option.some.inj ok; exact value_convert wide _

theorem long_neg (x : Int) : Integers.Int64.neg (longWord x) = longWord (-x) := by
  have eq := Integers.Int64.eqm_samerepr_proof _ _
    (Zbits.eqmod_neg _ _ _ (Integers.Int64.eqm_unsigned_repr_proof (zOfInt x)))
  change longWord (-intOfZ (zOfInt x)) = Integers.Int64.neg (longWord x) at eq
  rw [intOfZ_zOfInt] at eq
  exact eq.symm

theorem long_add (x y : Int) : Integers.Int64.add (longWord x) (longWord y) = longWord (x + y) := by
  have eq := Integers.Int64.eqm_samerepr_proof _ _ (Integers.Int64.eqm_add_proof _ _ _ _
    (Integers.Int64.eqm_unsigned_repr_proof (zOfInt x)) (Integers.Int64.eqm_unsigned_repr_proof (zOfInt y)))
  change longWord (intOfZ (zOfInt x) + intOfZ (zOfInt y)) = Integers.Int64.add (longWord x) (longWord y) at eq
  rw [intOfZ_zOfInt, intOfZ_zOfInt] at eq
  exact eq.symm

theorem long_sub (x y : Int) : Integers.Int64.sub (longWord x) (longWord y) = longWord (x - y) := by
  rw [Integers.Int64.sub_add_opp_proof, long_neg, long_add, Int.sub_eq_add_neg]

theorem long_mul (x y : Int) : Integers.Int64.mul (longWord x) (longWord y) = longWord (x * y) := by
  have eq := Integers.Int64.eqm_samerepr_proof _ _ (Integers.Int64.eqm_mult_proof _ _ _ _
    (Integers.Int64.eqm_unsigned_repr_proof (zOfInt x)) (Integers.Int64.eqm_unsigned_repr_proof (zOfInt y)))
  change longWord (intOfZ (zOfInt x) * intOfZ (zOfInt y)) = Integers.Int64.mul (longWord x) (longWord y) at eq
  rw [intOfZ_zOfInt, intOfZ_zOfInt] at eq
  exact eq.symm

def ringOperator : RingOp → Cop.binary_operation
  | .sumOp => .Oadd | .differenceOp => .Osub | .productOp => .Omul

theorem ring_correct (ce : Ctypes.composite_env) (m : mem) (op : RingOp)
    {k : IntKind} {x y z : Int} (wide : promoteInt k = k)
    (hx : InRange k x) (hy : InRange k y) (ok : ringAt op k x y = some z) :
    Cop.sem_binary_operation ce (ringOperator op)
      (intValue k x) (intType k) (intValue k y) (intType k) m = some (intValue k z) := by
  rw [ringAt, convert_preserves hx, convert_preserves hy] at ok
  rw [value_finish wide ok]
  cases k <;> try contradiction
  all_goals
    cases op <;> first
      | exact congrArg (fun i => some (val.Vint i)) (word_add x y)
      | exact congrArg (fun i => some (val.Vint i)) (word_sub x y)
      | exact congrArg (fun i => some (val.Vint i)) (word_mul x y)
      | exact congrArg (fun i => some (val.Vlong i)) (long_add x y)
      | exact congrArg (fun i => some (val.Vlong i)) (long_sub x y)
      | exact congrArg (fun i => some (val.Vlong i)) (long_mul x y)

end LeanC.Native
