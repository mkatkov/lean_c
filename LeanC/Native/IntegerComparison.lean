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

def eqAt (k : IntKind) (x y : Int) : Bool :=
  match k with
  | .s64 | .u64 => Integers.Int64.eq (longWord x) (longWord y)
  | _ => Integers.Int.eq (word x) (word y)

theorem eq_correct {k : IntKind} {x y : Int} (hx : InRange k x) (hy : InRange k y) :
    eqAt k x y = decide (x = y) := by
  by_cases same : x = y
  · subst y
    rw [decide_eq_true rfl]
    cases k <;> first
      | exact Integers.Int.eq_true_proof _
      | exact Integers.Int64.eq_true_proof _
  rw [decide_eq_false same]
  apply Bool.eq_false_iff.mpr
  intro eq
  have identical : intValue k x = intValue k y := by
    cases k with
    | s64 | u64 =>
      change Integers.Int64.eq (longWord x) (longWord y) = true at eq
      have spec := Integers.Int64.eq_spec_proof (longWord x) (longWord y)
      rw [ite_eq_left eq] at spec
      exact congrArg val.Vlong spec
    | _ =>
      change Integers.Int.eq (word x) (word y) = true at eq
      have spec := Integers.Int.eq_spec_proof (word x) (word y)
      rw [ite_eq_left eq] at spec
      exact congrArg val.Vint spec
  exact same (Option.some.inj ((observe_int hx).symm.trans
    ((congrArg (observeInt k) identical).trans (observe_int hy))))

private def test {P Q : Prop} (d : CompCert4Lean.Foundation.Logic.Support.Sumbool P Q) : Bool :=
  match d with
  | .left _ => true
  | .right _ => false

def lessZ (x y : CompCert4Lean.Foundation.Numbers.Rocq.Coq.Z) := test (Coqlib.zlt x y)

theorem lessZ_correct (x y : Int) : lessZ (zOfInt x) (zOfInt y) = decide (x < y) := by
  unfold lessZ
  cases Coqlib.zlt (zOfInt x) (zOfInt y) with
  | left h =>
    change intOfZ (zOfInt x) < intOfZ (zOfInt y) at h
    rw [intOfZ_zOfInt, intOfZ_zOfInt] at h
    exact (decide_eq_true h).symm
  | right h =>
    change intOfZ (zOfInt y) ≤ intOfZ (zOfInt x) at h
    rw [intOfZ_zOfInt, intOfZ_zOfInt] at h
    exact (decide_eq_false (Int.not_lt.mpr h)).symm

def ltAt (k : IntKind) (x y : Int) : Bool :=
  match k with
  | .s64 => Integers.Int64.lt (longWord x) (longWord y)
  | .u64 => Integers.Int64.ltu (longWord x) (longWord y)
  | .u32 => Integers.Int.ltu (word x) (word y)
  | _ => Integers.Int.lt (word x) (word y)

theorem lt_correct {k : IntKind} {x y : Int} (wide : promoteInt k = k)
    (hx : InRange k x) (hy : InRange k y) : ltAt k x y = decide (x < y) := by
  cases k <;> try contradiction
  case s32 =>
    change lessZ (Integers.Int.signed (word x)) (Integers.Int.signed (word y)) = _
    simp only [InRange, lowerBound, span] at hx hy
    rw [signed_word (by unfold Fits; omega), signed_word (by unfold Fits; omega), lessZ_correct]
  case u32 =>
    change lessZ (Integers.Int.unsigned (word x)) (Integers.Int.unsigned (word y)) = _
    simp only [InRange, lowerBound, span] at hx hy
    rw [unsigned_word (by omega), unsigned_word (by omega), lessZ_correct]
  case s64 =>
    change lessZ (Integers.Int64.signed (longWord x)) (Integers.Int64.signed (longWord y)) = _
    rw [signed_long hx, signed_long hy, lessZ_correct]
  case u64 =>
    change lessZ (Integers.Int64.unsigned (longWord x)) (Integers.Int64.unsigned (longWord y)) = _
    rw [unsigned_long hx, unsigned_long hy, lessZ_correct]

def compareOp : CmpOp → Cop.binary_operation
  | .equalTo => .Oeq | .differentFrom => .One | .lessThan => .Olt
  | .atMost => .Ole | .greaterThan => .Ogt | .atLeast => .Oge

open CompCert4Lean.Common.Values
theorem of_bool_value (b : Bool) : Val.of_bool b = represent (truthInt b) := by cases b <;> rfl

theorem comparison_correct (ce : Ctypes.composite_env) (m : mem) (op : CmpOp)
    {k : IntKind} {x y : Int} (wide : promoteInt k = k) (hx : InRange k x) (hy : InRange k y) :
    Cop.sem_binary_operation ce (compareOp op)
      (intValue k x) (intType k) (intValue k y) (intType k) m =
        some (represent (truthInt (compareValues op x y))) := by
  let flag := match op with
    | .equalTo => eqAt k x y | .differentFrom => !(eqAt k x y)
    | .lessThan => ltAt k x y | .atMost => !(ltAt k y x)
    | .greaterThan => ltAt k y x | .atLeast => !(ltAt k x y)
  have flip (a b : Int) : (!decide (a < b)) = decide (b ≤ a) := by
    by_cases h : a < b
    · rw [decide_eq_true h, decide_eq_false (Int.not_le.mpr h)]; rfl
    · rw [decide_eq_false h, decide_eq_true (Int.not_lt.mp h)]; rfl
  have same : flag = compareValues op x y := by
    cases op <;> simp only [flag, compareValues, eq_correct hx hy, lt_correct wide hx hy,
      lt_correct wide hy hx] <;> first | rfl | exact flip _ _
  rw [← same, ← of_bool_value]
  cases k <;> try contradiction
  all_goals cases op <;> rfl

end LeanC.Native
