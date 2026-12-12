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

def divOperator : DivOp → Cop.binary_operation
  | .quotient => .Odiv | .remainder => .Omod

private def fault (k : IntKind) (x y : Int) : Bool :=
  if k.signed then eqAt k y 0 || (eqAt k x (lowerBound k) && eqAt k y (-1)) else eqAt k y 0

private theorem no_fault {k x y} (hx : InRange k x) (hy : InRange k y)
    (safe : DivisionSafe k x y) : fault k x y = false := by
  have zero : InRange k 0 := by cases k <;> decide
  unfold fault
  rw [eq_correct hy zero, decide_eq_false safe.1]
  split
  · rename_i signed
    have low : InRange k (lowerBound k) := by cases k <;> decide
    have minus : InRange k (-1) := by cases k <;> first | decide | contradiction
    rw [eq_correct hx low, eq_correct hy minus, Bool.false_or]
    by_cases least : x = lowerBound k
    · rw [decide_eq_false (safe.2 least), Bool.and_false]
    · rw [decide_eq_false least, Bool.false_and]
  · rfl

private def quotient (k : IntKind) (x y : Int) : val :=
  match k with
  | .s64 => .Vlong (Integers.Int64.divs (longWord x) (longWord y))
  | .u64 => .Vlong (Integers.Int64.divu (longWord x) (longWord y))
  | .u32 => .Vint (Integers.Int.divu (word x) (word y))
  | _ => .Vint (Integers.Int.divs (word x) (word y))

private def remainder (k : IntKind) (x y : Int) : val :=
  match k with
  | .s64 => .Vlong (Integers.Int64.mods (longWord x) (longWord y))
  | .u64 => .Vlong (Integers.Int64.modu (longWord x) (longWord y))
  | .u32 => .Vint (Integers.Int.modu (word x) (word y))
  | _ => .Vint (Integers.Int.mods (word x) (word y))

open CompCert4Lean.Foundation.Numbers.Rocq.Coq.ZArith.BinInt
private theorem unsigned_div {x y : Int} (hx : 0 ≤ x) (hy : 0 < y) :
    Z.div (zOfInt x) (zOfInt y) = zOfInt (x.tdiv y) ∧
    Z.modulo (zOfInt x) (zOfInt y) = zOfInt (x.tmod y) := by
  simp only [Z.div, Z.modulo, intOfZ_zOfInt, Int.tdiv_eq_ediv_of_nonneg hx, Int.tmod_eq_emod_of_nonneg hx]
  change zOfInt (if y = 0 then 0 else if 0 < y then x / y else _) = _ ∧
    zOfInt (if y = 0 then x else if 0 < y then x % y else _) = _
  simp only [ite_eq_right (Int.ne_of_gt hy), ite_eq_left hy, and_self]

private theorem quotients {k x y} (nz : y ≠ 0) (wide : promoteInt k = k) (hx : InRange k x) (hy : InRange k y) :
    quotient k x y = intValue k (x.tdiv y) ∧ remainder k x y = intValue k (x.tmod y) := by
  cases k <;> try contradiction
  case s32 =>
    simp only [InRange, lowerBound, span] at hx hy
    have xfit : Fits x := by unfold Fits; omega
    have yfit : Fits y := by unfold Fits; omega
    exact ⟨congrArg val.Vint (word_div xfit yfit), congrArg val.Vint (word_rem xfit yfit)⟩
  case s64 =>
    let a := intOfZ (Integers.Int64.signed (longWord x))
    let b := intOfZ (Integers.Int64.signed (longWord y))
    change val.Vlong (longWord (a.tdiv b)) = val.Vlong (longWord (x.tdiv y)) ∧
      val.Vlong (longWord (a - intOfZ (zOfInt (intOfZ (zOfInt (a.tdiv b)) * b)))) =
        val.Vlong (longWord (x.tmod y))
    dsimp only [a, b]
    rw [signed_long hx, signed_long hy, intOfZ_zOfInt, intOfZ_zOfInt, intOfZ_zOfInt, intOfZ_zOfInt,
      Int.tmod_def, Int.mul_comm y]
    exact ⟨rfl, rfl⟩
  case u32 =>
    let a := Integers.Int.unsigned (word x)
    let b := Integers.Int.unsigned (word y)
    change val.Vint (Integers.Int.repr (Z.div a b)) = _ ∧
      val.Vint (Integers.Int.repr (Z.modulo a b)) = _
    dsimp only [a, b]
    obtain ⟨q, r⟩ := unsigned_div hx.1 (show 0 < y by have : 0 ≤ y := hy.1; omega)
    simp only [InRange, lowerBound, span] at hx hy
    rw [unsigned_word (by omega), unsigned_word (by omega), q, r]
    exact ⟨rfl, rfl⟩
  case u64 =>
    let a := Integers.Int64.unsigned (longWord x)
    let b := Integers.Int64.unsigned (longWord y)
    change val.Vlong (Integers.Int64.repr (Z.div a b)) = _ ∧
      val.Vlong (Integers.Int64.repr (Z.modulo a b)) = _
    dsimp only [a, b]
    obtain ⟨q, r⟩ := unsigned_div hx.1 (show 0 < y by have : 0 ≤ y := hy.1; omega)
    rw [unsigned_long hx, unsigned_long hy, q, r]
    exact ⟨rfl, rfl⟩

theorem division_correct (ce : Ctypes.composite_env) (m : mem) (op : DivOp)
    {k : IntKind} {x y : Int} (wide : promoteInt k = k) (hx : InRange k x) (hy : InRange k y)
    (safe : DivisionSafe k x y) :
    Cop.sem_binary_operation ce (divOperator op) (intValue k x) (intType k)
      (intValue k y) (intType k) m = some (intValue k (divValue op x y)) := by
  have machine : Cop.sem_binary_operation ce (divOperator op) (intValue k x) (intType k)
      (intValue k y) (intType k) m =
      (if fault k x y then none else some (match op with
        | .quotient => quotient k x y | .remainder => remainder k x y)) := by
    cases k <;> try contradiction
    all_goals cases op <;> rfl
  rw [machine, no_fault hx hy safe]
  obtain ⟨quot, rem⟩ := quotients safe.1 wide hx hy
  cases op <;> first | exact congrArg some quot | exact congrArg some rem

end LeanC.Native
