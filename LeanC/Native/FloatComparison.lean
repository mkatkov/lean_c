import LeanC.Native.FloatUnary

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.FloatModel LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Lib
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754
attribute [local instance] Binary.binary64_normalize_certificate_proof Binary.binary32_normalize_certificate_proof

private def orderCode : comparison → Int
  | .Lt => -1 | .Eq => 0 | .Gt => 1

private theorem z_order (x y : Z) :
    orderInt (intOfZ x) (intOfZ y) = orderCode (ZArith.BinInt.Z.compare x y) := by
  let a := intOfZ x
  let b := intOfZ y
  change (if decide (a = b) then (0 : Int) else if decide (a < b) then -1 else 1) =
    orderCode (if a < b then .Lt else if a = b then .Eq else .Gt)
  simp only [decide_eq_true_eq]
  split <;> split <;> first | rfl | omega

private theorem pos_order (x y : positive) :
    orderInt (posToNat x) (posToNat y) = orderCode (PArith.BinPos.Pos.compare_cont .Eq x y) := by
  let a := posToNat x
  let b := posToNat y
  change (if decide ((a : Int) = b) then (0 : Int) else if decide ((a : Int) < b) then -1 else 1) =
    orderCode (if a < b then .Lt else if a = b then .Eq else .Gt)
  simp only [decide_eq_true_eq, Int.ofNat_inj, Int.ofNat_lt]
  split <;> split <;> first | rfl | omega

private theorem mag_order (m n : positive) (e f : Z) :
    orderMagnitude (posToNat m) (intOfZ e) (posToNat n) (intOfZ f) =
      orderCode (match ZArith.BinInt.Z.compare e f with
        | .Eq => PArith.BinPos.Pos.compare_cont .Eq m n
        | c => c) := by
  have eq : ZArith.BinInt.Z.compare e f =
      (if intOfZ e < intOfZ f then .Lt else if intOfZ e = intOfZ f then .Eq else .Gt) := rfl
  unfold orderMagnitude
  rw [pos_order, z_order, eq]
  by_cases h : intOfZ e = intOfZ f
  · rw [ite_eq_left (decide_eq_true h), ite_eq_right (by omega), ite_eq_left h]
  · rw [ite_eq_right (show ¬ decide (intOfZ e = intOfZ f) = true by simpa using h)]
    rw [ite_eq_right h]
    split <;> rfl

private theorem full_order (fmt : BinaryFloatFormat) (x y : Binary.full_float) :
    floatOrder (fullClass x) (fullClass y) = (fullCompare fmt x y).map orderCode := by
  cases x with
  | F754_zero s | F754_infinity s | F754_nan s _ =>
    cases y with
    | F754_zero t | F754_infinity t | F754_nan t _ | F754_finite t _ _ =>
      cases s <;> cases t <;> rfl
  | F754_finite s m e =>
    cases y with
    | F754_zero t | F754_infinity t | F754_nan t _ => cases s <;> cases t <;> rfl
    | F754_finite t n f =>
      cases s <;> cases t <;> try rfl
      all_goals
        simp only [fullClass, floatOrder]
        rw [mag_order]
        simp only [fullCompare, Binary.FF2B_unchecked, Binary.Bcompare, Binary.B2BSN,
          BinarySingleNaN.Bcompare, BinarySingleNaN.B2SF, BinarySingleNaN.SFcompare,
          Floats.Model.Rocq.Coq.Floats.SpecFloat.SFcompare,
          Floats.Model.Rocq.Coq.Floats.SpecFloat.zcompare,
          Floats.Model.Rocq.Coq.Floats.SpecFloat.posCompare]
        cases ZArith.BinInt.Z.compare e f <;> cases PArith.BinPos.Pos.compare_cont .Eq m n <;> rfl

private def portCmp : CmpOp → Integers.comparison
  | .equalTo => .Ceq | .differentFrom => .Cne | .lessThan => .Clt
  | .atMost => .Cle | .greaterThan => .Cgt | .atLeast => .Cge

private theorem float_test (op : CmpOp) (ord : Option comparison) :
    floatTest op (ord.map orderCode) = Floats.cmp_of_comparison (portCmp op) ord := by
  cases ord with
  | none => cases op <;> rfl
  | some c => cases c <;> cases op <;> rfl

variable {fmt : BinaryFloatFormat}

theorem float_comparison (ce : Ctypes.composite_env) (m : CompCert4Lean.Common.Memory.mem)
    (op : CmpOp) {x y : FloatObservation} {l r : BitVec fmt.width}
    (left : FloatRep fmt x l) (right : FloatRep fmt y r) :
    Cop.sem_binary_operation ce (compareOp op)
      (floatValue fmt l) (floatType fmt) (floatValue fmt r) (floatType fmt) m =
        some (represent (compareFloat op fmt x y)) := by
  rw [compareFloat, left.decoded, right.decoded, ← decoded_class, ← decoded_class,
    full_order fmt, float_test, ← of_bool_value]
  cases fmt <;> cases op <;> rfl

variable {Γ : Type u} [CContext Γ] {Input : Type v} {bindings : Input → IntegerBindings}
    {f g : Input → FloatObservation}

def floatCompareCode (op : CmpOp) (l r : expr) :=
  expr.Ebinop (compareOp op) l r (intType .s32)

theorem ScalarRunIn.compare {P l r x y} (op : CmpOp)
    (lt : typeof l = floatType fmt) (rt : typeof r = floatType fmt)
    (left : ScalarRunIn P l (.floating fmt) (.floatResult x))
    (right : ScalarRunIn P r (.floating fmt) (.floatResult y)) :
    ScalarRunIn P (floatCompareCode op l r) (.integer (.fixed .s32))
      (.integerResult (compareFloat op fmt x y)) := by
  obtain ⟨_, hx, lhs⟩ := left
  obtain ⟨_, hy, rhs⟩ := right
  constructor
  · change InRange .s32 (truthInt _)
    unfold truthInt
    split <;> decide
  intro ge e le m init
  apply binary_exact _ (lhs init) (rhs init)
  rw [lt,rt]
  exact float_comparison _ _ op hx hy

/-- Operands at their common precision, with certificates for both conversions. -/
def FloatCode.compareConverted (op : CmpOp) {src dst : BinaryFloatFormat}
    {a : CheckedScalarExpr Γ bindings (.floating src) f}
    {b : CheckedScalarExpr Γ bindings (.floating dst) g}
    (l : FloatCode (a.floatCast (commonFloatFormat src dst)))
    (r : FloatCode (b.floatCast (commonFloatFormat src dst))) :
    ScalarIntegerCode (a.floatCompare op b) :=
  ⟨floatCompareCode op l.code r.code,rfl,
    fun i => ScalarRunIn.compare op l.type_correct r.type_correct (l.evaluate i) (r.evaluate i)⟩

end LeanC.Native
