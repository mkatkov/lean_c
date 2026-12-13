import LeanC.Clight.Integer
import LeanC.ExprUsage

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel

/-- Select a binary rule from IntegerTerm after the operand conversions.
A shift has a separate count type. Logical operators use short circuiting. -/
inductive BinaryInteger : IntKind → IntKind → IntKind → Type where
  | ring {k} (op : RingOp) (wide : promoteInt k = k) : BinaryInteger k k k
  | division {k} (op : DivOp) (wide : promoteInt k = k) : BinaryInteger k k k
  | bitwise {k} (op : BitOp) (wide : promoteInt k = k) : BinaryInteger k k k
  | compare {k} (op : CmpOp) (wide : promoteInt k = k) : BinaryInteger k k .s32
  | shift {k j} (op : ShiftOp) (wide : promoteInt k = k) : BinaryInteger k j k

namespace BinaryInteger
variable {k j d : IntKind} {Γ : Type u} [CContext Γ] {x y z : Int}

def source (op : BinaryInteger k j d) (l : CExpr Γ (IntegerDecl.fixed k).type)
    (r : CExpr Γ (IntegerDecl.fixed j).type) : CExpr Γ (IntegerDecl.fixed d).type :=
  match op with
  | .ring a w => IntegerTerm.ringExpr a _ w l r
  | .division a w => IntegerTerm.divisionExpr a _ w l r
  | .bitwise a w => IntegerTerm.bitExpr a _ w l r
  | .compare a _ => IntegerTerm.comparisonExpr a _ l r
  | .shift a w => IntegerTerm.shiftExpr a _ _ w l r

def Apply (op : BinaryInteger k j d) (x y z : Int) : Prop :=
  match op with
  | .ring a _ => ringAt a k x y = some z
  | .division a _ => DivisionSafe k x y ∧ z = divValue a x y
  | .bitwise a _ => z = bitAt a k x y
  | .compare a _ => z = truthInt (compareValues a x y)
  | .shift a _ => shiftAt a k x y = some z

/-- On pure operands these are exactly the existing source rules. -/
theorem agrees (op : BinaryInteger k j d) {env : IntegerBindings}
    {l : IntegerTerm Γ (.fixed k)} {r : IntegerTerm Γ (.fixed j)}
    (a : l.Evaluates env x) (b : r.Evaluates env y) (ok : op.Apply x y z) :
    ∃ t : IntegerTerm Γ (.fixed d), t.expr = op.source l.expr r.expr ∧ t.Evaluates env z := by
  cases op with
  | ring u w => exact ⟨_,rfl,.ring u w a b ok⟩
  | division u w =>
    obtain ⟨safe,rfl⟩ := ok
    exact ⟨_,rfl,.division u w a b safe⟩
  | bitwise u w =>
    obtain rfl := ok
    exact ⟨_,rfl,.bitwise u w a b⟩
  | compare u w =>
    obtain rfl := ok
    exact ⟨_,rfl,.compare u w a b⟩
  | shift u w => exact ⟨_,rfl,.shift u w a b ok⟩

set_option maxHeartbeats 1200000 in
/-- The existing operator constructors charge both operands, including
any calls, and one unit of work for the operator itself. -/
theorem charges (op : BinaryInteger k j d)
    (l : CExpr Γ (IntegerDecl.fixed k).type) (r : CExpr Γ (IntegerDecl.fixed j).type) (n : Nat) :
    exprTimeFn (op.source l r) n = exprTimeFn l n + exprTimeFn r n + 1 ∧
    exprMemFn (op.source l r) n = max (exprMemFn l n) (exprMemFn r n) := by
  cases op with
  | ring a w | division a w | bitwise a w | shift a w =>
    cases k <;> try contradiction
    all_goals cases a <;> exact ⟨rfl,rfl⟩
  | compare a _ => cases a <;> exact ⟨rfl,rfl⟩

end BinaryInteger

namespace WideSum

def add : BinaryInteger .s64 .s64 .s64 := .ring .sumOp rfl

/-- Widen the two signed inputs before addition. All conversions, including
those applied to call results, are part of the original expression. -/
def source {scope : List Type} (l r : CExpr (ScopedDraft scope) CInt32Type) :=
  add.source (.cast l (.integer .I64 true)) (.cast r (.integer .I64 true))

theorem sum_range {x y} (hx : InRange .s32 x) (hy : InRange .s32 y) : InRange .s64 (x + y) := by
  change -2147483648 ≤ x ∧ x < 2147483648 at hx
  change -2147483648 ≤ y ∧ y < 2147483648 at hy
  change -9223372036854775808 ≤ x + y ∧ x + y < 9223372036854775808
  omega

/-- No signed overflow or narrowing is possible on this source domain. -/
theorem apply_iff {x y z} (hx : InRange .s32 x) (hy : InRange .s32 y) :
    add.Apply (convertInt .s64 x) (convertInt .s64 y) z ↔ z = x + y := by
  have fits {a} (h : InRange .s32 a) : InRange .s64 a := by
    change -2147483648 ≤ a ∧ a < 2147483648 at h
    change -9223372036854775808 ≤ a ∧ a < 9223372036854775808
    omega
  rw [convert_preserves (fits hx),convert_preserves (fits hy)]
  change ringAt .sumOp .s64 x y = some z ↔ _
  have ok : ringAt .sumOp .s64 x y = some (x + y) := by
    rw [ringAt,convert_preserves (fits hx),convert_preserves (fits hy)]
    exact checkInt_some.mpr ⟨rfl,sum_range hx hy⟩
  rw [ok,Option.some.injEq,eq_comm]

theorem charges {scope : List Type} (l r : CExpr (ScopedDraft scope) CInt32Type) (n : Nat) :
    exprTimeFn (source l r) n = exprTimeFn l n + 1 + (exprTimeFn r n + 1) + 1 ∧
    exprMemFn (source l r) n = max (exprMemFn l n) (exprMemFn r n) :=
  ⟨rfl,rfl⟩

end WideSum
end LeanC.Native.Resource
