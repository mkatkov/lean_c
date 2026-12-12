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
end LeanC.Native.Resource
