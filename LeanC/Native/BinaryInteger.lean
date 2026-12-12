import LeanC.Native.Integer

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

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

def target (op : BinaryInteger k j d) : Cop.binary_operation :=
  match op with
  | .ring a _ => ringOperator a
  | .division a _ => divOperator a
  | .bitwise a _ => bitOperator a
  | .compare a _ => compareOp a
  | .shift a _ => shiftOperator a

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

theorem correct (op : BinaryInteger k j d) (a : InRange k x) (b : InRange j y)
    (ok : op.Apply x y z) (ce : Ctypes.composite_env) (m : mem) :
    InRange d z ∧ Cop.sem_binary_operation ce op.target (intValue k x) (intType k)
      (intValue j y) (intType j) m = some (intValue d z) := by
  cases op with
  | ring u w => exact ⟨finish_range ok,ring_correct ce m u w a b ok⟩
  | division u w =>
    obtain ⟨safe,rfl⟩ := ok
    exact ⟨division_range u a b safe,division_correct ce m u w a b safe⟩
  | bitwise u w =>
    obtain rfl := ok
    exact ⟨convert_range _ _,bit_correct ce m u w x y⟩
  | compare u w =>
    obtain rfl := ok
    exact ⟨truthInt_range _,comparison_correct ce m u w a b⟩
  | shift u w => exact ⟨shift_range a ok,shift_correct ce m u _ w a ok⟩

end BinaryInteger
end LeanC.Native.Resource
