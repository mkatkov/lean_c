import LeanC.BinaryInteger
import LeanC.Native.IntegerBits
import LeanC.Native.IntegerDivision
import LeanC.Native.IntegerShift

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Memory (mem)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace BinaryInteger
variable {k j d : IntKind} {Γ : Type u} [CContext Γ] {x y z : Int}

def target (op : BinaryInteger k j d) : Cop.binary_operation :=
  match op with
  | .ring a _ => ringOperator a
  | .division a _ => divOperator a
  | .bitwise a _ => bitOperator a
  | .compare a _ => compareOp a
  | .shift a _ => shiftOperator a

/-- Pure trees, assignments and returns share the operator and result type. -/
def node (op : BinaryInteger k j d) (left right : expr) : expr :=
  .Ebinop op.target left right (intType d)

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
