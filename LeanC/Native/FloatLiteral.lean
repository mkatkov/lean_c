import LeanC.Clight.Float
import LeanC.Native.Certificate

namespace LeanC.Native
open LeanC.Clight
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Cfrontend
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def floatType : BinaryFloatFormat → Ctypes.type
  | .binary32 => .Tfloat .F32 Ctypes.noattr
  | .binary64 => .Tfloat .F64 Ctypes.noattr

/-- The port's native float carriers contain the complete bit vector. -/
def floatValue : (fmt : BinaryFloatFormat) → BitVec fmt.width → val
  | .binary32, bits => .Vsingle ⟨bits⟩
  | .binary64, bits => .Vfloat ⟨bits⟩

def floatConstant : (fmt : BinaryFloatFormat) → BitVec fmt.width → expr
  | .binary32, bits => .Econst_single ⟨bits⟩ (floatType .binary32)
  | .binary64, bits => .Econst_float ⟨bits⟩ (floatType .binary64)

/-- A bit observation is reflexive even for NaNs and distinguishes ±0. -/
def observeFloat : (fmt : BinaryFloatFormat) → val → Option (BitVec fmt.width)
  | .binary32, .Vsingle s => some s.bits
  | .binary64, .Vfloat d => some d.bits
  | _, _ => none

theorem observe_float {fmt : BinaryFloatFormat} {bits : BitVec fmt.width} {v : val} :
    observeFloat fmt v = some bits ↔ v = floatValue fmt bits := by
  cases fmt <;> cases v <;> simp [observeFloat, floatValue]
  all_goals constructor <;> intro eq <;> cases eq <;> rfl

theorem float_constant_exact (fmt : BinaryFloatFormat) (bits : BitVec fmt.width) ge e le m :
    ExactValue ge e le m (floatConstant fmt bits) (floatValue fmt bits) := by
  cases fmt <;> intro v <;> constructor
  all_goals first
    | rintro rfl; first | exact .const_float _ _ | exact .const_single _ _
    | intro ev
      cases ev with
      | eval_Elvalue _ _ _ _ _ loc _ => cases loc
      | _ => rfl

variable {Γ : Type u} [CContext Γ] {fmt : BinaryFloatFormat}

structure FloatLiteralCorrect (source : CExpr Γ (CFloatType fmt.size))
    (bits : BitVec fmt.width) (code : expr) : Prop where
  source_bits : FloatModel.sourceBits? source = some (fmt, (bits.toNat : Int))
  type_correct : typeof code = floatType fmt
  evaluate : ∀ ge e le m v, eval_expr ge e le m code v ↔ observeFloat fmt v = some bits

def certifyFloatLiteral (Γ : Type u) [CContext Γ] (a : FloatLiteral fmt) :
    { code : expr // FloatLiteralCorrect (fmt := fmt) (a.expr Γ) a.bits code } := by
  refine ⟨floatConstant fmt a.bits, rfl, ?_, ?_⟩
  · cases fmt <;> rfl
  · intro ge e le m v
    exact (float_constant_exact fmt a.bits ge e le m v).trans observe_float.symm

/-- The public literal constructor and the checked literal deliver the same
expression for every possible bit vector. -/
theorem float_literal_coverage (Γ : Type u) [CContext Γ] (fmt : BinaryFloatFormat)
    (bits : BitVec fmt.width) :
    FloatLiteralCorrect (fmt := fmt)
      (.lit (.floatBits fmt bits rfl) rfl : CExpr Γ (CFloatType fmt.size)) bits
      (certifyFloatLiteral Γ (fmt := fmt) ⟨bits⟩).val :=
  (certifyFloatLiteral Γ (fmt := fmt) ⟨bits⟩).property

end LeanC.Native
