/- Standalone compatibility check for the CompCert4Lean revision and toolchain in doc/clight.md. -/
import LeanC.Verification
import CompCert4Lean.Cfrontend.Clight

namespace LeanCPortCheck
open LeanC
open CompCert4Lean.Cfrontend
open CompCert4Lean.Foundation.Numbers.Rocq.Coq (posOfNat zOfInt)
open CompCert4Lean.Common.Values (val)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

def represent (x : Int) : val := .Vint (CompCert4Lean.Lib.Integers.Int.repr (zOfInt x))

def lowerVar {Γ : Type u} [CContext Γ] (ref : CVarRef Γ CInt32Type) : Clight.expr :=
  .Etempvar (posOfNat (ref.toNat + 1)) Ctypes.type_int32s

theorem var_exact {Γ : Type u} [CContext Γ] (ref : CVarRef Γ CInt32Type)
    (source : I32Bindings Γ) (ge : Clight.genv) (e : Clight.env) (le : Clight.temp_env)
    (m : CompCert4Lean.Common.Memory.mem)
    (matching : PTree.get (posOfNat (ref.toNat + 1)) le = (source.lookup ref.toNat).map represent) :
    Clight.typeof (lowerVar ref) = Ctypes.type_int32s ∧
    ∀ v, Clight.eval_expr ge e le m (lowerVar ref) v ↔
      ∃ x, I32EvaluatesIn source (.var ref) x ∧ v = represent x := by
  refine ⟨rfl, fun v => ?_⟩
  unfold lowerVar
  constructor
  · intro evaluated
    cases evaluated with
    | eval_Etempvar _ _ _ lookup =>
      rw [matching] at lookup
      obtain ⟨x, bound, eq⟩ := Option.map_eq_some_iff.mp lookup
      exact ⟨x, .var ref bound, eq.symm⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro ⟨x, sourceValue, rfl⟩
    cases sourceValue with
    | var _ bound =>
      apply Clight.eval_expr.eval_Etempvar
      rw [matching, bound]
      rfl

theorem literal_exact {Γ : Type u} [CContext Γ] (source : I32Bindings Γ)
    (x : Int) (fits : intFits .I32 true x = true) (ge : Clight.genv) (e : Clight.env)
    (le : Clight.temp_env) (m : CompCert4Lean.Common.Memory.mem) :
    let code := Clight.expr.Econst_int (CompCert4Lean.Lib.Integers.Int.repr (zOfInt x)) Ctypes.type_int32s
    Clight.typeof code = Ctypes.type_int32s ∧ ∀ v, Clight.eval_expr ge e le m code v ↔
      ∃ y, I32EvaluatesIn source (.lit (.intLit .I32 true x rfl) fits) y ∧ v = represent y := by
  refine ⟨rfl, fun v => ?_⟩
  constructor
  · intro evaluated
    cases evaluated with
    | const_int => exact ⟨x, .literal fits, rfl⟩
    | eval_Elvalue _ _ _ _ _ loc _ => cases loc
  · rintro ⟨y, sourceValue, rfl⟩
    have eq := I32EvaluatesIn.unique sourceValue (I32EvaluatesIn.literal fits)
    subst y
    exact Clight.eval_expr.const_int _ _

#print axioms literal_exact
#print axioms var_exact
end LeanCPortCheck
