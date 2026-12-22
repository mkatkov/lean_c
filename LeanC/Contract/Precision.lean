import LeanC.Contract.Scalar
import LeanC.HeapSource

/-! Numerical extensions for direct scalar returns. The model counts
internal call entry and return, and the accessible bytes in the parameter
frame. It excludes caller dispatch, hardware cycles and ABI stack padding.
The execution theorem for this model lives in LeanC.Native.Precision. -/
namespace LeanC.Contracts.Scalar
open Clight Native.Parameters

variable {ds : List ScalarDecl} {r : ScalarDecl}

/-- A direct scalar return takes an entry and a return transition. -/
def PreciseTime (steps : Nat) : Clause (ScalarDecl.Arguments ds) r.Value Unit Unit :=
  fun runs => ∀ x, runs x → 2 ≤ steps

/-- The frame contains all declared scalar parameters, including unused ones. -/
def PreciseMemory (bytes : Nat) : Clause (ScalarDecl.Arguments ds) r.Value Unit Unit :=
  fun runs => ∀ x, runs x → frameSize id ds ≤ bytes

def precise (c : Spec ds r) (steps bytes : Nat) : Spec ds r :=
  (c.extend (PreciseTime (r := r) steps)).extend (PreciseMemory (r := r) bytes)

theorem precise_iff {J : Type} {vs : J → ScalarDecl.Arguments ds} {y : J → r.Value}
    {ctx : ScopedDraft (ds.map ScalarDecl.type)} {b : ScalarDecl.Body ds r vs y}
    {c : Spec ds r} {steps bytes : Nat} :
    CFunc.VerifiedParameters ctx (precise c steps bytes) b ↔
      CFunc.VerifiedParameters ctx c b ∧ 2 ≤ steps ∧ frameSize id ds ≤ bytes := by
  rw [precise,CFunc.VerifiedParameters.extend_iff,CFunc.VerifiedParameters.extend_iff]
  constructor
  · rintro ⟨⟨h,t⟩,m⟩
    obtain ⟨i⟩ := h.expression.domain
    exact ⟨h,t _ ⟨i,rfl⟩,m _ ⟨i,rfl⟩⟩
  · exact fun ⟨h,t,m⟩ => ⟨⟨h,fun _ _ => t⟩,fun _ _ => m⟩

end LeanC.Contracts.Scalar
