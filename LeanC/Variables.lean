import LeanC.Context

namespace LeanC
universe v

/-- The index and the C type must match one declaration in this exact scope. -/
structure CVarRef (Γ : Type v) [CContext Γ] (α : Type) [IsCType α] where
  toNat : Nat
  declared : (CContext.bindings Γ)[toNat]? = some α

theorem CVarRef.no_empty {α} [IsCType α] (v : CVarRef DraftCtx α) : False := by
  have h := v.declared
  change ([] : List Type)[v.toNat]? = some α at h
  simp at h

theorem CVarRef.same_slot_type {Γ : Type v} [CContext Γ] {α β} [IsCType α] [IsCType β]
    (a : CVarRef Γ α) (b : CVarRef Γ β) (same : a.toNat = b.toNat) : α = β := by
  have h := a.declared
  rw [same, b.declared] at h
  exact (Option.some.inj h).symm

/-- Extending a scope shifts each existing reference by one slot. -/
def CVarRef.weaken {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    (v : CVarRef (ScopedDraft scope) α) : CVarRef (ScopedDraft (β :: scope)) α :=
  ⟨v.toNat + 1, v.declared⟩

end LeanC
