import LeanC.ExprCalls

/-!
Suppose a callee has one source activation price per input length.
Can a single use of that slot charge the activation at the actual
argument size under an arbitrary source resource? Use the existing
`coversCall` obligation on the actual activation. An existing requirement
cannot be discharged just by installing a new price.
-/

namespace LeanC.SizedCall

variable {I : Type u} {R : Type} [CResourceType R] [CResource R]
    {scope slots : List Type} {α : Type} [IsCType α]

/-- A local change of the call model for one use. Apply only in the
caller's scope. This does not resolve calls or check the size map. -/
def quote (slot : Nat) (body : Nat → SourceCosts) (size : I → Nat) (i : I)
    (model : SourceCharges R) : SourceCharges R :=
  { model with invoke := fun scope site =>
    if site.slot = slot then body (size i) model else model.invoke scope site }

/-- Price one occurrence of an isolated call. Reuse the expression fold
for every operand and dispatch. The context's earlier obligations still
apply to the original call, including any nested calls. A singleton
inventory prevents accidentally repricing a nested use of this slot. -/
def useCost (call : CExpr (ScopedDraft scope) α)
    (site : CallSite) (_single : exprCalls call = [site]) (body : Nat → SourceCosts)
    (n : Nat) : SourceCosts :=
  fun p => call.operationCharges none (quote site.slot body id n p)

end LeanC.SizedCall
