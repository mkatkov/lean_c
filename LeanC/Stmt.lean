import LeanC.Processes
import LeanC.Expr

namespace LeanC

/-- The original expressions of one same-type assignment. The particular
operation witness must also establish a writable destination and a defined
value. This record is the projection used by costs and call collection. -/
structure CAssign (scope : List Type) where
  type : Type
  [decl : IsCType type]
  dest : CExpr (ScopedDraft scope) type
  rhs : CExpr (ScopedDraft scope) type

/-- A family of proved updates followed by a typed observation. Both
indices are inferred from the supplied operations. Only a supported
family with source admission can become an executable function. -/
structure CReturn {σ β : Type} (Step : (σ → σ) → Type u) (Read : (σ → β) → Type v)
    (update : σ → σ) (observe : σ → β) where
  action : SequentialProcess Step update
  result : Read observe

def CReturn.run {σ β : Type} {Step : (σ → σ) → Type u} {Read : (σ → β) → Type v}
    {update : σ → σ} {observe : σ → β} (_body : CReturn Step Read update observe) (s : σ) : σ × β :=
  (update s, observe (update s))

/-- Declarations still need a value-level construction. -/
inductive CDecl where | mk

instance {Γ : Type v} [CContext Γ] : CStatement Γ CDecl where
  isStatementSound := True

end LeanC
