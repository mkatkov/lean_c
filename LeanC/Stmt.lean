import LeanC.Context
import LeanC.Processes
import LeanC.Variables
import LeanC.Expr
import LeanC.TypeClasses

/-!
# Statements — `assign/decl/return` stubs (T5)

NOTE (import direction): `Processes`/`Context` stay leaves (imported
upward, never importing `Expr`/`Func`). These stubs live here instead:
`Stmt → Expr + Processes`, `Func → Stmt`, no cycle. See friction F6.

Costs (if any) are assigned per resource type via `CContext.setResource`
+ `CResource` instances in the caller's file.
-/

namespace LeanC
universe v

/-- Marker: assignment statement. -/
inductive CAssign where | mk
/-- Marker: declaration statement. -/
inductive CDecl where | mk
/-- Marker: return statement. -/
inductive CReturn where | mk

instance {Γ : Type v} [CContext Γ] : CStatement Γ CAssign where
  isStatementSound := True

instance {Γ : Type v} [CContext Γ] : CStatement Γ CDecl where
  isStatementSound := True

instance {Γ : Type v} [CContext Γ] : CStatement Γ CReturn where
  isStatementSound := True

end LeanC
