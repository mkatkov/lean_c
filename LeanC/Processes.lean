import LeanC.Context

/-! A sequential process carries its state transformation in its type.
Other process sketches still describe propositions without proving them. -/

namespace LeanC
universe u v

class CStatement (Γ : Type v) [CContext Γ] (α : Type u) where
  isStatementSound : Prop

/-- A nonempty sequence of operations. The second operation sees the
state produced by the first, including when they access the same cell.
An expression-only return needs no sequence. -/
inductive SequentialProcess {σ : Type} (Step : (σ → σ) → Type u) : (σ → σ) → Type u where
  | one {f : σ → σ} (step : Step f) : SequentialProcess Step f
  | seq {f g : σ → σ} (first : SequentialProcess Step f) (second : SequentialProcess Step g) :
      SequentialProcess Step (fun s => g (f s))

/-- Interpret the same ordered operations as syntax, usage or charges. -/
def SequentialProcess.fold {σ : Type} {Step : (σ → σ) → Type u} {R : Type v}
    (leaf : ∀ {f}, Step f → R) (combine : R → R → R)
    {f} (p : SequentialProcess Step f) : R :=
  match f, p with
  | _, .one op => leaf op
  | _, .seq a b => combine (a.fold leaf combine) (b.fold leaf combine)

/-- WHAT binary branching is: `if α then TrueBranch else FalseBranch`
(`α` the guard proposition). WHY only binary: `if/else` covers every
finite branch (`switch` desugars to nested binary). -/
inductive BinaryBranchingProcess (Γ : Type v) [CContext Γ] (α : Prop)
  ( TrueBranch : Type u) [CStatement Γ TrueBranch]
  (FalseBranch : Type u) [CStatement Γ FalseBranch] where
| mk : BinaryBranchingProcess Γ α TrueBranch FalseBranch

instance {α : Prop} {Γ : Type v} [CContext Γ]
  { TrueBranch : Type u } [CStatement Γ TrueBranch]
  {FalseBranch : Type u} [CStatement Γ FalseBranch] : CStatement Γ (BinaryBranchingProcess Γ α TrueBranch FalseBranch ) where
  isStatementSound :=
    (CStatement.isStatementSound Γ (α := TrueBranch)) ∧
      (CStatement.isStatementSound Γ (α := FalseBranch))

end LeanC
