import LeanC.ExprUsage
import LeanC.Verification

/-!
LeanC construction is independent of the implementation language.
The resource proof concerns the very expression used in the value proof.
-/
namespace LeanC

theorem constant_work (t : StepCost) (m : CellCost) (h : ∀ n, t.val n ≤ t.val 0) :
    SourceRequirement.time TimeComplexity_O1 t m :=
  BigO.const_le_one t.val h

theorem constant_cells (t : StepCost) (m : CellCost) (h : ∀ n, m.val n ≤ m.val 0) :
    SourceRequirement.memory MemoryComplexity_O1 t m :=
  BigO.const_le_one m.val h

/-- Prove constant growth or a concrete numeric cap by reduction.
Introduce size variables so a calculation at zero alone cannot suffice. -/
macro "sourceCosts" : term => `(by
  repeat' first
    | assumption
    | exact True.intro
    | apply And.intro
    | exact constant_work _ _ (fun _ => Nat.le_refl _)
    | exact constant_cells _ _ (fun _ => Nat.le_refl _)
    | exact Nat.le_of_ble_eq_true rfl
    | intro
  done)

/-- Infer the standard bounds and check any additional requirements.
A supplied proof can also cover a nonconstant cost. -/
macro "sourceResources" : term => `(by
  first
  | assumption
  | exact CExpr.ResourceProof.derive sourceCosts sourceCosts)

variable {scope : List Type} {I : Type u}

/-- A derivation in the signed arithmetic fragment contains no call or
loop. The cost proof works even when the expression is a variable in Lean. -/
theorem I32EvaluatesIn.constant {Γ : Type v} [CContext Γ]
    {env : I32Bindings Γ} {e : CExpr Γ CInt32Type} {z : Int}
    (run : I32EvaluatesIn env e z) :
    exprCallsO1Time e ∧ exprCallsO1Mem e := by
  induction run with
  | var | literal => exact ⟨True.intro,True.intro⟩
  | neg _ _ ih => exact ih
  | add _ _ _ left right | sub _ _ _ left right | mul _ _ _ left right
  | div _ _ _ left right | rem _ _ _ _ left right =>
    exact ⟨⟨left.1,right.1⟩,⟨left.2,right.2⟩⟩

/-- A source-only contract on the original CExpr. The domain must be
inhabited. No target membership, destination or compiler proof is required. -/
structure CExpr.DefinedI32 (ctx : ScopedDraft scope) (e : CExpr (ScopedDraft scope) CInt32Type)
    (bindings : I → I32Bindings (ScopedDraft scope)) (result : I → Int) : Prop where
  resources : CExpr.ResourceProof ctx e
  domain : Nonempty I
  value : ∀ i, I32EvaluatesIn (bindings i) e (result i)

/-- Construct a verified expression in the source language. -/
theorem CExpr.constructI32 [Nonempty I] (ctx : ScopedDraft scope)
    (e : CExpr (ScopedDraft scope) CInt32Type) {bindings : I → I32Bindings (ScopedDraft scope)}
    {result : I → Int} (defined : ∀ i, I32EvaluatesIn (bindings i) e (result i))
    (resources : CExpr.ResourceProof ctx e := by exact sourceResources) :
    e.DefinedI32 ctx bindings result :=
  ⟨resources,inferInstance,defined⟩

/-- Every fixed, defined signed arithmetic tree meets both constant
bounds. The program author provides only the source evaluation proof. -/
theorem CExpr.constructConstantI32 [Nonempty I] (e : CExpr (ScopedDraft scope) CInt32Type)
    {bindings : I → I32Bindings (ScopedDraft scope)} {result : I → Int}
    (defined : ∀ i, I32EvaluatesIn (bindings i) e (result i)) :
    e.DefinedI32 (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) bindings result := by
  obtain ⟨i⟩ := (inferInstance : Nonempty I)
  obtain ⟨time,mem⟩ := (defined i).constant
  exact e.constructI32 _ defined (.ofAdmission
    (ScopedDraft.admits_requiring (ScopedDraft.constant_time ⟨trivial,trivial⟩ time)
      (exprMemSpec e mem).toCostInClass))

end LeanC
