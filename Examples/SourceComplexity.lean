import LeanC.ExprResource
import LeanC.Func
import Examples.ComplexityLinear
import Examples.Resources

/-!
The complexity proof for a + f(x) uses only the source model.
The declared work of f is an assumption until a program discharges it.
-/
namespace Examples.SourceComplexity
open LeanC

abbrev slots := [CInt32Type, CInt32Type]
abbrev Scope := ScopedDraft slots
def a : CExpr Scope CInt32Type := .var ⟨0,rfl⟩
def x : CExpr Scope CInt32Type := .var ⟨1,rfl⟩
abbrev params := CVarScope.cons CInt32Type .nil
def prototype : CFunctionType params false CInt32Type := .mk

def applyOne (f : CFunc.{0}) (arg : CExpr Scope CInt32Type) : CExpr Scope CInt32Type :=
  f.invoke prototype (fun i => by
    match i with
    | ⟨0,_⟩ => exact arg
    | ⟨j+1,h⟩ => exact False.elim (by simp at h))

def sum (f : CFunc.{0}) := CExpr.binop CAddOp.add a (applyOne f x)

/-- Count invocation sites on a path through the expression. The
body of each callee is outside this particular measurement. -/
def sites {α : Type} [IsCType α] : CExpr Scope α → ExactCount
  | .invoke .. | .call .. => ⟨1⟩
  | _ => CResource.zero

def measured (e : CExpr Scope CInt32Type) :=
  e.costs (e.addResource (ScopedDraft.empty slots) sites)

theorem exact_costs (f : CFunc.{0}) (n : Nat) :
    let ctx := measured (sum f)
    (ctx.store.get .head : StepCost).val n = f.declaredTime n + 4 ∧
    (ctx.store.get (.tail .head) : CellCost).val n = f.declaredMem n ∧
    (ctx.store.get (.tail (.tail .head)) : ExactCount).val = 1 := by
  refine ⟨?_,?_,rfl⟩
  · change 1 + (1 + (f.declaredTime n + 1)) + 1 = _
    omega
  · change max (max 0 (max 0 (f.declaredMem n))) 0 = _
    simp

/-- The class can be supplied by the client. No enumeration of
growth rates or constant-time assumption about the call is needed. -/
theorem growth (f : CFunc.{0}) {g : Nat → Nat} (h : BigO f.declaredTime g) :
    BigO (exprTimeFn (sum f)) g := by
  obtain ⟨c,N,bound⟩ := h
  refine ⟨c+4,N,fun n hn => ?_⟩
  rw [← ((sum f).standard n).1]
  change ((measured (sum f)).store.get .head : StepCost).val n ≤ _
  rw [(exact_costs f n).1, Nat.add_mul]
  have unit : 1 ≤ Nat.max (g n) 1 := Nat.le_max_right _ _
  have actual := bound n hn
  omega

def linear := mkLeafFunc.{0} "f" glinear (fun _ => 2)

def timeSpec : CostSpec StepCost .time TimeComplexity_linear (exprTimeCost (sum linear)) :=
  ⟨_,rfl,growth linear (BigO.refl glinear)⟩

def memorySpec : CostSpec CellCost .memory MemoryComplexity_O1 (exprMemCost (sum linear)) :=
  ⟨_,rfl,BigO.const_le_one _ (K := 2) (fun _ => Nat.le_refl _)⟩

theorem nested (n : Nat) :
    let ctx := measured (applyOne linear (applyOne linear x))
    (ctx.store.get .head : StepCost).val n = 2*n + 3 ∧
    (ctx.store.get (.tail .head) : CellCost).val n = 2 ∧
    (ctx.store.get (.tail (.tail .head)) : ExactCount).val = 2 := by
  refine ⟨?_,rfl,rfl⟩
  change 1 + (n+1) + (n+1) = _
  omega

end Examples.SourceComplexity
