import LeanC.Construction
import LeanC.CallUsage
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

def actual (arg : CExpr Scope CInt32Type) (i : Fin [CInt32Type].length) :
    @CExpr Scope _ ([CInt32Type].get i) (params.witnessAt i) := by
  match i with
  | ⟨0,_⟩ => exact arg
  | ⟨j+1,h⟩ => exact False.elim (by simp at h)

def applyOne (f : CFunc.{u}) (arg : CExpr Scope CInt32Type) : CExpr Scope CInt32Type :=
  f.invoke prototype (actual arg)

theorem usage_one (f : CFunc.{u}) (arg : CExpr Scope CInt32Type) {n ta ma tb mb : Nat}
    (operand : arg.usage n ta ma) (body : f.usage n tb mb) :
    (applyOne f arg).usage n (ta + tb + 1) (max ma mb) := by
  apply f.invoke_usage prototype (actual arg) (times := fun _ => ta) (cells := fun _ => ma) _ body
  intro i
  match i with
  | ⟨0,_⟩ => exact operand
  | ⟨j+1,h⟩ => simp at h

def sum (f : CFunc.{u}) := CExpr.binop CAddOp.add a (applyOne f x)

/-- Count invocation sites on a path through the expression. The
body of each callee is outside this particular measurement. -/
def sites {α : Type} [IsCType α] : CExpr Scope α → ExactCount
  | .invoke .. | .call .. => ⟨1⟩
  | _ => CResource.zero

def measured (e : CExpr Scope CInt32Type) :=
  e.costs (e.addResource (ScopedDraft.empty slots) sites)

theorem exact_costs (f : CFunc.{u}) (n : Nat) :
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
theorem growth (f : CFunc.{u}) {g : Nat → Nat} (h : BigO f.declaredTime g) :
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

theorem all_paths :
    ∃ kt km : Nat, ∀ n, ((sum linear).usage n).Fits (kt * max n 1) km := by
  obtain ⟨kt,km,h⟩ := (sum linear).complexity timeSpec memorySpec
  exact ⟨kt,km,fun n => by simpa using (show ((sum linear).usage n).Fits
    (kt * max n 1) (km * 1) from h n)⟩

/-- The external contract permits both calls to use their full budgets. -/
theorem nested_path (n : Nat) :
    (applyOne linear (applyOne linear x)).usage n (2*n + 3) 2 := by
  have body : linear.usage n n 2 := ⟨Nat.le_refl _,Nat.le_refl _⟩
  rw [show 2*n + 3 = 1 + n + 1 + n + 1 by omega]
  exact usage_one linear _ (usage_one linear x (ta := 1) (ma := 0) ⟨rfl,rfl⟩ body) body

theorem no_constant_budget (k : Nat) :
    ¬ ∀ n, ((applyOne linear (applyOne linear x)).usage n).Fits k 2 := by
  intro h
  have := ((h k).2 (nested_path k)).1
  omega

/-- A wrapper with a stored body invokes the external function once.
Its argument size k may be smaller than the enclosing size n. -/
def wrapper := mkFuncWithBody "wrapper" (applyOne linear x)
  (fun n => n + 2) (fun _ => 2) ⟨by
    intro n
    change 1 + n + 1 ≤ n + 2
    omega, fun _ => Nat.le_refl _⟩

theorem wrapper_path {n k t m : Nat} (size : k ≤ n) (body : linear.usage k t m) :
    (applyOne wrapper x).usage n (1 + (1 + t + 1) + 1) (max 0 (max 0 m)) := by
  have measuredBody : wrapper.usage k (1 + t + 1) (max 0 m) :=
    usage_one linear x (ta := 1) (ma := 0) ⟨rfl,rfl⟩ body
  apply wrapper.invoke_at_size prototype (actual x) (times := fun _ => 1) (cells := fun _ => 0)
    _ measuredBody _ (Nat.le_refl _)
  · intro i
    match i with
    | ⟨0,_⟩ => exact ⟨rfl,rfl⟩
    | ⟨j+1,h⟩ => simp at h
  · exact Nat.le_trans (wrapper.bodyLeDeclared.1 k) (Nat.add_le_add_right size 2)

/-- The same requirement is used by the source and the Clight constructors. -/
abbrev fast := (ScopedDraft.empty slots).requiring (.time TimeComplexity_O1)

theorem addition_accepted : fast.admits (.binop CAddOp.add a x) :=
  ScopedDraft.constant_time True.intro ⟨True.intro,True.intro⟩

/-- There is no loop in this syntax. The nested callee's contract
prevents producing code under a constant-time requirement. -/
theorem nested_rejected :
    ¬ fast.admits (applyOne linear (applyOne linear x)) := by
  intro h
  obtain ⟨k,bound⟩ := BigO.uniform ((ScopedDraft.admits_iff _ _).mp h).2
  apply no_constant_budget k
  intro n
  have work : exprTimeFn (applyOne linear (applyOne linear x)) n ≤ k * 1 := bound n
  rw [Nat.mul_one] at work
  exact ((applyOne linear (applyOne linear x)).usage_fits n).relax work (Nat.le_refl _)

theorem linear_accepted :
    ((ScopedDraft.empty slots).requiring (.time TimeComplexity_linear)).admits (sum linear) :=
  ScopedDraft.admits_requiring True.intro timeSpec.toCostInClass

/-- Source construction for every signed input on which x + 1 fits.
The only user proof here concerns the value and definedness. -/
abbrev Input := {z : Int // intFits .I32 true z = true ∧ intFits .I32 true (z + 1) = true}
instance : Nonempty Input := ⟨⟨0,rfl,rfl⟩⟩
def bindings (z : Input) : I32Bindings Scope :=
  I32Bindings.empty.set ⟨1,rfl⟩ z.val z.property.1
def inc : CExpr Scope CInt32Type := .binop CAddOp.add x (.lit (.intLit .I32 true 1 rfl) rfl)
def output (z : Input) := z.val + 1
abbrev context := fast.requiring (.memory MemoryComplexity_O1)

theorem increment : inc.DefinedI32 context bindings output :=
  inc.constructI32 context (bindings := bindings) (result := output) fun z =>
    .add (.var ⟨1,rfl⟩ rfl) (.literal rfl) z.property.2

theorem increment_bounds (n : Nat) : (inc.usage n).Fits 2 0 :=
  increment.resources.bounds n

end Examples.SourceComplexity
