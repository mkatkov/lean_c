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

abbrev params := CVarScope.cons CInt32Type .nil
abbrev Signature := CFunctionType params false CInt32Type
abbrev slots := [CInt32Type, CInt32Type, Signature, Signature]
abbrev Scope := ScopedDraft slots
def a : CExpr Scope CInt32Type := .var ⟨0,rfl⟩
def inputRef : CVarRef Scope CInt32Type := ⟨1,rfl⟩
def x : CExpr Scope CInt32Type := .var inputRef
def prototype : Signature := .mk
def linearRef : CVarRef Scope Signature := ⟨2,rfl⟩
def wrapperRef : CVarRef Scope Signature := ⟨3,rfl⟩

def actual (arg : CExpr Scope CInt32Type) (i : Fin [CInt32Type].length) :
    @CExpr Scope _ ([CInt32Type].get i) (params.witnessAt i) := by
  match i with
  | ⟨0,_⟩ => exact arg
  | ⟨j+1,h⟩ => exact False.elim (by simp at h)

def applyOne (ref : CVarRef Scope Signature) (f : CFunc.{u}) (agrees : f.signature = Signature) (arg : CExpr Scope CInt32Type) : CExpr Scope CInt32Type :=
  f.invoke ref agrees (actual arg)

theorem usage_one (f : CFunc.{u}) (agrees : f.signature = Signature) (arg : CExpr Scope CInt32Type) {n ta ma tb mb : Nat}
    (operand : arg.usage n ta ma) (body : f.usage n tb mb) :
    (applyOne linearRef f agrees arg).usage n (ta + tb + 1) (max ma mb) := by
  apply f.invoke_usage linearRef agrees (actual arg) (times := fun _ => ta) (cells := fun _ => ma) _ body
  intro i
  match i with
  | ⟨0,_⟩ => exact operand
  | ⟨j+1,h⟩ => simp at h

def sum (f : CFunc.{u}) (agrees : f.signature = Signature) := CExpr.binop CAddOp.add a (applyOne linearRef f agrees x)

/-- Count invocation sites on a path through the expression. The
body of each callee is outside this particular measurement. -/
def sites {α : Type} [IsCType α] : CExpr Scope α → ExactCount
  | .invoke .. => ⟨1⟩
  | _ => CResource.zero

def measured (e : CExpr Scope CInt32Type) :=
  e.costs (e.addResource (ScopedDraft.empty slots) sites)

theorem exact_costs (f : CFunc.{u}) (agrees : f.signature = Signature) (n : Nat) :
    let ctx := measured (sum f agrees)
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
theorem growth (f : CFunc.{u}) (agrees : f.signature = Signature) {g : Nat → Nat} (h : BigO f.declaredTime g) :
    BigO (exprTimeFn (sum f agrees)) g := by
  obtain ⟨c,N,bound⟩ := h
  refine ⟨c+4,N,fun n hn => ?_⟩
  rw [← ((sum f agrees).standard n).1]
  change ((measured (sum f agrees)).store.get .head : StepCost).val n ≤ _
  rw [(exact_costs f agrees n).1, Nat.add_mul]
  have unit : 1 ≤ Nat.max (g n) 1 := Nat.le_max_right _ _
  have actual := bound n hn
  omega

def linear := mkLeafFunc.{0} prototype glinear (fun _ => 2)

def timeSpec : CostSpec StepCost .time TimeComplexity_linear (exprTimeCost (sum linear rfl)) :=
  ⟨_,rfl,growth linear rfl (BigO.refl glinear)⟩

def memorySpec : CostSpec CellCost .memory MemoryComplexity_O1 (exprMemCost (sum linear rfl)) :=
  ⟨_,rfl,BigO.const_le_one _ (K := 2) (fun _ => Nat.le_refl _)⟩

theorem nested (n : Nat) :
    let ctx := measured (applyOne linearRef linear rfl (applyOne linearRef linear rfl x))
    (ctx.store.get .head : StepCost).val n = 2*n + 3 ∧
    (ctx.store.get (.tail .head) : CellCost).val n = 2 ∧
    (ctx.store.get (.tail (.tail .head)) : ExactCount).val = 2 := by
  refine ⟨?_,rfl,rfl⟩
  change 1 + (n+1) + (n+1) = _
  omega

theorem all_paths :
    ∃ kt km : Nat, ∀ n, ((sum linear rfl).usage n).Fits (kt * max n 1) km := by
  obtain ⟨kt,km,h⟩ := (sum linear rfl).complexity timeSpec memorySpec
  exact ⟨kt,km,fun n => by simpa using (show ((sum linear rfl).usage n).Fits
    (kt * max n 1) (km * 1) from h n)⟩

/-- The external contract permits both calls to use their full budgets. -/
theorem nested_path (n : Nat) :
    (applyOne linearRef linear rfl (applyOne linearRef linear rfl x)).usage n (2*n + 3) 2 := by
  have body : linear.usage n n 2 := ⟨Nat.le_refl _,Nat.le_refl _⟩
  rw [show 2*n + 3 = 1 + n + 1 + n + 1 by omega]
  exact usage_one linear rfl _ (usage_one linear rfl x (ta := 1) (ma := 0) ⟨rfl,rfl⟩ body) body

theorem no_constant_budget (k : Nat) :
    ¬ ∀ n, ((applyOne linearRef linear rfl (applyOne linearRef linear rfl x)).usage n).Fits k 2 := by
  intro h
  have := ((h k).2 (nested_path k)).1
  omega

/-- A wrapper with a stored body invokes the external function once.
Its argument size k may be smaller than the enclosing size n. -/
def wrapper := mkFuncWithBody prototype (applyOne linearRef linear rfl x)
  (fun n => n + 2) (fun _ => 2) ⟨by
    intro n
    change 1 + n + 1 ≤ n + 2
    omega, fun _ => Nat.le_refl _⟩

theorem wrapper_path {n k t m : Nat} (size : k ≤ n) (body : linear.usage k t m) :
    (applyOne wrapperRef wrapper rfl x).usage n (1 + (1 + t + 1) + 1) (max 0 (max 0 m)) := by
  have measuredBody : wrapper.usage k (1 + t + 1) (max 0 m) :=
    usage_one linear rfl x (ta := 1) (ma := 0) ⟨rfl,rfl⟩ body
  apply wrapper.invoke_at_size wrapperRef rfl (actual x) (times := fun _ => 1) (cells := fun _ => 0)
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
    ¬ fast.admits (applyOne linearRef linear rfl (applyOne linearRef linear rfl x)) := by
  intro h
  obtain ⟨k,bound⟩ := BigO.uniform ((ScopedDraft.admits_iff _ _).mp h).2
  apply no_constant_budget k
  intro n
  have work : exprTimeFn (applyOne linearRef linear rfl (applyOne linearRef linear rfl x)) n ≤ k * 1 := bound n
  rw [Nat.mul_one] at work
  exact ((applyOne linearRef linear rfl (applyOne linearRef linear rfl x)).usage_fits n).relax work (Nat.le_refl _)

theorem linear_accepted :
    ((ScopedDraft.empty slots).requiring (.time TimeComplexity_linear)).admits (sum linear rfl) :=
  ScopedDraft.admits_requiring True.intro timeSpec.toCostInClass

/-- All signed inputs for which the increment fits. -/
abbrev Input := {z : Int // intFits .I32 true z = true ∧ intFits .I32 true (z + 1) = true}
instance : Nonempty Input := ⟨⟨0,rfl,rfl⟩⟩
def bindings (z : Input) : I32Bindings Scope :=
  I32Bindings.empty.set inputRef z.val z.property.1
def output (z : Input) := z.val + 1
abbrev context := fast.requiring (.memory MemoryComplexity_O1)

/-- The evaluation constructors determine the expression. Lean infers the
same tree for every input and discharges the context's resource bounds. -/
def increment : {e : CExpr Scope CInt32Type // e.DefinedI32 context bindings output} :=
  ⟨_, CExpr.constructI32 context _ fun z =>
    .add (.var inputRef rfl) (.literal (v := 1) rfl) z.property.2⟩

theorem increment_bounds (n : Nat) : (increment.val.usage n).Fits 2 0 :=
  increment.property.resources.bounds n

/-- One unit of work is insufficient, even though the growth is constant. -/
theorem increment_rejected :
    ¬ increment.val.DefinedI32 (context.requiring (fun work _ => ∀ n, work.val n ≤ 1))
      bindings output := by
  intro h
  exact (by decide : ¬ 2 ≤ 1) (h.resources.accepted.2 0)

end Examples.SourceComplexity
