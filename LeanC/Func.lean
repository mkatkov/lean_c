import LeanC.Context
import LeanC.Expr
import LeanC.CostSpec

/-!
A function body has no identifier. Its position in the enclosing context
identifies the declaration. A call carries a CVarRef at the prototype
and the callee's declared resource bounds. This avoids embedding the
function body recursively in its own expression syntax.
-/

namespace LeanC
universe v

/-- Program traversal keeps the declaration index and both obligations. -/
structure CallSite where
  (slot : Nat)
  (signature : Type)
  (declaredTime : Nat → Nat)
  (declaredMem : Nat → Nat)

/-- Collect explicit call nodes and their declared cost functions from a
stored body. Typed invocations retain every argument. -/
def exprCalls {Γ : Type v} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → List CallSite
  | .lit _ _ => []
  | .var _ => []
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ e => exprCalls e
  | @CExpr.binop _ _ _ _ _ _ _ _ _ _ l r | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ l r
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ l r _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ l _ r => exprCalls l ++ exprCalls r
  | @CExpr.cast _ _ _ _ _ _ e _ => exprCalls e
  | @CExpr.deref _ _ _ _ _ e => exprCalls e
  | @CExpr.addr _ _ _ _ _ _ _ _ => []
  | @CExpr.index _ _ _ _ _ _ _ _ base _ _ => exprCalls base
  | @CExpr.field _ _ _ _ _ _ _ base _ _ _ _ => exprCalls base
  | .tern g t e => exprCalls g ++ exprCalls t ++ exprCalls e
  | @CExpr.invoke _ _ _ _ ts params callee args dt dm =>
    { slot := callee.toNat, signature := CFunctionType params false α,
      declaredTime := dt, declaredMem := dm } ::
      (List.ofFn fun i => @exprCalls Γ _ (ts.get i) (params.witnessAt i) (args i)).flatten

/-- Every call collected from an expression, including a nested operand,
references the indicated type in the original scope. -/
theorem exprCalls_declared {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    (e : CExpr Γ α) {site : CallSite} (found : site ∈ exprCalls e) :
    (CContext.bindings Γ)[site.slot]? = some site.signature := by
  induction e <;> simp only [exprCalls, List.not_mem_nil, List.mem_append, List.mem_cons] at found
  case invoke callee args dt dm ih =>
    rcases found with rfl | inner
    · exact callee.declared
    obtain ⟨calls,entry,member⟩ := List.mem_flatten.mp inner
    obtain ⟨i,rfl⟩ := List.mem_ofFn.mp entry
    exact ih i member
  case tern g t f ig it' ie => exact found.elim (fun h => h.elim ig it') ie
  case binop il ir | shift il ir | ptrAdd il ir | indexAt il ir => exact found.elim il ir
  all_goals first | contradiction | solve_by_elim

/-- Collect slots of calls occurring inside typed arguments. -/
def exprNested {Γ : Type v} [CContext Γ] {α : Type} [IsCType α] :
    CExpr Γ α → List Nat
  | .lit _ _ => []
  | .var _ => []
  | @CExpr.unop _ _ _ _ _ _ _ _ _ _ e => exprNested e
  | @CExpr.binop _ _ _ _ _ _ _ _ _ _ l r | @CExpr.shift _ _ _ _ _ _ _ _ _ _ _ _ _ _ l r
  | @CExpr.ptrAdd _ _ _ _ _ _ _ _ _ l r _
  | @CExpr.indexAt _ _ _ _ _ _ _ _ _ _ l _ r => exprNested l ++ exprNested r
  | @CExpr.cast _ _ _ _ _ _ e _ => exprNested e
  | @CExpr.deref _ _ _ _ _ e => exprNested e
  | @CExpr.addr _ _ _ _ _ _ _ _ => []
  | @CExpr.index _ _ _ _ _ _ _ _ base _ _ => exprNested base
  | @CExpr.field _ _ _ _ _ _ _ base _ _ _ _ => exprNested base
  | .tern g t e => exprNested g ++ exprNested t ++ exprNested e
  | @CExpr.invoke _ _ _ _ ts params _ args _ _ =>
    (List.ofFn fun i => @exprCalls Γ _ (ts.get i) (params.witnessAt i) (args i)).flatten.map CallSite.slot

/-- The body determines its calls and measured costs. A leaf is an
external contract. Neither constructor assigns a declaration position. -/
inductive CFunc where
| withBody {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (prototype : CFunctionType params false α)
    (body : CExpr Γ α)
    (declaredTime declaredMem : Nat → Nat)
    (hle : (∀ n, exprTimeBound body n ≤ declaredTime n) ∧
           (∀ n, exprMemBound body n ≤ declaredMem n)) : CFunc
| leaf {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) (declaredTime declaredMem : Nat → Nat) : CFunc

/-- The existing declaration supplies the exact type for lookup at a call site. -/
def CFunc.signature : CFunc → Type
| @CFunc.withBody _ _ α _ _ params _ _ _ _ _ => CFunctionType params false α
| @CFunc.leaf α _ _ params _ _ _ => CFunctionType params false α

def CFunc.declaredTime : CFunc → Nat → Nat
| @CFunc.withBody _ _ _ _ _ _ _ _ dt _ _ => dt
| @CFunc.leaf _ _ _ _ _ dt _ => dt

def CFunc.declaredMem : CFunc → Nat → Nat
| @CFunc.withBody _ _ _ _ _ _ _ _ _ dm _ => dm
| @CFunc.leaf _ _ _ _ _ _ dm => dm

def CFunc.bodyTime : CFunc → Nat → Nat
| @CFunc.withBody _ _ _ _ _ _ _ body _ _ _ => exprTimeBound body
| @CFunc.leaf _ _ _ _ _ dt _ => dt

def CFunc.bodyMem : CFunc → Nat → Nat
| @CFunc.withBody _ _ _ _ _ _ _ body _ _ _ => exprMemBound body
| @CFunc.leaf _ _ _ _ _ _ dm => dm

def CFunc.calls : CFunc → List CallSite
| @CFunc.withBody _ _ _ _ _ _ _ body _ _ _ => exprCalls body
| @CFunc.leaf _ _ _ _ _ _ _ => []

def CFunc.nested : CFunc → List Nat
| @CFunc.withBody _ _ _ _ _ _ _ body _ _ _ => exprNested body
| @CFunc.leaf _ _ _ _ _ _ _ => []

theorem CFunc.bodyLeDeclared (f : CFunc) :
    (∀ n, f.bodyTime n ≤ f.declaredTime n) ∧
    (∀ n, f.bodyMem n ≤ f.declaredMem n) :=
  match f with
  | @CFunc.withBody _ _ _ _ _ _ _ _ _ _ hle => hle
  | @CFunc.leaf _ _ _ _ _ _ _ => ⟨fun _ => Nat.le_refl _, fun _ => Nat.le_refl _⟩

/-- N2 measured constructor (+ P1-A2 computed calls, P2 E1 thin wrapper):
`bodyTime/Mem` by computation from `body` (`exprTimeBound`/`exprMemBound`),
`calls` and `nested` by traversal of the original syntax. Only `declaredTime/Mem` +
the `body ≤ declared` proof remain as obligations (discharged by
`Program.allBodiesFit`). -/
def mkFuncWithBody {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (prototype : CFunctionType params false α)
    (body : CExpr Γ α)
    (declaredTime declaredMem : Nat → Nat)
    (hle : (∀ n, exprTimeBound body n ≤ declaredTime n) ∧
           (∀ n, exprMemBound body n ≤ declaredMem n)) : CFunc :=
  .withBody prototype body declaredTime declaredMem hle

/-- External bounds are explicit assumptions. -/
def mkLeafFunc {α : Type} [IsCType α] {ts : List Type} {params : CVarScope ts}
    (prototype : CFunctionType params false α) (dt dm : Nat → Nat) : CFunc :=
  .leaf prototype dt dm

def funcMatchesCall (f : CFunc) (signature : Type) (dt dm : Nat → Nat) : Prop :=
  f.signature = signature ∧ f.declaredTime = dt ∧ f.declaredMem = dm

theorem funcMatchesCall_refl (f : CFunc) :
    funcMatchesCall f f.signature f.declaredTime f.declaredMem := ⟨rfl,rfl,rfl⟩

/-- Use the caller's declaration at the exact function type.
The body supplies only the contract, never the identifier. -/
def CFunc.invoke {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (f : CFunc)
    (callee : CVarRef Γ (CFunctionType params false α)) (_agrees : f.signature = CFunctionType params false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) : CExpr Γ α :=
  .invoke callee args f.declaredTime f.declaredMem

/-- The body and each converted argument are charged even when a
callee is nested in an ordinary operand. Leaf costs are assumptions. -/
theorem CFunc.invoke_bounds {Γ : Type v} [CContext Γ] {α : Type} [IsCType α]
    {ts : List Type} {params : CVarScope ts} (f : CFunc)
    (callee : CVarRef Γ (CFunctionType params false α)) (agrees : f.signature = CFunctionType params false α)
    (args : (i : Fin ts.length) → @CExpr Γ _ (ts.get i) (params.witnessAt i)) (n : Nat) :
    let times := List.ofFn fun i => @exprTimeFn Γ _ (ts.get i) (params.witnessAt i) (args i) n
    let cells := List.ofFn fun i => @exprMemFn Γ _ (ts.get i) (params.witnessAt i) (args i) n
    times.sum + f.bodyTime n + 1 ≤ exprTimeBound (f.invoke callee agrees args) n ∧
    f.bodyMem n ≤ exprMemBound (f.invoke callee agrees args) n ∧
    ∀ x ∈ cells, x ≤ exprMemBound (f.invoke callee agrees args) n := by
  intro times cells
  change _ ≤ times.sum + f.declaredTime n + 1 ∧
    f.bodyMem n ≤ cells.foldr Nat.max (f.declaredMem n) ∧
    ∀ x ∈ cells, x ≤ cells.foldr Nat.max (f.declaredMem n)
  refine ⟨Nat.succ_le_succ (Nat.add_le_add_left (f.bodyLeDeclared.1 n) _),?_⟩
  clear_value cells
  induction cells with
  | nil => exact ⟨f.bodyLeDeclared.2 n,by simp⟩
  | cons x xs ih =>
    refine ⟨Nat.le_trans ih.1 (Nat.le_max_right _ _),fun y hy => ?_⟩
    rcases List.mem_cons.mp hy with rfl | h
    · exact Nat.le_max_left _ _
    · exact Nat.le_trans (ih.2 _ h) (Nat.le_max_right _ _)

end LeanC
