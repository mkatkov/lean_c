import LeanC.Expr

/-!
# Defined evaluation of signed 32-bit arithmetic with scoped inputs

These rules apply on targets with a 32-bit C `int` and exact-width types.
A derivation witnesses a particular value for an existing `CExpr`. The
rules use only the built-in literal and operator instances.
-/
namespace LeanC
universe v u
variable {Γ : Type v} [CContext Γ]

/-- Initialized I32 bindings. Other declared objects and uninitialized slots have no I32 value. -/
structure I32Bindings (Γ : Type v) [CContext Γ] where
  lookup : Nat → Option Int
  valid : ∀ i x, lookup i = some x →
    (CContext.bindings Γ)[i]? = some CInt32Type ∧ intFits .I32 true x = true

def I32Bindings.empty : I32Bindings Γ := ⟨fun _ => none, by simp⟩

def I32Bindings.set (env : I32Bindings Γ) (ref : CVarRef Γ CInt32Type)
    (x : Int) (fits : intFits .I32 true x = true) : I32Bindings Γ where
  lookup i := if i = ref.toNat then some x else env.lookup i
  valid i y h := by
    split at h
    · subst i
      cases h
      exact ⟨ref.declared, fits⟩
    · exact env.valid i y h

/-- C truncates integer division toward zero. Both division and remainder
require a representable quotient, even when the remainder is zero. -/
def I32DivisionDefined (x y : Int) : Prop :=
  y ≠ 0 ∧ intFits .I32 true (x.tdiv y) = true

inductive I32EvaluatesIn {Γ : Type v} [CContext Γ] (env : I32Bindings Γ) : CExpr Γ CInt32Type → Int → Prop where
  | var (ref : CVarRef Γ CInt32Type) {x} (initialized : env.lookup ref.toNat = some x) :
      I32EvaluatesIn env (.var ref) x
  | literal {v} (fits : intFits .I32 true v = true) :
      I32EvaluatesIn env (.lit (.intLit .I32 true v rfl) fits) v
  | neg {e x} (operand : I32EvaluatesIn env e x) (fits : intFits .I32 true (-x) = true) :
      I32EvaluatesIn env (.unop CNegOp.neg e) (-x)
  | add {l r x y} (left : I32EvaluatesIn env l x) (right : I32EvaluatesIn env r y)
      (fits : intFits .I32 true (x + y) = true) : I32EvaluatesIn env (.binop CAddOp.add l r) (x + y)
  | sub {l r x y} (left : I32EvaluatesIn env l x) (right : I32EvaluatesIn env r y)
      (fits : intFits .I32 true (x - y) = true) : I32EvaluatesIn env (.binop CSubOp.sub l r) (x - y)
  | mul {l r x y} (left : I32EvaluatesIn env l x) (right : I32EvaluatesIn env r y)
      (fits : intFits .I32 true (x * y) = true) : I32EvaluatesIn env (.binop CMulOp.mul l r) (x * y)
  | div {l r x y} (left : I32EvaluatesIn env l x) (right : I32EvaluatesIn env r y)
      (defined : I32DivisionDefined x y) : I32EvaluatesIn env (.binop CDivOp.div l r) (x.tdiv y)
  | rem {l r x y} (left : I32EvaluatesIn env l x) (right : I32EvaluatesIn env r y)
      (defined : I32DivisionDefined x y) (fits : intFits .I32 true (x.tmod y) = true) :
      I32EvaluatesIn env (.binop CModOp.mod l r) (x.tmod y)

theorem I32EvaluatesIn.inRange {e : CExpr Γ CInt32Type} {v} (evaluated : I32EvaluatesIn env e v) :
    -2147483648 ≤ v ∧ v ≤ 2147483647 := by
  have fits : intFits .I32 true v = true := by
    cases evaluated <;> try assumption
    case div h => exact h.2
    case var => exact (env.valid _ _ ‹_›).2
  change decide (-2147483648 ≤ v ∧ v ≤ 2147483647) = true at fits
  exact of_decide_eq_true fits

/-- Accept exactly the values representable as a signed 32-bit integer. -/
def checkedI32 (v : Int) : Option Int :=
  if intFits .I32 true v then some v else none

/-- Interpret the emitted arithmetic operators for the I32 fragment. The
`I32Evaluates` derivation establishes which operand and operator instances
were used. A matching operator string alone does not certify a term. -/
def evalI32In? (env : I32Bindings Γ) {α} [IsCType α] : CExpr Γ α → Option Int
  | .var ref => env.lookup ref.toNat
  | .lit (.intLit .I32 true v _) _ => checkedI32 v
  | @CExpr.unop _ _ _ In _ _ _ _ _ op e => do
    let x ← evalI32In? env (α := In) e
    if emitUnOp op == "-" then checkedI32 (-x) else none
  | @CExpr.binop _ _ _ In _ _ _ _ _ op l r => do
    let x ← evalI32In? env (α := In) l
    let y ← evalI32In? env (α := In) r
    match emitBinOp op with
    | "+" => checkedI32 (x + y)
    | "-" => checkedI32 (x - y)
    | "*" => checkedI32 (x * y)
    | "/" => if y = 0 then none else checkedI32 (x.tdiv y)
    | "%" =>
      if y = 0 then none else do
        let _ ← checkedI32 (x.tdiv y)
        checkedI32 (x.tmod y)
    | _ => none
  | _ => none

theorem I32EvaluatesIn.agrees {e : CExpr Γ CInt32Type} {v} (h : I32EvaluatesIn env e v) :
    evalI32In? env e = some v := by
  induction h with
  | div _ _ domain ih₁ ih₂ | rem _ _ domain _ ih₁ ih₂ =>
    obtain ⟨nonzero, fits⟩ := domain
    simp_all [evalI32In?, emitBinOp, IsCBinOp.emitBin, checkedI32]
  | _ => simp_all [evalI32In?, emitUnOp, emitBinOp, IsCUnOp.emitUn, IsCBinOp.emitBin, checkedI32]

theorem I32EvaluatesIn.unique {e : CExpr Γ CInt32Type} {x y}
    (hx : I32EvaluatesIn env e x) (hy : I32EvaluatesIn env e y) : x = y :=
  Option.some.inj (hx.agrees.symm.trans hy.agrees)

/-- The selector and count are both evaluated expressions. The selector chooses a
target object description. Evaluating this pure fragment leaves the heap intact. -/
def I32RequestEvalIn {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (terms : CExpr Γ CInt32Type × CExpr Γ CInt32Type) (env : I32Bindings Γ)
    (before : CHeap target) (request : CAllocationRequest Ty) (ready : CHeap target) : Prop :=
  ∃ tag, I32EvaluatesIn env terms.1 tag ∧ I32EvaluatesIn env terms.2 request.count ∧
    request.element = select tag ∧ ready = before

def evaluatedI32RequestIn {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (heap : CHeap target) {selector count : CExpr Γ CInt32Type} {tag n : Int}
    {env : I32Bindings Γ} (htag : I32EvaluatesIn env selector tag) (hn : I32EvaluatesIn env count n) :
    CEvaluatedAllocation target (I32RequestEvalIn select) (selector, count) env heap :=
  ⟨⟨select tag, n⟩, heap, tag, htag, hn, rfl, rfl⟩

/-- Closed arithmetic retains the existing API as the empty-environment specialization. -/
abbrev I32Evaluates (e : CExpr Γ CInt32Type) (v : Int) :=
  I32EvaluatesIn I32Bindings.empty e v

namespace I32Evaluates
export I32EvaluatesIn (literal neg add sub mul div rem)
end I32Evaluates

abbrev evalI32? {α} [IsCType α] (e : CExpr Γ α) := evalI32In? I32Bindings.empty e

theorem I32Evaluates.agrees {e : CExpr Γ CInt32Type} {v} (h : I32Evaluates e v) :
    evalI32? e = some v := I32EvaluatesIn.agrees h

theorem I32Evaluates.inRange {e : CExpr Γ CInt32Type} {v} (h : I32Evaluates e v) :
    -2147483648 ≤ v ∧ v ≤ 2147483647 := I32EvaluatesIn.inRange h

theorem I32Evaluates.unique {e : CExpr Γ CInt32Type} {x y}
    (hx : I32Evaluates e x) (hy : I32Evaluates e y) : x = y := I32EvaluatesIn.unique hx hy

def I32RequestEval {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (terms : CExpr Γ CInt32Type × CExpr Γ CInt32Type) (_ : Unit) :=
  I32RequestEvalIn (target := target) select terms I32Bindings.empty

def evaluatedI32Request {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (heap : CHeap target) {selector count : CExpr Γ CInt32Type} {tag n : Int}
    (htag : I32Evaluates selector tag) (hn : I32Evaluates count n) :
    CEvaluatedAllocation target (I32RequestEval select) (selector, count) () heap :=
  ⟨⟨select tag, n⟩, heap, tag, htag, hn, rfl, rfl⟩

end LeanC
