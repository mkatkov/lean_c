import LeanC.Expr

/-!
# Defined evaluation of the closed signed 32-bit arithmetic fragment

These rules apply on targets with a 32-bit C `int` and exact-width types.
A derivation witnesses a particular value for an existing `CExpr`. The
rules use only the built-in literal and operator instances.
-/
namespace LeanC
universe v u
variable {Γ : Type v} [CContext Γ]

/-- C truncates integer division toward zero. Both division and remainder
require a representable quotient, even when the remainder is zero. -/
def I32DivisionDefined (x y : Int) : Prop :=
  y ≠ 0 ∧ intFits .I32 true (x.tdiv y) = true

inductive I32Evaluates {Γ : Type v} [CContext Γ] : CExpr Γ CInt32Type → Int → Prop where
  | literal {v} (fits : intFits .I32 true v = true) :
      I32Evaluates (.lit (.intLit .I32 true v rfl) fits) v
  | neg {e x} (operand : I32Evaluates e x) (fits : intFits .I32 true (-x) = true) :
      I32Evaluates (.unop CNegOp.neg e) (-x)
  | add {l r x y} (left : I32Evaluates l x) (right : I32Evaluates r y)
      (fits : intFits .I32 true (x + y) = true) : I32Evaluates (.binop CAddOp.add l r) (x + y)
  | sub {l r x y} (left : I32Evaluates l x) (right : I32Evaluates r y)
      (fits : intFits .I32 true (x - y) = true) : I32Evaluates (.binop CSubOp.sub l r) (x - y)
  | mul {l r x y} (left : I32Evaluates l x) (right : I32Evaluates r y)
      (fits : intFits .I32 true (x * y) = true) : I32Evaluates (.binop CMulOp.mul l r) (x * y)
  | div {l r x y} (left : I32Evaluates l x) (right : I32Evaluates r y)
      (defined : I32DivisionDefined x y) : I32Evaluates (.binop CDivOp.div l r) (x.tdiv y)
  | rem {l r x y} (left : I32Evaluates l x) (right : I32Evaluates r y)
      (defined : I32DivisionDefined x y) (fits : intFits .I32 true (x.tmod y) = true) :
      I32Evaluates (.binop CModOp.mod l r) (x.tmod y)

theorem I32Evaluates.inRange {e : CExpr Γ CInt32Type} {v} (evaluated : I32Evaluates e v) :
    -2147483648 ≤ v ∧ v ≤ 2147483647 := by
  have fits : intFits .I32 true v = true := by
    cases evaluated <;> try assumption
    case div h => exact h.2
  simpa [intFits, intMinMax] using fits

private def checkedI32 (v : Int) : Option Int :=
  if intFits .I32 true v then some v else none

/-- Interpret the emitted arithmetic operators for the I32 fragment. The
`I32Evaluates` derivation establishes which operand and operator instances
were used. A matching operator string alone does not certify a term. -/
def evalI32? {α} [IsCType α] : CExpr Γ α → Option Int
  | .lit (.intLit .I32 true v _) _ => checkedI32 v
  | @CExpr.unop _ _ _ In _ _ _ _ _ op e => do
    let x ← evalI32? (α := In) e
    if emitUnOp op == "-" then checkedI32 (-x) else none
  | @CExpr.binop _ _ _ In _ _ _ _ _ op l r => do
    let x ← evalI32? (α := In) l
    let y ← evalI32? (α := In) r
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

theorem I32Evaluates.agrees {e : CExpr Γ CInt32Type} {v} (h : I32Evaluates e v) :
    evalI32? e = some v := by
  induction h with
  | div _ _ domain ih₁ ih₂ | rem _ _ domain _ ih₁ ih₂ =>
    obtain ⟨nonzero, fits⟩ := domain
    simp_all [evalI32?, emitBinOp, IsCBinOp.emitBin, checkedI32]
  | _ => simp_all [evalI32?, emitUnOp, emitBinOp, IsCUnOp.emitUn, IsCBinOp.emitBin, checkedI32]

theorem I32Evaluates.unique {e : CExpr Γ CInt32Type} {x y}
    (hx : I32Evaluates e x) (hy : I32Evaluates e y) : x = y :=
  Option.some.inj (hx.agrees.symm.trans hy.agrees)

/-- The selector and count are both evaluated expressions. The selector chooses a
target object description. Evaluating this pure fragment leaves the heap intact. -/
def I32RequestEval {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (terms : CExpr Γ CInt32Type × CExpr Γ CInt32Type) (_ : Unit)
    (before : CHeap target) (request : CAllocationRequest Ty) (ready : CHeap target) : Prop :=
  ∃ tag, I32Evaluates terms.1 tag ∧ I32Evaluates terms.2 request.count ∧
    request.element = select tag ∧ ready = before

def evaluatedI32Request {Ty : Type u} {target : CAllocationTarget Ty} (select : Int → Ty)
    (heap : CHeap target) {selector count : CExpr Γ CInt32Type} {tag n : Int}
    (htag : I32Evaluates selector tag) (hn : I32Evaluates count n) :
    CEvaluatedAllocation target (I32RequestEval select) (selector, count) () heap :=
  ⟨⟨select tag, n⟩, heap, tag, htag, hn, rfl, rfl⟩

end LeanC
