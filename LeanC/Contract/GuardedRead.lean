import LeanC.IntegerCall

/-! A conditional read through a saved void pointer. Both occurrences
are uses of the same variable. Typing alone gives no right to load it. -/
namespace LeanC.Contracts.GuardedRead

variable {scope : List Type}

def zero : CExpr (ScopedDraft scope) CInt32Type :=
  .lit (.intLit .I32 true 0 rfl) (by decide)

def expr (p : CVarRef (ScopedDraft scope) (CPointerType CVoidType)) :
    CExpr (ScopedDraft scope) CInt32Type :=
  .tern (.unop CNotOp.not (.var p)) zero (.cast (.deref (.cast (.var p) .fromVoid)) .promoteU8)

variable {slots : List Type}
    (call : CExpr (ScopedDraft scope) (CPointerType CVoidType))
    (p : CVarRef (ScopedDraft slots) (CPointerType CVoidType))

/-- A caller-supplied result register can be outside the callee's
argument scope. Charge the call once, followed by the guarded expression.
Existing caller registers are outside the reusable scratch bound. -/
def work : StepCost :=
  CResource.seqCombine (call.resource CExpr.work) ((expr p).resource CExpr.work)

def cells : CellCost :=
  CResource.seqCombine (call.resource CExpr.scratch) ((expr p).resource CExpr.scratch)

def charges : SourceCosts :=
  SourceCosts.seq (call.operationCharges none) ((expr p).operationCharges none)

theorem bounds (n : Nat) :
    ((call.usage n).seq ((expr p).usage n)).Fits ((work call p).val n) ((cells call p).val n) :=
  (call.resource_fits n).seq ((expr p).resource_fits n)

/-- Joint limits supplement the invocation's own admission and coverage.
The value in the caller's register is a separate semantic obligation. -/
structure Paid (ctx : ScopedDraft scope)
    (call : CExpr (ScopedDraft scope) (CPointerType CVoidType))
    (p : CVarRef (ScopedDraft slots) (CPointerType CVoidType)) : Prop where
  first : CExpr.ResourceProof ctx call
  second : CExpr.ResourceProof (ctx.forParameters slots) (expr p)
  accepted : ctx.requiresCost (work call p) (cells call p)
  additional : ctx.requiresResources (charges call p)

variable {call p}

theorem Paid.paths {R : Type} [CResourceType R] [CResource R]
    {ctx : ScopedDraft scope} {prices : SourceCharges R} {law : SourceLaw R} {limit : R}
    (h : Paid (ctx.limiting prices law limit) call p) :
    (CResource.seqCombine (CExpr.operationPaths law prices call none)
      (CExpr.operationPaths law prices (expr p) none)).Fits limit :=
  ((CExpr.operationPaths_fits law prices).seq
    (CExpr.operationPaths_fits law prices)).weaken h.additional.2

end LeanC.Contracts.GuardedRead
