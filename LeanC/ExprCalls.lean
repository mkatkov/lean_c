import LeanC.ExprResource
import LeanC.BinaryInteger
import LeanC.ScalarConstruction

namespace LeanC
universe v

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

section
variable {Γ : Type v} [CContext Γ]

/-- Changing only the price of calls cannot change a call-free body's
charge. Use the registry traversal to discharge the premise. -/
theorem CExpr.resource_no_calls {R : Type} [CResourceType R] [CResource R]
    (p : SourceCharges R) (calls : List Type → CallSite → R)
    {α : Type} [IsCType α] (a : CExpr Γ α) (none : exprCalls a = []) :
    a.resource (localCharge {p with invoke := calls}) = a.resource (localCharge p) := by
  induction a <;> simp only [exprCalls,List.append_eq_nil_iff] at none
  case invoke => contradiction
  case tern _ _ _ g y n =>
    rw [resource,resource,g none.1.1,y none.1.2,n none.2]
  case binop l r | shift l r | ptrAdd l r | indexAt l r =>
    rw [resource,resource,l none.1,r none.2]
    rfl
  all_goals first | rfl | (rename_i ih; rw [resource,resource,ih none]; rfl)

private theorem neither {a b : List CallSite} (l : a = []) (r : b = []) : a ++ b = [] :=
  by rw [l,r]; rfl

open Clight

set_option maxHeartbeats 800000 in
theorem Clight.IntegerTerm.no_calls (a : IntegerTerm Γ d) : exprCalls a.expr = [] := by
  induction a with
  | literal | character | temp => rfl
  | @cast _ src _ ih => cases src <;> exact ih
  | ring op k _ _ _ l r | division op k _ _ _ l r | bitwise op k _ _ _ l r
  | shift op k _ _ _ _ l r =>
    cases k <;> try contradiction
    all_goals cases op <;> exact neither l r
  | compare op _ _ _ _ l r => cases op <;> exact neither l r
  | unary op k _ _ ih =>
    cases k <;> try contradiction
    all_goals cases op <;> exact ih

theorem Clight.ScalarTerm.no_calls {ds} (a : ScalarTerm Γ ds d) : exprCalls a.expr = [] := by
  induction a with
  | parameter => rfl
  | integer a => exact a.no_calls
  | floating a =>
    cases a with
    | literal => rfl
    | fromInteger i => exact i.no_calls
  | floatDivide _ _ l r => exact neither l r
  | floatRing op _ _ l r | floatCompare op _ _ l r => cases op <;> exact neither l r
  | floatNeg _ ih | floatNot _ ih | intCast _ _ ih | floatCast _ _ ih
  | fromInteger _ _ ih | fromFloat _ _ ih => exact ih

end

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

end LeanC
