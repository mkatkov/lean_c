import Tests.TestProviderBehavior
import LeanC.Contract.Substitution
import Examples.SourceCall

/-! The caller accepts a requirement at slot zero before constructing
a return. Neither the callee's result nor its choice of operand is a
premise of the call constructor. -/
namespace Tests.ProviderBehavior
open LeanC LeanC.Clight LeanC.Contracts LeanC.Contracts.Scalar
open CExpr.ComputesScalar TestImportBindings
open Examples.CopyIndex (leafCounts countLaw)

theorem allowsEither (right : Bool) : Published (provider right) 0 either := by
  have actual : Published (provider right) 0 (contract right) := (verifiedPair right).publish rfl
  apply actual.refine
  refine Contract.Refines.of_permits (b := either) (a := contract right) (fun _ _ h => h) ?_
    (fun _ => ⟨Nat.le_refl _,Nat.le_refl _⟩) (by intro _ _ _ _ _ h; cases h)
  rintro r ⟨pre,post,frame,history⟩
  refine ⟨pre,?_,frame,history⟩
  cases right
  · exact Or.inl post
  · exact Or.inr post

/-- The return of the callee, dispatch and return of the enclosing
signed entry each consume one unit in the extra model. -/
abbrev budget (right : Bool) :=
  ((ScopedDraft.empty ((programFuncs (provider right)).map CFunc.signature)).requiring
    (fun t m => ∀ n, t.val n ≤ 5 ∧ m.val n ≤ 2)).limiting
      ((registry right).spec.prices leafCounts 0) countLaw ⟨3⟩

def operands (right equal : Bool) :
    (j : Fin params.length) → ScalarActual (budget right) Unit (params.get j)
  | ⟨0,_⟩ => (pure (.literal .u8 1 (by decide))).argument
  | ⟨1,_⟩ => (pure (.literal .u8 (if equal then 1 else 2) (by cases equal <;> decide))).argument

abbrev Caller (right equal : Bool) (c : Spec params byte) :=
  Accepts (provider right) 0 c (operands right equal)

/-- Vary only the client's result requirement. The same argument,
context and activation checks work with either provider. -/
theorem caller_iff (right equal : Bool) (post : Pair → Int → Prop) :
    let required : Spec params byte := {promise with ensures := fun xs _ z _ => post xs z}
    Caller right equal required ↔ Published (provider right) 0 required := by
  intro required
  refine (accepts_iff (operands right equal) (required := required) (slot := 0)
    (by intro _ h; cases h)
    (fun | ⟨0,_⟩ | ⟨1,_⟩ => trivial)
    (fun | ⟨0,_⟩ | ⟨1,_⟩ => trivial) ?_ ?_).trans (and_iff_left (fun _ => trivial))
  · intro t m bound
    exact ⟨trivial,fun n => ⟨Nat.le_trans (bound n).1 (by decide : 3 ≤ 5),(bound n).2⟩⟩
  · intro f found sign
    have here : programFindFunc (provider right) 0 = some (verifiedPair right).definition := rfl
    obtain rfl := programFindFunc_unique found here
    cases right <;> exact ⟨fun _ => ⟨trivial,Nat.le_refl _⟩,trivial,(by decide : 2 ≤ 3)⟩

/-- Agreement on (1,1) cannot establish the promised behavior on (1,2).
A caller allowing either answer accepts both bindings at the same slot. -/
theorem substitutions (equal : Bool) :
    Caller false equal promise ∧ ¬ Caller true equal promise ∧
    Caller true equal second ∧ ∀ right, Caller right equal either :=
  ⟨(caller_iff false equal (fun xs z => z = (xs 0).val)).mpr accepts,
   fun h => rejects ((caller_iff true equal (fun xs z => z = (xs 0).val)).mp h),
   (caller_iff true equal (fun xs z => z = (xs 1).val)).mpr badPublishes,
   fun right => (caller_iff right equal (fun xs z => z = (xs 0).val ∨ z = (xs 1).val)).mpr
     (allowsEither right)⟩

abbrev raw (right equal : Bool) :=
  applyTupleAt (p := provider right) 0 (projection right) (verifiedPair right).prepared
    (operands right equal)

/-- Erasing the derivation leaves exactly the same typed invocation. -/
theorem same_expression (equal : Bool) :
    (raw false equal).expression = (raw true equal).expression ∧
    exprCalls (raw false equal).expression = [site] := by
  refine ⟨?_,rfl⟩
  have same : (fun j => (operands false equal j).2.1) =
      (fun j => (operands true equal j).2.1) :=
    funext (fun | ⟨0,_⟩ | ⟨1,_⟩ => rfl)
  exact congrArg (fun es => CExpr.invoke (α := byte.type)
    (params := ScalarDecl.parameters params) ⟨0,rfl⟩
    (Native.IntegerCall.parameterTerms id params es) (fun _ => 2) (fun _ => 2) :
      ((j : Fin params.length) → CExpr (ScopedDraft ((programFuncs good).map CFunc.signature))
        (params.get j).type) → _) same

/-- The operands fix the input tuple because these providers are indexed
by the tuple itself. Recover the actual checked call even if the binding
was supplied with an abstract selector. -/
theorem selected {right equal : Bool} {c : Spec params byte} (use : Caller right equal c) :
    let args := operands right equal
    CExpr.VerifiedCall (p := provider right) (slot := 0) c args
      (b := projection right) (ready := (verifiedPair right).prepared) rfl
      (scalarOperands (ds := params) args) (fun _ => rfl)
      (invocationTime args c) (invocationMemory args c) := by
  intro args
  obtain ⟨f,allowed,h⟩ := use
  have actual := f.actual args allowed
  suffices ∀ (pick : Unit → f.J) (ok : ∀ i, f.vs (pick i) = scalarOperands args i),
      CExpr.VerifiedCall (p := provider right) c args f.found pick ok
        (invocationTime args c) (invocationMemory args c) →
      CExpr.VerifiedCall (p := provider right) (slot := 0) c args
        (b := projection right) (ready := (verifiedPair right).prepared) rfl
        (scalarOperands (ds := params) args) (fun _ => rfl)
        (invocationTime args c) (invocationMemory args c) from this _ actual h
  obtain ⟨J,vs,y,limits,b,ready,found,pub,select⟩ := f
  have here : programFindFunc (provider right) 0 = some (verifiedPair right).definition := rfl
  cases programFindFunc_unique found here
  intro pick actual verified
  have eq : pick = scalarOperands (ds := params) args := funext actual
  subst pick
  exact verified

/-- The entire first-byte graph contains a run returning two. The call
on (1,2) does not. Publication alone cannot discharge this extension. -/
def sometimesTwo : Clause Pair byte.Value Unit Unit := fun rs =>
  ∃ r, rs r ∧ r.result = (2 : Int)

theorem extension_boundary :
    Published good 0 (promise.extend sometimesTwo) ∧
      ¬ Caller false false (promise.extend sometimesTwo) := by
  have rel : promise.Refines (promise.extend sometimesTwo) (fun _ _ => False) := by
    intro rs t m h
    apply extend_iff.mpr
    let pair : Pair := fun | ⟨0,_⟩ => ⟨2,by decide⟩ | ⟨1,_⟩ => ⟨2,by decide⟩
    obtain ⟨r,hr,eq,_⟩ := h.covers pair () trivial
    have post : r.result = (r.input 0).val := h.ensures r hr
    rw [eq] at post
    exact ⟨h,r,hr,post⟩
  refine ⟨accepts.refine rel,?_⟩
  intro claimed
  have checked := selected (substitutions false).1
  have laws := (checked.refine_iff rel).mp (selected claimed)
  obtain ⟨r,⟨i,rfl⟩,eq⟩ := laws sometimesTwo (.head _)
  exact (by decide : (1 : Int) ≠ 2) eq


/-- The signed caller entry widens the checked byte and pays for the
return. Its result guarantee comes from the client's postcondition. -/
abbrev entry (right : Bool) := convert .s32 (raw right false)

theorem install {right : Bool} {c : Spec params byte} (use : Caller right false c) :
    let call := raw right false
    let tree := entry right
    c.ensures (scalarOperands (ds := params) (operands right false) ()) () (call.result ()) () ∧
    ∃ ready : tree.Prepared,
      ((provider right).addEntry (.withComputed tree ready)).ScalarRegistry ∧
      (∀ n, CFunc.returnWork tree.expression n = 5 ∧ exprMemFn tree.expression n = 2) := by
  intro call tree
  have ok := selected use
  have full : ∀ n, CFunc.returnWork tree.expression n = 5 ∧ exprMemFn tree.expression n = 2 := by
    intro n
    cases right <;> exact ⟨rfl,rfl⟩
  have ready : tree.Prepared := by
    refine ⟨inferInstance,.ofAdmission ((((budget right).forActivation 0).admits_iff _).mpr
      ⟨⟨⟨trivial,?_⟩,trivial,?_⟩,⟨trivial,?_⟩,trivial,?_⟩),ok.accounted⟩
    · intro n
      exact ⟨Nat.le_trans (Nat.le_succ _) (Nat.le_of_eq (full n).1),Nat.le_of_eq (full n).2⟩
    · intro n
      exact ⟨Nat.le_of_eq (full n).1,Nat.le_of_eq (full n).2⟩
    · cases right <;> exact (by decide : 2 ≤ 3)
    · cases right <;> exact Nat.le_refl 3
  exact ⟨ok.checked.ensures _ ⟨(),rfl⟩,ready,(registry right).appendComputed tree ready ok.linked trivial,full⟩

end Tests.ProviderBehavior
