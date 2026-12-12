import LeanC.ControlConstruction

/-!
Structural evidence for floating results of the existing CExpr.tern.
Guards use Control, with floating truth represented by logical negation.
Only the selected arm needs a defined value.
-/
namespace LeanC
open Clight Clight.IntegerModel Clight.FloatModel Clight.ScalarModel Native

variable {scope : List Type}

/-- Evidence for a scalar leaf or nested conditional after the usual
conversions. The index retains the complete original expression. -/
inductive FloatControl (fmt : BinaryFloatFormat) :
    CExpr (ScopedDraft scope) (CFloatType fmt.size) → Type 2 where
  | scalar (a : ScalarTerm (ScopedDraft scope) (.floating fmt)) : FloatControl fmt a.expr
  | tern {sz sg} {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
      {l r : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
      (p : Control g) (yes : FloatControl fmt l) (no : FloatControl fmt r) :
      FloatControl fmt (.tern g l r)

namespace FloatControl
variable {fmt : BinaryFloatFormat} {sz : CIntSize} {sg : Bool}
  {g : CExpr (ScopedDraft scope) (CIntType sz sg)}
  {l r : CExpr (ScopedDraft scope) (CFloatType fmt.size)}

/-- The conversions belong to the arms so the unselected one never executes. -/
def select (p : Control g) {left right : BinaryFloatFormat}
    (yes : ScalarTerm (ScopedDraft scope) (.floating left))
    (no : ScalarTerm (ScopedDraft scope) (.floating right)) :=
  let dst := commonFloatFormat left right
  tern p (scalar (fmt := dst) (.floatCast dst yes)) (scalar (.floatCast dst no))

def selectIntegerLeft (p : Control g) {d : IntegerDecl}
    (yes : ScalarTerm (ScopedDraft scope) (.integer d))
    (no : ScalarTerm (ScopedDraft scope) (.floating fmt)) :=
  tern p (scalar (fmt := fmt) (.fromInteger fmt yes)) (scalar no)

def selectIntegerRight (p : Control g) {d : IntegerDecl}
    (yes : ScalarTerm (ScopedDraft scope) (.floating fmt))
    (no : ScalarTerm (ScopedDraft scope) (.integer d)) :=
  tern p (scalar (fmt := fmt) yes) (scalar (.fromInteger fmt no))

/-- LeanC's ternary guard has integer type. !x tests for either signed zero.
Exchange the arms to recover the truth value of x, including NaNs. -/
def ifFloat {src : BinaryFloatFormat} (test : ScalarTerm (ScopedDraft scope) (.floating src))
    (yes : FloatControl fmt l) (no : FloatControl fmt r) :=
  tern (.scalar (kind := .s32) (.floatNot test)) no yes

inductive Evaluates (b : IntegerBindings) :
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)} → FloatControl fmt a → FloatObservation → Prop
  | scalar {term : ScalarTerm (ScopedDraft scope) (.floating fmt)} {v}
      (run : term.Evaluates .x86_64 b (.floatResult v)) :
      Evaluates b (.scalar term) v
  | yes {gs gb} {guard : CExpr (ScopedDraft scope) (CIntType gs gb)} {p : Control guard}
      {l r : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
      {y : FloatControl fmt l} {n : FloatControl fmt r} {x tests v}
      (run : Control.EvalIn b p x tests) (nz : x ≠ 0) (selected : Evaluates b y v) :
      Evaluates b (.tern p y n) v
  | no {gs gb} {guard : CExpr (ScopedDraft scope) (CIntType gs gb)} {p : Control guard}
      {l r : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
      {y : FloatControl fmt l} {n : FloatControl fmt r} {tests v}
      (run : Control.EvalIn b p 0 tests) (selected : Evaluates b n v) :
      Evaluates b (.tern p y n) v

variable {b : IntegerBindings} {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)}
    {tree : FloatControl fmt a} {v : FloatObservation}

variable {src : BinaryFloatFormat} {test : ScalarTerm (ScopedDraft scope) (.floating src)}
  {x : FloatObservation} {yes : FloatControl fmt l} {no : FloatControl fmt r}

theorem Evaluates.ifFloatYes (guard : test.Evaluates .x86_64 b (.floatResult x))
    (nonzero : classIsZero (observationClass src x) = false)
    (selected : yes.Evaluates b v) : (ifFloat test yes no).Evaluates b v := by
  have h := Control.EvalIn.scalar (.floatNot guard)
  unfold notFloat at h
  rw [nonzero] at h
  exact .no h selected

theorem Evaluates.ifFloatNo (guard : test.Evaluates .x86_64 b (.floatResult x))
    (zero : classIsZero (observationClass src x) = true)
    (selected : no.Evaluates b v) : (ifFloat test yes no).Evaluates b v := by
  have h := Control.EvalIn.scalar (.floatNot guard)
  unfold notFloat at h
  rw [zero] at h
  exact .yes h (by decide) selected

theorem Evaluates.inScope (run : tree.Evaluates b v) :
    tree.Evaluates (b.inScope scope) v := by
  induction run with
  | scalar h => exact .scalar h.inScope
  | yes h nz _ ih => exact .yes h.inScope nz ih
  | no h _ ih => exact .no h.inScope ih

theorem constant (p : FloatControl fmt a) (size : Nat) :
    exprTimeFn a size = exprTimeFn a 0 ∧ exprMemFn a size = 0 := by
  induction p with
  | scalar t => exact ⟨(t.scalarCost size).1,(t.scalarCost size).2.1⟩
  | tern guard _ _ y n =>
    obtain ⟨gt,gm⟩ := guard.constant size
    simp only [exprTimeFn,exprMemFn,gt,gm,y.1,y.2,n.1,n.2,Nat.max_self,and_self]

/-- A charge includes just the guards and scalar expression on the selected path. -/
def pathCost (b : IntegerBindings) (size : Nat)
    {a : CExpr (ScopedDraft scope) (CFloatType fmt.size)} (p : FloatControl fmt a) : CExpr.Usage :=
  match a, p with
  | _, .scalar term => term.expr.usage size
  | _, .tern guard y n =>
    (guard.pathCost b size).seq
      ((Control.whenTaken b guard true (pathCost b size y)).branch
       (Control.whenTaken b guard false (pathCost b size n)))

theorem pathCost_subset (b : IntegerBindings) (size : Nat) (p : FloatControl fmt a) {t m : Nat}
    (path : p.pathCost b size t m) : a.usage size t m := by
  induction p generalizing t m with
  | scalar => exact path
  | tern guard _ _ y n =>
    obtain ⟨_,_,_,_,test,⟨_,_,_,_,arm,unit,rfl,rfl⟩,rfl,rfl⟩ := path
    refine ⟨_,_,_,_,guard.pathCost_subset b size test,⟨_,_,_,_,?_,unit,rfl,rfl⟩,rfl,rfl⟩
    exact arm.elim (fun h => .inl (y h.2)) (fun h => .inr (n h.2))

theorem Evaluates.path_bounds (run : tree.Evaluates b v) (size : Nat) :
    (tree.pathCost b size).Fits ((a.resource CExpr.work).val size)
      ((a.resource CExpr.scratch).val size) := by
  refine ⟨?_,fun path => (a.resource_fits size).2 (tree.pathCost_subset b size path)⟩
  induction run with
  | @scalar term v h => exact (term.expr.usage_fits size).1
  | yes test _ _ ih | no test _ ih =>
    obtain ⟨t,c,guard,_⟩ := test.pathCost size
    obtain ⟨s,m,choice⟩ := ih
    refine ⟨t+(s+1),max c (max m 0),t,c,s+1,max m 0,guard,
      ⟨s,m,1,0,?_,⟨rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩
    first | exact .inl ⟨test.takesYes (by assumption),choice⟩ | exact .inr ⟨test.takesNo,choice⟩

variable {I : Type u} {bindings : I → IntegerBindings} {result : I → FloatObservation}

structure Prepared (ctx : ScopedDraft scope) (p : FloatControl fmt a)
    (env : I → IntegerBindings) (value : I → FloatObservation) : Prop where
  resources : CExpr.ResourceProof ctx a
  domain : Nonempty I
  defined : ∀ i, p.Evaluates (env i) (value i)

theorem prepare [Nonempty I] (p : FloatControl fmt a) (ctx : ScopedDraft scope)
    (defined : ∀ i, p.Evaluates (bindings i) (result i))
    (resources : CExpr.ResourceProof ctx a := by exact sourceResources) :
    Prepared ctx p bindings result := ⟨resources,inferInstance,defined⟩

theorem prepareConstant [Nonempty I] (p : FloatControl fmt a)
    (defined : ∀ i, p.Evaluates (bindings i) (result i)) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) p bindings result := by
  exact p.prepare _ defined (CExpr.constantResources p.constant)

end FloatControl
end LeanC
