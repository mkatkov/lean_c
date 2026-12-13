import LeanC.Construction
import LeanC.Clight.ScalarExpr

/-!
Reuse LeanC's integer and floating point semantics. No CompCert definitions
or generated programs enter this stage.
-/
namespace LeanC
namespace CExpr

/-- Fixed work and storage bounds need not be zero. In particular, static
literals include the storage occupied by the original array. -/
theorem fixedResources {scope : List Type} {α : Type} [IsCType α]
    {e : CExpr (ScopedDraft scope) α}
    (fixed : ∀ n, exprTimeFn e n = exprTimeFn e 0 ∧ exprMemFn e n = exprMemFn e 0) :
    ResourceProof (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) e := by
  refine .derive ((ScopedDraft.standardAdmits_iff _ _).mpr ⟨⟨True.intro,?_⟩,?_⟩)
  · apply constant_work
    exact fun n => Nat.le_of_eq (fixed n).1
  · apply constant_cells
    exact fun n => Nat.le_of_eq (fixed n).2

/-- A size-independent work bound and zero scratch cells discharge both
standard requirements before any target code exists. -/
theorem constantResources {scope : List Type} {α : Type} [IsCType α]
    {e : CExpr (ScopedDraft scope) α}
    (fixed : ∀ n, exprTimeFn e n = exprTimeFn e 0 ∧ exprMemFn e n = 0) :
    ResourceProof (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) e := by
  exact fixedResources fun n => ⟨(fixed n).1,(fixed n).2.trans (fixed 0).2.symm⟩

/-- A fixed arithmetic tree has a single possible charge at every size.
The storage projection here counts reusable source cells. -/
def ScalarCost (time cells : Nat → Nat) (paths : Nat → Usage) : Prop :=
  ∀ n, time n = time 0 ∧ cells n = 0 ∧
    ∀ t m, paths n t m ↔ t = time 0 ∧ m = 0

abbrev scalarCost {Γ : Type u} [CContext Γ] {α : Type} [IsCType α] (e : CExpr Γ α) :=
  ScalarCost (exprTimeFn e) (exprMemFn e) (fun n => e.usage n)

namespace ScalarCost
variable {a b c d : Nat → Nat} {p q : Nat → Usage}

theorem leaf (t : Nat) :
    ScalarCost (fun _ => t) (fun _ => 0) (fun _ => Usage.exactCost t 0) :=
  fun _ => ⟨rfl,rfl,fun _ _ => Iff.rfl⟩

theorem op (h : ScalarCost a b p) :
    ScalarCost (fun n => a n + 1) b (fun n => (p n).seq .unit) := by
  intro n
  obtain ⟨work,cells,cost⟩ := h n
  refine ⟨congrArg Nat.succ work,cells,fun t m => ⟨?_,?_⟩⟩
  · rintro ⟨_,_,_,_,arg,⟨rfl,rfl⟩,rfl,rfl⟩
    obtain ⟨rfl,rfl⟩ := (cost _ _).mp arg
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨a 0,0,1,0,(cost _ _).mpr ⟨rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩

theorem seq (l : ScalarCost a b p) (r : ScalarCost c d q) :
    ScalarCost (fun n => a n + c n) (fun n => max (b n) (d n))
      (fun n => (p n).seq (q n)) := by
  intro n
  obtain ⟨lt,lm,left⟩ := l n
  obtain ⟨rt,rm,right⟩ := r n
  refine ⟨by dsimp; rw [lt,rt],by dsimp; rw [lm,rm]; rfl,fun t m => ⟨?_,?_⟩⟩
  · rintro ⟨_,_,_,_,x,y,rfl,rfl⟩
    obtain ⟨rfl,rfl⟩ := (left _ _).mp x
    obtain ⟨rfl,rfl⟩ := (right _ _).mp y
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨a 0,0,c 0,0,(left _ _).mpr ⟨rfl,rfl⟩,(right _ _).mpr ⟨rfl,rfl⟩,rfl,rfl⟩

theorem binary (l : ScalarCost a b p) (r : ScalarCost c d q) :
    ScalarCost (fun n => a n + c n + 1) (fun n => max (b n) (d n))
      (fun n => ((p n).seq (fun t m => q n t m ∨
        (false = true ∧ Usage.exactCost 0 0 t m))).seq .unit) := by
  simp only [Bool.false_eq_true, false_and, or_false]
  exact (l.seq r).op

end ScalarCost

/-- Charge both expressions and the store, using the same rule for
an indirect destination and a member selected from a local. -/
theorem fixedAssignment {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    {dst : CExpr (ScopedDraft scope) α} {arg : CExpr (ScopedDraft scope) β}
    (left : ∀ n, exprTimeFn dst n = exprTimeFn dst 0 ∧ exprMemFn dst n = exprMemFn dst 0)
    (right : ∀ n, exprTimeFn arg n = exprTimeFn arg 0 ∧ exprMemFn arg n = exprMemFn arg 0) :
    ResourceProof (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) dst (storeRhs arg) := by
  refine .derive ⟨⟨True.intro,?_⟩,?_⟩
  · apply constant_work
    intro n
    change (dst.resource work).val n + ((arg.resource work).val n + 1) ≤
      (dst.resource work).val 0 + ((arg.resource work).val 0 + 1)
    rw [(dst.standard n).1,(dst.standard 0).1,(arg.standard n).1,(arg.standard 0).1,
      (right n).1,(left n).1]
    exact Nat.le_refl _
  · apply constant_cells
    intro n
    change max ((dst.resource scratch).val n) (max ((arg.resource scratch).val n) 0) ≤
      max ((dst.resource scratch).val 0) (max ((arg.resource scratch).val 0) 0)
    rw [(dst.standard n).2,(dst.standard 0).2,(arg.standard n).2,(arg.standard 0).2,
      (right n).2,(left n).2]
    exact Nat.le_refl _

theorem constantAssignment {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    {dst : CExpr (ScopedDraft scope) α} {arg : CExpr (ScopedDraft scope) β}
    (left : ∀ n, exprTimeFn dst n = exprTimeFn dst 0 ∧ exprMemFn dst n = 0)
    (right : arg.scalarCost) :
    ResourceProof (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) dst (storeRhs arg) := by
  exact fixedAssignment (fun n => ⟨(left n).1,(left n).2.trans (left 0).2.symm⟩)
    fun n => ⟨(right n).1,(right n).2.1.trans (right 0).2.1.symm⟩

end CExpr

namespace Clight
open IntegerModel FloatModel CExpr
variable {Γ : Type u} [CContext Γ]

set_option maxHeartbeats 1200000 in
theorem IntegerTerm.scalarCost (a : IntegerTerm Γ d) : a.expr.scalarCost := by
  induction a with
  | literal | character => exact ScalarCost.leaf 0
  | temp => exact ScalarCost.leaf 1
  | @cast _ src _ ih => cases src <;> exact ih.op
  | ring op k wide _ _ l r | division op k wide _ _ l r | bitwise op k wide _ _ l r =>
    cases k <;> try contradiction
    all_goals cases op <;> exact l.binary r
  | compare op _ _ _ _ l r => cases op <;> exact l.binary r
  | unary op k wide _ ih =>
    cases k <;> try contradiction
    all_goals cases op <;> exact ih.op
  | shift op k _ wide _ _ l r =>
    cases k <;> try contradiction
    all_goals cases op <;> exact (l.seq r).op

theorem FloatTerm.scalarCost (a : FloatTerm Γ fmt) : a.expr.scalarCost := by
  cases a with
  | literal => exact ScalarCost.leaf 0
  | fromInteger i => exact i.scalarCost.op

theorem ScalarTerm.scalarCost {ds} (a : ScalarTerm Γ ds d) : a.expr.scalarCost := by
  induction a with
  | parameter => exact ScalarCost.leaf 1
  | integer a => exact a.scalarCost
  | floating a => exact a.scalarCost
  | floatDivide _ _ l r => exact l.binary r
  | floatRing op _ _ l r | floatCompare op _ _ l r => cases op <;> exact l.binary r
  | floatNeg _ ih | floatNot _ ih | intCast _ _ ih | floatCast _ _ ih
  | fromInteger _ _ ih | fromFloat _ _ ih => exact ih.op
/-- Only declared slots can be read. An arbitrary lookup outside the
declarations need not be representable by a finite temporary map. -/
def IntegerBindings.inScope (env : IntegerBindings) (scope : List Type) : IntegerBindings :=
  fun i => if i < scope.length then env i else none

variable {scope : List Type} {env : IntegerBindings}

theorem IntegerTerm.Evaluates.inScope {a : IntegerTerm (ScopedDraft scope) d}
    (run : a.Evaluates env z) : a.Evaluates (env.inScope scope) z := by
  induction run with
  | literal => exact .literal _ _ _
  | character => exact .character _
  | temp ref init fits =>
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp ref.declared
    change ref.toNat < scope.length at lt
    exact .temp ref (by rw [IntegerBindings.inScope,ite_eq_left lt]; exact init) fits
  | cast dst _ ih => exact .cast dst ih
  | ring op w _ _ defined l r => exact .ring op w l r defined
  | division op w _ _ safe l r => exact .division op w l r safe
  | unary op w _ defined ih => exact .unary op w ih defined
  | bitwise op w _ _ l r => exact .bitwise op w l r
  | compare op w _ _ l r => exact .compare op w l r
  | shift op w _ _ defined l r => exact .shift op w l r defined

theorem FloatTerm.Evaluates.inScope {a : FloatTerm (ScopedDraft scope) fmt}
    (run : a.Evaluates env v) : a.Evaluates (env.inScope scope) v := by
  cases run with
  | literal x => exact .literal x
  | fromInteger h => exact .fromInteger _ h.inScope

theorem ScalarTerm.Evaluates.inScope {a : ScalarTerm (ScopedDraft scope) [] d}
    (run : a.Evaluates target env v) : a.Evaluates target (env.inScope scope) v := by
  induction run with
  | parameter j => exact Fin.elim0 j
  | integer h => exact .integer h.inScope
  | floating h => exact .floating h.inScope
  | floatDivide _ _ l r => exact .floatDivide l r
  | floatRing op _ _ l r => exact .floatRing op l r
  | floatCompare op _ _ l r => exact .floatCompare op l r
  | floatNeg _ ih => exact .floatNeg ih
  | floatNot _ ih => exact .floatNot ih
  | intCast k _ ih => exact .intCast k ih
  | fromInteger fmt _ ih => exact .fromInteger fmt ih
  | floatCast dst _ ih => exact .floatCast dst ih
  | fromFloat k _ ok ih => exact .fromFloat k ih ok

/-- A finite prefix of the lookup suffices for every integer operand.
This is the same restriction used by mixed scalars, stores and allocation. -/
def CheckedInteger.inScope {I : Type v} {bindings : I → IntegerBindings}
    {d : IntegerDecl} {result : I → Int}
    (a : CheckedInteger (ScopedDraft scope) bindings d result) :
    CheckedInteger (ScopedDraft scope) (fun i => (bindings i).inScope scope) d result :=
  ⟨a.term,fun i => (a.evaluates i).inScope⟩

namespace CheckedScalarExpr
variable {I : Type v} {bindings : I → IntegerBindings} {d : ScalarDecl}
    {result : I → d.Value} {target : FloatTarget}
    (a : CheckedScalarExpr (ScopedDraft scope) bindings d result target)

/-- Keep the exact same term and results while ignoring unrelated slots. -/
def inScope : CheckedScalarExpr (ScopedDraft scope)
    (fun i => (bindings i).inScope scope) d result target :=
  ⟨a.term,fun i => ScalarTerm.Evaluates.inScope (a.evaluates i)⟩

variable {ds : List ScalarDecl} {args : I → ScalarDecl.Arguments ds}
    (term : CheckedScalarExpr (ScopedDraft scope) bindings d result target ds args)

structure Prepared (ctx : ScopedDraft scope)
    (term : CheckedScalarExpr (ScopedDraft scope) bindings d result target ds args) : Prop where
  resources : CExpr.ResourceProof ctx term.term.expr
  domain : Nonempty I

theorem prepare [Nonempty I] (ctx : ScopedDraft scope)
    (resources : CExpr.ResourceProof ctx term.term.expr := by exact sourceResources) :
    Prepared ctx term := ⟨resources,inferInstance⟩

theorem prepareConstant [Nonempty I] :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) term := by
  exact term.prepare _ (CExpr.constantResources fun n =>
    ⟨(term.term.scalarCost n).1,(term.term.scalarCost n).2.1⟩)

end CheckedScalarExpr
end Clight
end LeanC

namespace LeanC.Native.Volatile
open LeanC.Clight

/-- Reading a volatile scalar uses the original lvalue conversion.
The source declaration and its costs are independent of Clight. -/
def unqualify : (d : ScalarDecl) → ValidCast (CTypeQualificationVolatile d.type) d.type
  | .integer (.fixed i) => .readInteger i.size i.signed
  | .integer .character => .readChar
  | .floating f => .readFloat f

variable {Γ : Type u} [CContext Γ] {d : ScalarDecl}

def source (r : CVarRef Γ (CTypeQualificationVolatile d.type)) : CExpr Γ d.type :=
  .cast (.var r) (unqualify d)

end LeanC.Native.Volatile
