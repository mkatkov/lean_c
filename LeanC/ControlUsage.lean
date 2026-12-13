import LeanC.ExprUsage
import LeanC.Control

/-!
Refine the source cost relation using the existing control evaluations.
The result of the left operand determines whether a right operand runs.
A skipped operand needs no evaluation proof and contributes zero cost.
-/
namespace LeanC.Native.Control
open LeanC.Clight LeanC.Clight.IntegerModel
open CExpr (Usage)
variable {Γ : Type u} [CContext Γ] {sz : CIntSize} {sg : Bool}
    {a : CExpr Γ (CIntType sz sg)} {p : Control a} {b : IntegerBindings}
    {n : Nat} {x : Int}

def takes (b : IntegerBindings) (p : Control a) (nonzero : Bool) : Prop :=
  ∃ x n, EvalIn b p x n ∧ decide (x ≠ 0) = nonzero

def whenTaken (b : IntegerBindings) (p : Control a) (v : Bool) (cost : Usage) :
    Usage := fun t m => takes b p v ∧ cost t m

def pathCost (b : IntegerBindings) (size : Nat) {sz sg} {a : CExpr Γ (CIntType sz sg)}
    (p : Control a) : Usage :=
  match sz, sg, a, p with
  | _, _, _, @Control.leaf _ _ a _ => a.usage size
  | _, _, _, @Control.integer _ _ kind term => term.expr.usage size
  | _, _, _, @Control.scalar _ _ kind term => term.expr.usage size
  | _, _, _, .cast _ arg => (pathCost b size arg).seq .unit
  | _, _, _, .tern guard yes no _ =>
    (pathCost b size guard).seq
      ((whenTaken b guard true (pathCost b size yes)).branch
        (whenTaken b guard false (pathCost b size no)))
  | _, _, _, .land l r =>
    ((pathCost b size l).seq ((whenTaken b l true (pathCost b size r)).choice
      (whenTaken b l false (.exactCost 0 0)))).seq .unit
  | _, _, _, .lor l r =>
    ((pathCost b size l).seq ((whenTaken b l false (pathCost b size r)).choice
      (whenTaken b l true (.exactCost 0 0)))).seq .unit

theorem pathCost_subset (b : IntegerBindings) (size : Nat) (p : Control a) {t m : Nat}
    (path : p.pathCost b size t m) : a.usage size t m := by
  induction p generalizing t m with
  | leaf | integer | scalar => exact path
  | cast _ _ ih =>
    obtain ⟨_,_,_,_,arg,unit,rfl,rfl⟩ := path
    exact ⟨_,_,_,_,ih arg,unit,rfl,rfl⟩
  | tern _ _ _ _ guard yes no =>
    obtain ⟨_,_,_,_,test,⟨_,_,_,_,arm,unit,rfl,rfl⟩,rfl,rfl⟩ := path
    refine ⟨_,_,_,_,guard test,⟨_,_,_,_,?_,unit,rfl,rfl⟩,rfl,rfl⟩
    exact arm.elim (fun h => .inl (yes h.2)) (fun h => .inr (no h.2))
  | land _ _ left right | lor _ _ left right =>
    obtain ⟨_,_,_,_,⟨_,_,_,_,test,arm,rfl,rfl⟩,unit,rfl,rfl⟩ := path
    refine ⟨_,_,_,_,⟨_,_,_,_,left test,?_,rfl,rfl⟩,unit,rfl,rfl⟩
    rcases arm with h | h
    · exact .inl (right h.2)
    · exact .inr ⟨rfl,h.2⟩


theorem EvalIn.takesYes (h : EvalIn b p x n) (nz : x ≠ 0) : takes b p true :=
  ⟨_,_,h,decide_eq_true nz⟩

theorem EvalIn.takesNo (h : EvalIn b p 0 n) : takes b p false :=
  ⟨_,_,h,rfl⟩

/-- Each evaluation supplies a path consistent with its tests. The source charge
is fixed before any choice of destination or Clight continuation. -/
theorem EvalIn.pathCost (h : EvalIn b p x n) (size : Nat) :
    ∃ t m, p.pathCost b size t m ∧ n ≤ 2*t := by
  induction h with
  | @i32 a =>
    obtain ⟨t,m,h⟩ := (a.usage_fits size).1
    exact ⟨t,m,h,Nat.zero_le _⟩
  | @integer _ a | @scalar _ a =>
    obtain ⟨t,m,h⟩ := (a.expr.usage_fits size).1
    exact ⟨t,m,h,Nat.zero_le _⟩
  | cast _ _ ih =>
    obtain ⟨t,m,path,bound⟩ := ih
    exact ⟨t+1,max m 0,⟨t,m,1,0,path,⟨rfl,rfl⟩,rfl,rfl⟩,by omega⟩
  | yes test nz _ guard arm =>
    obtain ⟨s,k,g,_⟩ := guard
    obtain ⟨t,m,path,_⟩ := arm
    exact ⟨s+(t+1),max k (max m 0),
      ⟨s,k,t+1,max m 0,g,⟨t,m,1,0,.inl ⟨test.takesYes nz,path⟩,⟨rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩,by omega⟩
  | no test _ guard arm =>
    obtain ⟨s,k,g,_⟩ := guard
    obtain ⟨t,m,path,_⟩ := arm
    exact ⟨s+(t+1),max k (max m 0),
      ⟨s,k,t+1,max m 0,g,⟨t,m,1,0,.inr ⟨test.takesNo,path⟩,⟨rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩,by omega⟩
  | andSkip test ih | orSkip test _ ih =>
    obtain ⟨t,m,path,_⟩ := ih
    refine ⟨t+1,max (max m 0) 0,
      ⟨t,max m 0,1,0,⟨t,m,0,0,path,.inr ⟨?_,rfl,rfl⟩,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩,by omega⟩
    first | exact test.takesNo | exact test.takesYes (by assumption)
  | andRight test _ _ left right | orRight test _ left right =>
    obtain ⟨s,k,g,_⟩ := left
    obtain ⟨t,m,path,_⟩ := right
    refine ⟨s+t+1,max (max k m) 0,
      ⟨s+t,max k m,1,0,⟨s,k,t,m,g,.inl ⟨?_,path⟩,rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩,by omega⟩
    first | exact test.takesNo | exact test.takesYes (by assumption)

theorem EvalIn.path_bounds (h : EvalIn b p x n) (size : Nat) :
    (p.pathCost b size).Fits ((a.resource CExpr.work).val size)
      ((a.resource CExpr.scratch).val size) := by
  obtain ⟨t,m,cost,_⟩ := h.pathCost size
  exact ⟨⟨t,m,cost⟩,fun path =>
    (a.resource_fits size).2 (p.pathCost_subset b size path)⟩


/-- Recover the original binding evidence when a control path tests
a variable. -/
theorem EvalIn.leaf_input (h : EvalIn b p x n) :
    match sz, sg, a, p with
    | _, _, _, @Control.leaf _ _ e _ =>
      ∃ src : I32Bindings Γ, I32EvaluatesIn src e x ∧
        ∀ i y, src.lookup i = some y → b i = some (.s32,y)
    | _, _, _, _ => True := by
  cases h with
  | i32 run included => exact ⟨_,run,included⟩
  | _ => trivial

end LeanC.Native.Control

namespace LeanC.CExpr.Usage

theorem seq_exact (a b c d : Nat) :
    (exactCost a b).seq (exactCost c d) = exactCost (a+c) (max b d) := by
  funext t m
  apply propext
  constructor
  · rintro ⟨_,_,_,_,⟨rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩
    exact ⟨rfl,rfl⟩
  · rintro ⟨rfl,rfl⟩
    exact ⟨_,_,_,_,⟨rfl,rfl⟩,⟨rfl,rfl⟩,rfl,rfl⟩

end LeanC.CExpr.Usage

namespace LeanC.Native.Control
open LeanC.Clight
open CExpr (Usage)

variable {Γ : Type u} [CContext Γ] {sz sg} {a : CExpr Γ (CIntType sz sg)}
    {p : Control a} {b : IntegerBindings} {x : Int} {n : Nat}

theorem EvalIn.takes_iff (h : EvalIn b p x n) (v : Bool) :
    takes b p v ↔ decide (x ≠ 0) = v := by
  constructor
  · rintro ⟨_,_,run,eq⟩
    rw [(h.unique run).1]
    exact eq
  exact fun eq => ⟨_,_,h,eq⟩

/-- The cost relation can use exactly the arm selected by evaluation.
The other relation may even be empty. -/
theorem EvalIn.choice (h : EvalIn b p x n) (v : Bool) (yes no : Usage) :
    (whenTaken b p v yes).choice (whenTaken b p (!v) no) =
      if decide (x ≠ 0) = v then yes else no := by
  funext t m
  unfold Usage.choice whenTaken
  rw [h.takes_iff,h.takes_iff]
  cases v <;> cases decide (x ≠ 0) <;> simp

end LeanC.Native.Control
