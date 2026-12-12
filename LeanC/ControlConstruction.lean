import LeanC.ControlUsage
import LeanC.ScalarConstruction

namespace LeanC.Native.Control
open LeanC.Clight LeanC.Clight.IntegerModel

variable {scope : List Type} {sz : CIntSize} {sg : Bool}
    {e : CExpr (ScopedDraft scope) (CIntType sz sg)} {p : Control e}
    {b : IntegerBindings} {n : Nat} {x : Int}

theorem EvalIn.inScope (h : EvalIn b p x n) : EvalIn (b.inScope scope) p x n := by
  induction h with
  | @i32 _ _ _ src run kept =>
    refine .i32 run ?_
    intro j z found
    obtain ⟨lt,_⟩ := List.getElem?_eq_some_iff.mp (src.valid j z found).1
    change j < scope.length at lt
    exact (ite_eq_left lt).trans (kept _ _ found)
  | integer run => exact .integer run.inScope
  | scalar run => exact .scalar run.inScope
  | cast dst _ ih => exact .cast dst ih
  | yes _ nz _ c t => exact .yes c nz t
  | no _ _ c f => exact .no c f
  | andSkip _ ih => exact .andSkip ih
  | andRight _ nz _ l r => exact .andRight l nz r
  | orSkip _ nz ih => exact .orSkip ih nz
  | orRight _ _ l r => exact .orRight l r

private theorem leaf_cost {a : CExpr (ScopedDraft scope) CInt32Type}
    (h : I32.Admitted a) : a.scalarCost := by
  obtain ⟨t,rfl⟩ := h
  induction t with
  | temp => exact .leaf 1
  | literal => exact .leaf 0
  | neg _ ih => exact ih.op
  | add _ _ l r | sub _ _ l r | mul _ _ l r | div _ _ l r | rem _ _ l r =>
    exact l.binary r

/-- The actual selected path may differ between inputs. A fixed tree
still has a uniform source bound even for arms with no defined value. -/
theorem constant (tree : Control e) (size : Nat) :
    exprTimeFn e size = exprTimeFn e 0 ∧ exprMemFn e size = 0 := by
  induction tree with
  | leaf h => exact ⟨(leaf_cost h size).1,(leaf_cost h size).2.1⟩
  | integer a | scalar a => exact ⟨(a.scalarCost size).1,(a.scalarCost size).2.1⟩
  | cast _ _ ih => exact ⟨congrArg Nat.succ ih.1,ih.2⟩
  | tern _ _ _ _ c t f =>
    simp only [exprTimeFn,exprMemFn,c.1,t.1,f.1,c.2,t.2,f.2,Nat.max_self,and_self]
  | land _ _ l r | lor _ _ l r =>
    simp only [exprTimeFn,exprMemFn,l.1,r.1,l.2,r.2,Nat.max_self,and_self]

variable {I : Type u} {bindings : I → IntegerBindings} {result : I → Int}

/-- The author promises a value on each input. No target test count,
temporary allocation or Clight-specific hypothesis is needed. -/
structure Prepared (ctx : ScopedDraft scope) (tree : Control e)
    (bindings : I → IntegerBindings) (result : I → Int) : Prop where
  resources : CExpr.ResourceProof ctx e
  domain : Nonempty I
  defined : ∀ i, ∃ tests, EvalIn (bindings i) tree (result i) tests

theorem prepare [Nonempty I] (tree : Control e) (ctx : ScopedDraft scope)
    (run : ∀ i, ∃ tests, EvalIn (bindings i) tree (result i) tests)
    (resources : CExpr.ResourceProof ctx e := by exact sourceResources) :
    Prepared ctx tree bindings result :=
  ⟨resources,inferInstance,run⟩

theorem prepareConstant [Nonempty I] (tree : Control e)
    (run : ∀ i, ∃ tests, EvalIn (bindings i) tree (result i) tests) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) tree bindings result := by
  exact tree.prepare _ run (CExpr.constantResources tree.constant)

end LeanC.Native.Control

namespace LeanC.CExpr.DefinedI32
open LeanC.Clight LeanC.Native
variable {scope : List Type} {ctx : ScopedDraft scope} {I : Type u}
    {source : CExpr (ScopedDraft scope) CInt32Type}
    {bindings : I → I32Bindings (ScopedDraft scope)} {result : I → Int}
    (h : source.DefinedI32 ctx bindings result)

include h in
theorem admitted : I32.Admitted source := by
  obtain ⟨i⟩ := h.domain
  exact I32.covers (h.value i)

/-- Reuse the exact source contract as a control leaf. This needs
neither an additional cost proof nor a target environment. -/
theorem control : Control.Prepared ctx (.leaf h.admitted : Control source)
    (fun i => Control.signedBindings (bindings i)) result :=
  ⟨h.resources,h.domain,fun i => ⟨0,Control.EvalIn.leaf (h.value i)⟩⟩

end LeanC.CExpr.DefinedI32
