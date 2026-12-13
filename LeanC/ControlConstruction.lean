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

namespace LeanC.Clight
def CheckedI32.atInputs {Γ : Type u} [CContext Γ] {I : Type v} {J : Type w}
    {env : I → I32Bindings Γ} {x : I → Int} (a : CheckedI32 env x) (inputs : J → I) :
    CheckedI32 (fun j => env (inputs j)) (fun j => x (inputs j)) :=
  ⟨a.term,fun j => a.evaluates (inputs j)⟩
end LeanC.Clight

namespace LeanC.Native.Control
open LeanC.Clight LeanC.Clight.IntegerModel
variable {scope : List Type} {I : Type u} {env : I → IntegerBindings}
    {sz : CIntSize} {sg : Bool} {e : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control e} {x : I → Int} {n : I → Nat}

/-- The original evaluation judgment, uniformly over an input family.
The constructors infer the expression, value and number of tests together.
A branch may have no inputs. Only a complete preparation admits delivery. -/
abbrev Computes (tree : Control e) (env : I → IntegerBindings)
    (x : I → Int) (n : I → Nat) : Prop :=
  ∀ i, EvalIn (env i) tree (x i) (n i)

namespace Computes

/-- The control term is already an index of the proof. -/
def control (_ : Computes tree env x n) : Control e := tree

theorem signed {b : I → I32Bindings (ScopedDraft scope)} (a : CheckedI32 b x) :
    Computes (ofI32 a.term) (fun i => signedBindings (b i)) x (fun _ => 0) :=
  fun i => .leaf (a.evaluates i)

theorem integer {k : IntKind} (a : CheckedInteger (ScopedDraft scope) env (.fixed k) x) :
    Computes (.integer a.term) env x (fun _ => 0) :=
  EvalIn.checked a

theorem scalar {k : IntKind}
    (a : CheckedScalarExpr (ScopedDraft scope) env (.integer (.fixed k)) x .x86_64) :
    Computes (.scalar a.term) env x (fun _ => 0) :=
  EvalIn.checkedScalar a

theorem atInputs {J : Type v} (h : Computes tree env x n) (inputs : J → I) :
    Computes tree (fun j => env (inputs j)) (fun j => x (inputs j)) (fun j => n (inputs j)) :=
  fun j => h (inputs j)

theorem cast (dst : IntKind) (h : Computes tree env x n) :
    Computes (.cast dst tree) env (fun i => convertInt dst (x i)) n :=
  fun i => .cast dst (h i)

/-- Change the mathematical presentation of the output without changing the program. -/
theorem result {y : I → Int} (h : Computes tree env x n) (same : ∀ i, x i = y i) :
    Computes tree env y n :=
  fun i => same i ▸ h i

/-- Source admission for the complete expression. A proof for a smaller
domain or for just one operand cannot discharge this obligation. -/
theorem prepare [Nonempty I] (h : Computes tree env x n) (ctx : ScopedDraft scope)
    (resources : CExpr.ResourceProof ctx e := by exact sourceResources) :
    Prepared ctx tree env x :=
  tree.prepare ctx (fun i => ⟨_,h i⟩) resources

theorem prepareConstant [Nonempty I] (h : Computes tree env x n) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) tree env x :=
  tree.prepareConstant fun i => ⟨_,h i⟩

section Selection
variable {gs ls rs : CIntSize} {gb lb rb : Bool}
    {g : CExpr (ScopedDraft scope) (CIntType gs gb)} {c : Control g}
    {yes : {i // x i ≠ 0} → Int} {no : {i // x i = 0} → Int}
    {nt : {i // x i ≠ 0} → Nat} {nf : {i // x i = 0} → Nat}

/-- The arms have independent domains. Neither needs a dummy value on
the other path. The condition need only be evaluated once. -/
theorem tern {l r : CExpr (ScopedDraft scope) (CIntType sz sg)} {t : Control l} {f : Control r}
    (guard : Computes c env x n)
    (positive : Computes t (fun i => env i.val) yes nt)
    (zero : Computes f (fun i => env i.val) no nf)
    (wide : promoteInt (.ofCType sz sg) = .ofCType sz sg := by rfl) :
    Computes (.tern c t f wide) env
      (fun i => if h : x i = 0 then no ⟨i,h⟩ else yes ⟨i,h⟩)
      (fun i => n i + ((if h : x i = 0 then nf ⟨i,h⟩ else nt ⟨i,h⟩) + 1)) := by
  intro i
  have test := guard i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact .no test (zero ⟨i,h⟩)
  · simp only [dite_eq_right h]
    exact .yes test h (positive ⟨i,h⟩)

theorem select {l : CExpr (ScopedDraft scope) (CIntType ls lb)} {t : Control l}
    {r : CExpr (ScopedDraft scope) (CIntType rs rb)} {f : Control r}
    (guard : Computes c env x n)
    (positive : Computes t (fun i => env i.val) yes nt)
    (zero : Computes f (fun i => env i.val) no nf) :
    let dst := commonInt (.ofCType ls lb) (.ofCType rs rb)
    Computes (Control.select c t f) env
      (fun i => if h : x i = 0 then convertInt dst (no ⟨i,h⟩) else convertInt dst (yes ⟨i,h⟩))
      (fun i => n i + ((if h : x i = 0 then nf ⟨i,h⟩ else nt ⟨i,h⟩) + 1)) := by
  intro dst
  exact guard.tern (positive.cast dst) (zero.cast dst) (by
    rw [ofCType_size]
    exact common_promoted _ _)

end Selection

section Logical
variable {rs : CIntSize} {rb : Bool}
    {r : CExpr (ScopedDraft scope) (CIntType rs rb)} {q : Control r}
    {y : {i // x i ≠ 0} → Int} {m : {i // x i ≠ 0} → Nat}
    {z : {i // x i = 0} → Int} {k : {i // x i = 0} → Nat}

theorem land {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {p : Control a}
    (left : Computes tree env x n) (right : Computes p (fun i => env i.val) y m) :
    Computes (.land tree p) env
      (fun i => if h : x i = 0 then 0 else if y ⟨i,h⟩ ≠ 0 then 1 else 0)
      (fun i => if h : x i = 0 then n i + 1 else n i + (m ⟨i,h⟩ + 2)) := by
  intro i
  have test := left i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact .andSkip test
  · simp only [dite_eq_right h]
    exact .andRight test h (right ⟨i,h⟩)

theorem lor {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {p : Control a}
    (left : Computes tree env x n) (right : Computes p (fun i => env i.val) z k) :
    Computes (.lor tree p) env
      (fun i => if h : x i = 0 then (if z ⟨i,h⟩ ≠ 0 then 1 else 0) else 1)
      (fun i => if h : x i = 0 then n i + (k ⟨i,h⟩ + 2) else n i + 1) := by
  intro i
  have test := left i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact .orRight test (right ⟨i,h⟩)
  · simp only [dite_eq_right h]
    exact .orSkip test h

/-- Mixed integer operands use the existing truth-preserving casts. -/
theorem logicalAnd (left : Computes tree env x n) (right : Computes q (fun i => env i.val) y m) :
    Computes (Control.logicalAnd tree q) env
      (fun i => if h : x i = 0 then 0 else if y ⟨i,h⟩ ≠ 0 then 1 else 0)
      (fun i => if h : x i = 0 then n i + 1 else n i + (m ⟨i,h⟩ + 2)) := by
  intro i
  have test := left i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact test.logicalAndSkip
  · simp only [dite_eq_right h]
    exact test.logicalAndRight h (right ⟨i,h⟩)

theorem logicalOr (left : Computes tree env x n) (right : Computes q (fun i => env i.val) z k) :
    Computes (Control.logicalOr tree q) env
      (fun i => if h : x i = 0 then (if z ⟨i,h⟩ ≠ 0 then 1 else 0) else 1)
      (fun i => if h : x i = 0 then n i + (k ⟨i,h⟩ + 2) else n i + 1) := by
  intro i
  have test := left i
  by_cases h : x i = 0
  · rw [h] at test
    simp only [dite_eq_left h]
    exact test.logicalOrRight (right ⟨i,h⟩)
  · simp only [dite_eq_right h]
    exact test.logicalOrSkip h

end Logical
end Computes
end LeanC.Native.Control

namespace LeanC.CExpr

theorem ScalarCost.exact {time cells : Nat → Nat} {paths : Nat → Usage}
    (h : ScalarCost time cells paths) (size : Nat) :
    paths size = Usage.exactCost (time 0) 0 :=
  funext fun t => funext fun m => propext ((h size).2.2 t m)

end LeanC.CExpr

namespace LeanC.Native.Control
open LeanC.Clight
open CExpr (Usage)
variable {scope : List Type} {sz sg} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {p : Control a} {b : IntegerBindings} {x : Int} {n : Nat}

/-- The selected arm determines the source charge independently of
whether its result is an integer, a floating value or a pointer. -/
theorem EvalIn.exactYes (test : EvalIn b p x n) (nz : x ≠ 0)
    {yes no : Nat → Usage}
    (guard : ∃ w, ∀ size, p.pathCost b size = Usage.exactCost w 0)
    (arm : ∃ u, ∀ size, yes size = Usage.exactCost u 0) :
    ∃ work, ∀ size, (p.pathCost b size).seq
      ((whenTaken b p true (yes size)).branch (whenTaken b p false (no size))) =
        Usage.exactCost work 0 := by
  obtain ⟨w,h⟩ := guard
  obtain ⟨u,f⟩ := arm
  refine ⟨w+(u+1),fun size => ?_⟩
  erw [Usage.branch,test.choice true,decide_eq_true nz,ite_eq_left rfl,h,f,Usage.unit,
    Usage.seq_exact,Usage.seq_exact] <;> rfl

theorem EvalIn.exactNo (test : EvalIn b p 0 n)
    {yes no : Nat → Usage}
    (guard : ∃ w, ∀ size, p.pathCost b size = Usage.exactCost w 0)
    (arm : ∃ u, ∀ size, no size = Usage.exactCost u 0) :
    ∃ work, ∀ size, (p.pathCost b size).seq
      ((whenTaken b p true (yes size)).branch (whenTaken b p false (no size))) =
        Usage.exactCost work 0 := by
  obtain ⟨w,h⟩ := guard
  obtain ⟨u,f⟩ := arm
  refine ⟨w+(u+1),fun size => ?_⟩
  erw [Usage.branch,test.choice true,ite_eq_right (by decide),h,f,Usage.unit,
    Usage.seq_exact,Usage.seq_exact] <;> rfl

/-- For a fixed input, every permitted source path has the same work and
zero scratch cells. Its charge may differ from the worst case. -/
theorem EvalIn.exactPath (run : EvalIn b p x n) :
    ∃ w, ∀ size, p.pathCost b size = Usage.exactCost w 0 := by
  induction run with
  | @i32 a member => exact ⟨_,fun size => (leaf_cost member).exact size⟩
  | @integer _ a | @scalar _ a => exact ⟨_,fun size => a.scalarCost.exact size⟩
  | cast _ _ ih =>
    obtain ⟨w,h⟩ := ih
    refine ⟨w+1,fun size => ?_⟩
    erw [Control.pathCost,h,Usage.unit,Usage.seq_exact] <;> rfl
  | yes test nz _ guard arm =>
    exact test.exactYes nz guard arm
  | no test _ guard arm =>
    exact test.exactNo guard arm
  | andSkip test guard =>
    obtain ⟨w,h⟩ := guard
    refine ⟨w+0+1,fun size => ?_⟩
    erw [Control.pathCost,test.choice true,ite_eq_right (by decide),h,Usage.unit,Usage.seq_exact,Usage.seq_exact] <;> rfl
  | andRight test nz _ guard arm =>
    obtain ⟨w,h⟩ := guard
    obtain ⟨u,f⟩ := arm
    refine ⟨w+u+1,fun size => ?_⟩
    erw [Control.pathCost,test.choice true,decide_eq_true nz,ite_eq_left rfl,h,f,Usage.unit,
      Usage.seq_exact,Usage.seq_exact] <;> rfl
  | orSkip test nz guard =>
    obtain ⟨w,h⟩ := guard
    refine ⟨w+0+1,fun size => ?_⟩
    erw [Control.pathCost,test.choice false,decide_eq_true nz,ite_eq_right (by decide),h,Usage.unit,
      Usage.seq_exact,Usage.seq_exact] <;> rfl
  | orRight test _ guard arm =>
    obtain ⟨w,h⟩ := guard
    obtain ⟨u,f⟩ := arm
    refine ⟨w+u+1,fun size => ?_⟩
    erw [Control.pathCost,test.choice false,ite_eq_left (by decide),h,f,Usage.unit,
      Usage.seq_exact,Usage.seq_exact] <;> rfl

end LeanC.Native.Control
