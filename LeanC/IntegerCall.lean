import LeanC.OperationSequence
import LeanC.ControlConstruction
import LeanC.CallUsage

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel

variable {I : Type u} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k r : IntKind} {x y : I → Int} {bindings : I → IntegerBindings}

/-- Each argument is indexed by its existing declaration and carries the
range proof for the converted value passed at that position. -/
abbrev ParamValues (ks : List IntKind) :=
  (j : Fin ks.length) → {v : Int // InRange (ks.get j) v}

abbrev parameterTypes (ks : List IntKind) := ks.map fun k => (IntegerDecl.fixed k).type

def parameters : (ks : List IntKind) → CVarScope (parameterTypes ks)
  | [] => .nil
  | k :: ks => .cons (IntegerDecl.fixed k).type (parameters ks)

def lookup : {ks : List IntKind} → ParamValues ks → Nat → IntegerBindings
  | [], _, _ => fun _ => none
  | k :: ks, vs, start => fun j =>
    if j = start then some (k,(vs ⟨0,by simp⟩).val)
    else lookup (ks := ks) (fun i => vs i.succ) (start + 1) j

/-- The checked expression in the prototype's own parameter scope. -/
abbrev BodyFor (ks : List IntKind) (r : IntKind) (vs : I → ParamValues ks) (y : I → Int) :=
  CheckedInteger (ScopedDraft (parameterTypes ks)) (fun i => lookup (vs i) 0) (.fixed r) y

variable {ks : List IntKind} {vs : I → ParamValues ks} {limits : ScopedDraft (parameterTypes ks)}

theorem lookup_at (vals : ParamValues ks) (j : Fin ks.length) (start : Nat) :
    lookup vals start (start + j.val) = some (ks.get j,(vals j).val) := by
  induction ks generalizing start with
  | nil => exact Fin.elim0 j
  | cons k ks ih =>
    cases j using Fin.cases with
    | zero => simp only [lookup,Fin.val_zero,Nat.add_zero,ite_true]; rfl
    | succ j =>
      have ne : start + j.succ.val ≠ start := by simp
      simp only [lookup,ite_eq_right ne]
      rw [show start + j.succ.val = start + 1 + j.val by simp [Nat.add_assoc,Nat.add_comm 1]]
      exact ih (fun i => vals i.succ) j _

/-- Reuse the declared slot and its initialization at any parameter position. -/
def argument (vs : I → ParamValues ks) (j : Fin ks.length) :
    BodyFor ks (ks.get j) vs (fun i => (vs i j).val) :=
  .temp _ ⟨j.val, by
    change (parameterTypes ks)[j.val]? = some _
    simp only [parameterTypes,List.getElem?_map,List.getElem?_eq_getElem j.isLt,Option.map_some]
    rfl⟩ (fun i => by
      have h := lookup_at (vs i) j 0
      rw [Nat.zero_add] at h
      exact h)
    (fun i => (vs i j).property)

def definition (b : BodyFor ks r vs y)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (vs i) 0) y) :=
  mkFuncWithBody (CFunctionType.mk : CFunctionType (parameters ks) false (IntegerDecl.fixed r).type)
    (.integer ready)

theorem defined (b : BodyFor ks r vs y)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (vs i) 0) y) :
    (definition b ready).Executable := .defined

theorem costs (b : BodyFor ks r vs y)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (vs i) 0) y) (n : Nat) :
    (definition b ready).declaredTime n = exprTimeFn b.term.expr 0 + 1 ∧
    (definition b ready).declaredMem n = ks.length := by
  change exprTimeFn b.term.expr n + 1 = _ ∧ exprMemFn b.term.expr n + (parameterTypes ks).length = _
  rw [(b.term.scalarCost n).1,(b.term.scalarCost n).2.1,Nat.zero_add,List.length_map]
  exact ⟨rfl,rfl⟩

/-- This also characterizes the actual source usage relation. Body work
is exact, return adds one unit and each parameter occupies a live cell. -/
theorem usage_exact (b : BodyFor ks r vs y)
    (ready : Control.Prepared limits (.integer b.term) (fun i => lookup (vs i) 0) y) (n t m : Nat) :
    (definition b ready).usage n t m ↔
      t = exprTimeFn b.term.expr 0 + 1 ∧ m = ks.length := by
  change (∃ a c, b.term.expr.usage n a c ∧ t = a + 1 ∧ m = c + (parameterTypes ks).length) ↔ _
  simp only [(b.term.scalarCost n).2.2,parameterTypes,List.length_map]
  constructor
  · rintro ⟨_,_,⟨rfl,rfl⟩,rfl,rfl⟩
    exact ⟨rfl,Nat.zero_add _⟩
  rintro ⟨rfl,rfl⟩
  exact ⟨_,_,⟨rfl,rfl⟩,rfl,(Nat.zero_add _).symm⟩

def singleton (k : IntKind) (z : Int) : ParamValues [k]
  | ⟨0,_⟩ => ⟨convertInt k z,convert_range k z⟩

/-- A single parameter, whose value is the conversion of the actual argument.
The existing integer derivation establishes definedness on the caller's domain. -/
abbrev Body (k r : IntKind) (x y : I → Int) :=
  BodyFor [k] r (fun i => singleton k (x i)) y

abbrev params (k : IntKind) := CVarScope.cons (IntegerDecl.fixed k).type .nil

abbrev Callee (scope : List Type) (k r : IntKind) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params k) false (IntegerDecl.fixed r).type)

def prototype (k r : IntKind) : CFunctionType (params k) false (IntegerDecl.fixed r).type := .mk

def contract (body : Body k r x y) : CFunc :=
  measureFunc (prototype k r) body.term.expr (CFunc.returnWork body.term.expr)
    (CFunc.returnCells body.term.expr) ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_succ _⟩

def terms (k : IntKind) (a : CExpr (ScopedDraft scope) (CIntType sz sg))
    (i : Fin [(IntegerDecl.fixed k).type].length) :
    @CExpr (ScopedDraft scope) _ ([(IntegerDecl.fixed k).type].get i) ((params k).witnessAt i) :=
  match i with
  | ⟨0,_⟩ => (.cast a (.integer k.size k.signed) : CExpr (ScopedDraft scope) (CIntType k.size k.signed))

def invoke (callee : IntegerCall.Callee scope k r) (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :=
  (contract body).invoke callee rfl (terms k a)

/-- Count the conversion, return and dispatch once each. The parameter
occupies one cell during the call. Any size measure for the callee gives
the same bound for this family of fixed expression trees. -/
theorem charges (tree : Control a) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) (n m : Nat) :
    exprTimeFn (invoke callee a body) n = exprTimeFn a n + 1 + (exprTimeFn body.term.expr m + 1) + 1 ∧
    exprMemFn (invoke callee a body) n = 1 := by
  change (exprTimeFn a n + 1 + 0) + (exprTimeFn body.term.expr n + 1) + 1 = _ ∧
    max (exprMemFn a n) (exprMemFn body.term.expr n + 1) = 1
  rw [(body.term.scalarCost n).1,(body.term.scalarCost m).1,(tree.constant n).2,
    (body.term.scalarCost n).2.1]
  exact ⟨rfl,rfl⟩

structure Prepared (ctx : ScopedDraft scope) (tree : Control a)
    (bindings : I → IntegerBindings) (x : I → Int) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  arg : Control.Prepared ctx tree bindings x
  resources : CExpr.ResourceProof ctx (invoke callee a body)

namespace Prepared
variable {ctx : ScopedDraft scope} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}

/-- The full call was admitted in the caller's actual context. Its pure
callee also has a constant bound in the parameter scope. -/
theorem bodyReady (h : Prepared ctx tree bindings x callee body) :
    Control.Prepared (CExpr.constantLimits (parameterTypes [k])) (.integer body.term)
      (fun i => lookup (singleton k (x i)) 0) y := by
  letI := h.arg.domain
  exact Control.prepareConstant _ fun i => ⟨0,.checked body i⟩

def implementation (h : Prepared ctx tree bindings x callee body) :=
  definition body h.bodyReady

theorem implementation_exact (h : Prepared ctx tree bindings x callee body) :
    h.implementation.Executable ∧
    h.implementation.invoke callee rfl (terms k a) = invoke callee a body ∧
    CExpr.ResourceProof ctx (h.implementation.invoke callee rfl (terms k a)) :=
  ⟨.defined,rfl,h.resources⟩

end Prepared

theorem prepare {ctx : ScopedDraft scope} (arg : Control.Prepared ctx tree bindings x)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y)
    (resources : CExpr.ResourceProof ctx (invoke callee a body) := by exact sourceResources) :
    Prepared ctx tree bindings x callee body := ⟨arg,resources⟩

theorem prepareConstant [Nonempty I] (tree : Control a)
    (run : ∀ i, ∃ tests, Control.EvalIn (bindings i) tree (x i) tests)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) :
    Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) tree bindings x callee body := by
  refine ⟨tree.prepareConstant run,CExpr.fixedResources fun n => ?_⟩
  rw [(charges tree callee body n 0).1,(charges tree callee body 0 0).1,(tree.constant n).1,
    (charges tree callee body n 0).2,(charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

end LeanC.Native.IntegerCall
