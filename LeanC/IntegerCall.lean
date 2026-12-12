import LeanC.ControlConstruction
import LeanC.Func

namespace LeanC.Native.IntegerCall
open LeanC.Clight LeanC.Clight.IntegerModel

variable {I : Type u} {scope : List Type} {sz : CIntSize} {sg : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)} {tree : Control a}
    {k r : IntKind} {x y : I → Int} {bindings : I → IntegerBindings}

def parameter (k : IntKind) (z : Int) : IntegerBindings :=
  fun j => if j = 0 then some (k,z) else none

/-- A single parameter, whose value is the conversion of the actual argument.
The existing integer derivation establishes definedness on the caller's domain. -/
abbrev Body (k r : IntKind) (x y : I → Int) :=
  CheckedInteger (ScopedDraft [(IntegerDecl.fixed k).type])
    (fun i => parameter k (convertInt k (x i))) (.fixed r) y

abbrev params (k : IntKind) := CVarScope.cons (IntegerDecl.fixed k).type .nil

abbrev Callee (scope : List Type) (k r : IntKind) :=
  CVarRef (ScopedDraft scope) (CFunctionType (params k) false (IntegerDecl.fixed r).type)

def prototype (k r : IntKind) : CFunctionType (params k) false (IntegerDecl.fixed r).type := .mk

def contract (body : Body k r x y) : CFunc :=
  mkFuncWithBody (prototype k r) body.term.expr (returnTime (exprTimeCost body.term.expr)).val
    (fun n => exprMemFn body.term.expr n + 1) ⟨fun _ => Nat.le_succ _,fun _ => Nat.le_succ _⟩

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
