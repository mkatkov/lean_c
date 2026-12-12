import LeanC.ArrayConstruction
import LeanC.IntegerCall

namespace LeanC.Native.Aggregate.ArrayAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall

variable {scope : List Type} {S : Type} [IsCType S] {d : ScalarDecl} {n : Nat}
    {base : CVarRef (ScopedDraft scope) S}
    {source : CExpr (ScopedDraft scope) (CGlobalStaticMemoryBlock d.type n)}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {values : I → Fin n → Option Int} {value : I → Int}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y} {index : I → Fin n}

/-- Require the result of the checked callee to select a known cell on
every input. Check the full read, including the call, before lowering. -/
structure PreparedCall (ctx : ScopedDraft scope) (_access : ArrayAccess d base source path u' tag v ds)
    (values : I → Fin n → Option Int) (tree : Control a) (bindings : I → IntegerBindings)
    (x : I → Int) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) (index : I → Fin n) (value : I → Int) : Prop where
  call : Prepared ctx tree bindings x callee body
  selected : ∀ i, y i = (index i).val
  read : Reads d values index value
  resources : CExpr.ResourceProof ctx
    (.indexAt source rfl (invoke callee a body) : CExpr (ScopedDraft scope) d.type)

theorem prepareCall (access : ArrayAccess d base source path u' tag v ds)
    (call : Prepared ctx tree bindings x callee body)
    (selected : ∀ i, y i = (index i).val) (read : Reads d values index value)
    (resources : CExpr.ResourceProof ctx
      (.indexAt source rfl (invoke callee a body) : CExpr (ScopedDraft scope) d.type) :=
      by exact sourceResources) :
    access.PreparedCall ctx values tree bindings x callee body index value :=
  ⟨call,selected,read,resources⟩

theorem prepareCallConstant (access : ArrayAccess d base source path u' tag v ds)
    (call : Prepared (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) tree bindings x callee body)
    (selected : ∀ i, y i = (index i).val) (read : Reads d values index value) :
    access.PreparedCall (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) values tree bindings x callee body index value := by
  refine ⟨call,selected,read,CExpr.fixedResources fun m => ?_⟩
  change exprTimeFn source m + exprTimeFn (invoke callee a body) m + 1 =
      exprTimeFn source 0 + exprTimeFn (invoke callee a body) 0 + 1 ∧
    max (exprMemFn source m) (exprMemFn (invoke callee a body) m) =
      max (exprMemFn source 0) (exprMemFn (invoke callee a body) 0)
  rw [(charges tree callee body m 0).1,(charges tree callee body 0 0).1,
    (charges tree callee body m 0).2,(charges tree callee body 0 0).2,(tree.constant m).1,
    (access.constant m).1,(access.constant m).2,(access.constant 0).2]
  exact ⟨rfl,rfl⟩

end LeanC.Native.Aggregate.ArrayAccess
