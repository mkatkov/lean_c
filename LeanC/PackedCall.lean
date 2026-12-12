import LeanC.PackedStore
import LeanC.IntegerCall

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.IntegerCall

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {dst : IntKind} {w : Nat}
    {field : FieldAccess base source path u' tag v ds (.sliceRead dst w)}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y raw : I → Int} {callee : Callee scope k r} {body : Body k r x y}

/-- A packed write reads the old carrier before replacing only its
selected bits. The assignment includes the call and its arguments. -/
structure PreparedCallUpdate (ctx : ScopedDraft scope)
    (_field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : Callee scope k r) (body : Body k r x y) : Prop where
  call : Prepared ctx tree bindings x callee body
  initialized : ∀ i, rawRange (.sliceRead dst w) (raw i)
  resources : CExpr.ResourceProof ctx source (storeRhs (invoke callee a body))

theorem prepareCallUpdate (field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (init : ∀ i, rawRange (.sliceRead dst w) (raw i))
    (call : Prepared ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source (storeRhs (invoke callee a body)) :=
      by exact sourceResources) :
    field.PreparedCallUpdate ctx raw tree bindings x callee body := ⟨call,init,resources⟩

theorem prepareCallUpdateConstant (field : FieldAccess base source path u' tag v ds (.sliceRead dst w))
    (raw : I → Int) (init : ∀ i, rawRange (.sliceRead dst w) (raw i))
    (call : Prepared (CExpr.constantLimits scope) tree bindings x callee body) :
    field.PreparedCallUpdate (CExpr.constantLimits scope) raw tree bindings x callee body := by
  refine ⟨call,init,CExpr.fixedAssignment (fun n =>
    ⟨(field.constant n).1,(field.constant n).2.trans (field.constant 0).2.symm⟩) ?_⟩
  intro n
  rw [(charges tree callee body n 0).1,(charges tree callee body 0 0).1,(tree.constant n).1,
    (charges tree callee body n 0).2,(charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

theorem PreparedCallUpdate.reload (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (field.updated raw y) (fun i => windowValue dst.signed w (y i)) :=
  field.afterUpdate y h.call.arg.domain h.initialized resources

end LeanC.Native.Aggregate.FieldAccess
