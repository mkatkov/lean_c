import LeanC.PackedStore
import LeanC.IntegerPair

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

variable {β : Type} [IsCType β] {next : CExpr (ScopedDraft scope) β} {steps : List Nat}
    {j : IntKind} {n : Nat} {other : FieldAccess base next steps u' tag v ds (.sliceRead j n)}
    {sz' : CIntSize} {sg' : Bool} {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {arg : Control b} {p q : IntKind} {z result : I → Int}
    {ref : Callee scope p q} {fn : Body p q z result}
    {first : field.PreparedCallUpdate ctx raw tree bindings x callee body}
    {second : Prepared ctx arg bindings z ref fn}

/-- Both stores must fit together. The second call must agree with
the implementation of the first when they use the same slot. -/
structure PreparedCallUpdate.ThenCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (second : Prepared ctx arg bindings z ref fn) : Prop where
  carrier : field.SameCarrier other
  linked : Together first.call second
  resources : CExpr.SequenceProof ctx source (storeRhs (invoke callee a body))
    next (storeRhs (invoke ref b fn))

theorem PreparedCallUpdate.thenCall
    (first : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (other : FieldAccess base next steps u' tag v ds (.sliceRead j n))
    (second : Prepared ctx arg bindings z ref fn)
    (resources : CExpr.SequenceProof ctx source (storeRhs (invoke callee a body))
      next (storeRhs (invoke ref b fn)))
    (same : field.SameCarrier other := by exact LeanC.Native.Aggregate.FieldAccess.sameCarrier _ _)
    (linked : Together first.call second := by exact LeanC.Native.IntegerCall.Prepared.together _ _) :
    first.ThenCall other second := ⟨same,linked,resources⟩

theorem PreparedCallUpdate.ThenCall.follow (h : first.ThenCall other second) :
    other.PreparedCallUpdate ctx (field.updated raw y) arg bindings z ref fn :=
  other.prepareCallUpdate _ (h.carrier.updated_range y first.initialized) second h.resources.second

end LeanC.Native.Aggregate.FieldAccess
