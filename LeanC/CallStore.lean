import LeanC.IntegerCall
import LeanC.ScalarStore
import LeanC.OperationSequence

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r dst : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : IntegerCall.Body k r x y}

namespace IntegerCall

/-- This conversion belongs to the assignment. Its work is charged even
when Clight implements it as part of the store instruction. -/
def converted (dst : IntKind) (callee : IntegerCall.Callee scope k r)
    (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :
    CExpr (ScopedDraft scope) (CIntType dst.size dst.signed) :=
  .cast (invoke callee a body) (.integer dst.size dst.signed)

theorem convertedFixed (tree : Control a) (dst : IntKind) (callee : IntegerCall.Callee scope k r)
    (body : Body k r x y) (n : Nat) :
    exprTimeFn (converted dst callee a body) n = exprTimeFn (converted dst callee a body) 0 ∧
    exprMemFn (converted dst callee a body) n = exprMemFn (converted dst callee a body) 0 := by
  change exprTimeFn (invoke callee a body) n + 1 = exprTimeFn (invoke callee a body) 0 + 1 ∧
    exprMemFn (invoke callee a body) n = exprMemFn (invoke callee a body) 0
  rw [(charges tree callee body n 0).1,(charges tree callee body 0 0).1,(tree.constant n).1,
    (charges tree callee body n 0).2,(charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

end IntegerCall

open IntegerCall

namespace Aggregate.FieldAccess
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst))}

structure PreparedCallStore (ctx : ScopedDraft scope)
    (_field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  call : Prepared ctx tree bindings x callee body
  resources : CExpr.ResourceProof ctx source (storeRhs (converted dst callee a body))

theorem prepareCallStore (field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (call : Prepared ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source (storeRhs (converted dst callee a body)) :=
      by exact sourceResources) :
    field.PreparedCallStore ctx tree bindings x callee body := ⟨call,resources⟩

theorem prepareCallStoreConstant
    (field : FieldAccess base source path u' tag v ds (.plainRead (.scalarInt dst)))
    (call : Prepared (CExpr.constantLimits scope) tree bindings x callee body) :
    field.PreparedCallStore (CExpr.constantLimits scope) tree bindings x callee body :=
  ⟨call,CExpr.fixedAssignment (fun n =>
    ⟨(field.constant n).1,(field.constant n).2.trans (field.constant 0).2.symm⟩)
    (convertedFixed tree dst callee body)⟩

theorem PreparedCallStore.reload (h : field.PreparedCallStore ctx tree bindings x callee body)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (fun i => convertInt dst (y i)) (fun i => convertInt dst (y i)) :=
  ⟨h.call.arg.domain,fun i => field.plain_observe (convert_range dst (y i)),resources⟩

end Aggregate.FieldAccess

namespace Heap.Pointer
variable {dest : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {path : Pointer (.integer (.fixed dst)) dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}

structure PreparedCallStore (ctx : ScopedDraft scope) (path : Pointer (.integer (.fixed dst)) dest)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩)
    (first : I → Nat) (element : ∀ i, Fin (len i).toNat) (contents : I → Contents)
    (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  call : IntegerCall.Prepared ctx tree bindings x callee body
  store : StoreContract ctx path out first element contents bindings (converted dst callee a body)

theorem prepareCallStore (call : IntegerCall.Prepared ctx tree bindings x callee body)
    (defined : Defined path bindings out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (resources : CExpr.ResourceProof ctx (.deref dest) (storeRhs (converted dst callee a body)) :=
      by exact sourceResources) :
    PreparedCallStore ctx path out first element contents tree bindings x callee body :=
  ⟨call,defined,valid,resources⟩

theorem prepareCallStoreConstant
    (call : IntegerCall.Prepared (CExpr.constantLimits scope) tree bindings x callee body)
    (defined : Defined path bindings out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i)) :
    PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body :=
  ⟨call,defined,valid,CExpr.fixedAssignment (fun n =>
    ⟨congrArg Nat.succ (path.constant n).1,
      (path.constant n).2.trans (path.constant 0).2.symm⟩)
    (convertedFixed tree dst callee body)⟩

namespace PreparedCallStore
variable (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)

def updated (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (i : I) : Input (.integer (.fixed dst)) :=
  ⟨heap i,len i,out i,write (contents i) (out i) (element i) (convertInt dst (y i)),
    (element i).val,convertInt dst (y i),(h.store.written i (convert_range dst (y i))).2,
    convert_range dst _⟩

theorem reload (resources : CExpr.ResourceProof ctx (.deref dest) := by exact sourceResources) :
    PreparedRead ctx path bindings first h.updated := by
  refine ⟨⟨h.store.defined.domain,h.store.defined.separate,?_⟩,
    fun i => (h.store.written i (convert_range dst (y i))).1,resources⟩
  intro i
  simp only [updated,Int.toNat_natCast]
  exact h.store.defined.run i

end PreparedCallStore
end Heap.Pointer
end LeanC.Native
