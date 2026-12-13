import LeanC.IntegerPair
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

variable {p q : IntKind} {z result : I → Int} {ref : Callee scope p q}
    {addr : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {next : Pointer (.integer (.fixed dst)) addr} {otherLen : I → Int}
    {other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩}
    {origin : I → Nat} {cell : ∀ i, Fin (otherLen i).toNat} {fn : Body p q z result}

/-- The second call reads through its own pointer in the heap left by
the first store. Both paths use the same typed input context. -/
structure ThenReadAt
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result) : Prop where
  defined : Defined next bindings other origin (fun i => (cell i).val)
  roots : ∀ i, path.RootsAgree bindings out first next other origin i
  known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i)
  readCost : CExpr.ResourceProof ctx (.deref addr)
  linked : Compatible callee body ref fn
  accounted : (contract fn).Accounted ctx ref.toNat
  resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
    (invoke ref (.deref addr) fn) none

theorem thenReadAt
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result)
    (defined : Defined next bindings other origin (fun i => (cell i).val))
    (roots : ∀ i, path.RootsAgree bindings out first next other origin i :=
      by exact sameOrigin _ _ _ _ _)
    (known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i) :=
      by intro _; exact ite_eq_left ⟨rfl,rfl⟩)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide))
    (read : CExpr.ResourceProof ctx (.deref addr) := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
      (invoke ref (.deref addr) fn) none := by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    h.ThenReadAt next other origin cell ref fn :=
  ⟨defined,roots,known,read,linked,accounted,resources⟩

theorem thenReadAtConstant
    (h : PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body)
    (next : Pointer (.integer (.fixed dst)) addr)
    (other : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),otherLen i⟩)
    (origin : I → Nat) (cell : ∀ i, Fin (otherLen i).toNat)
    (ref : Callee scope p q) (fn : Body p q z result)
    (defined : Defined next bindings other origin (fun i => (cell i).val))
    (roots : ∀ i, path.RootsAgree bindings out first next other origin i :=
      by exact sameOrigin _ _ _ _ _)
    (known : ∀ i, (h.updated i).contents (other i).id (cell i).val = some (z i) :=
      by intro _; exact ite_eq_left ⟨rfl,rfl⟩)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    h.ThenReadAt next other origin cell ref fn := by
  have fixed : ∀ n, exprTimeFn (.deref addr) n = exprTimeFn (.deref addr) 0 ∧
      exprMemFn (.deref addr) n = 0 :=
    fun n => ⟨congrArg Nat.succ (next.constant n).1,(next.constant n).2⟩
  exact h.thenReadAt next other origin cell ref fn defined roots known linked
    (CExpr.constantResources fixed) trivial (h.store.resources.seqConstant (fixedInvocation ref fn fixed))

/-- Reading through the original path needs no further pointer or value proof. -/
abbrev ThenReadCall
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result) :=
  h.ThenReadAt path out first element ref fn

theorem thenReadCall
    (h : PreparedCallStore ctx path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide))
    (read : CExpr.ResourceProof ctx (.deref dest) := by exact sourceResources)
    (accounted : (contract fn).Accounted ctx ref.toNat := by exact sourceCosts)
    (resources : CExpr.SequenceProof ctx (.deref dest) (storeRhs (converted dst callee a body))
      (invoke ref (.deref dest) fn) none := by exact ⟨sourceResources,sourceResources,sourceCosts,sourceCosts⟩) :
    h.ThenReadCall ref fn :=
  h.thenReadAt path out first element ref fn h.store.defined
    (linked := linked) (read := read) (accounted := accounted) (resources := resources)

theorem thenReadCallConstant
    (h : PreparedCallStore (CExpr.constantLimits scope) path out first element contents tree bindings x callee body)
    (ref : Callee scope p q) (fn : Body p q (fun i => convertInt dst (y i)) result)
    (linked : Compatible callee body ref fn := by first | exact .inr ⟨rfl,rfl,rfl,rfl⟩ | exact .inl (by decide)) :
    h.ThenReadCall ref fn :=
  h.thenReadAtConstant path out first element ref fn h.store.defined (linked := linked)

namespace ThenReadAt
variable {h : PreparedCallStore ctx path out first element contents tree bindings x callee body}
    (use : h.ThenReadAt next other origin cell ref fn)

include use in
/-- Aliases see the converted value. Every disjoint read needs a
previously known value, even if its numeric index is the same. -/
theorem observed (i : I) :
    if (other i).id = (out i).id ∧ (cell i).val = (element i).val
    then z i = convertInt dst (y i)
    else contents i (other i).id (cell i).val = some (z i) := by
  have known := use.known i
  simp only [updated,Heap.write] at known
  split
  · rename_i eq
    exact (Option.some.inj ((ite_eq_left eq).symm.trans known)).symm
  · rename_i ne
    exact (ite_eq_right ne).symm.trans known

def input (use : h.ThenReadAt next other origin cell ref fn) (i : I) : Input (.integer (.fixed dst)) :=
  ⟨heap i,otherLen i,other i,(h.updated i).contents,(cell i).val,z i,
    Heap.read_some.mpr ⟨cell i,rfl,use.known i⟩,
    (h.store.written i (convert_range dst (y i))).1 (other i) (cell i) (use.known i)⟩

theorem read : PreparedRead ctx next bindings origin use.input := by
  refine ⟨⟨use.defined.domain,use.defined.separate,?_⟩,
    fun i => (h.store.written i (convert_range dst (y i))).1,use.readCost⟩
  intro i
  simp only [input,Int.toNat_natCast]
  exact use.defined.run i

include use in
theorem bodyReady : fn.scalar.Prepared (CExpr.constantLimits (parameterTypes [p])).forReturn := by
  letI := use.defined.domain
  exact prepareScalarConstant fn.scalar

end ThenReadAt
end PreparedCallStore
end Heap.Pointer
end LeanC.Native
