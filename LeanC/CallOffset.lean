import LeanC.CallStore

namespace LeanC.Native.Heap.Pointer
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y : I → Int} {callee : IntegerCall.Callee scope k r} {body : Body k r x y}
variable {d : ScalarDecl} {ptr : CExpr (ScopedDraft scope) (CPointerType d.type)}
    {p : Pointer d ptr} {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩} {first prev pos : I → Nat}
    {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents} {z : I → Int}
    {value : I → d.Value} {rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64}

def shifted (ptr : CExpr (ScopedDraft scope) (CPointerType d.type))
    (callee : IntegerCall.Callee scope k r) (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :
    CExpr (ScopedDraft scope) (CPointerType d.type) :=
  .ptrAdd ptr (invoke callee a body) rfl

/-- Compute the displacement in mathematical integers. The original
pointer path and its final sum can each reach the one-past position. -/
structure CallOffset (ctx : ScopedDraft scope) (p : Pointer d ptr)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first prev pos : I → Nat)
    (tree : Control a) (bindings : I → IntegerBindings) (x : I → Int)
    (callee : IntegerCall.Callee scope k r) (body : Body k r x y) : Prop where
  base : Defined p bindings ref first prev
  call : IntegerCall.Prepared ctx tree bindings x callee body
  step : ∀ i, (prev i : Int) + y i = (pos i : Int)
  inside : ∀ i, pos i ≤ (len i).toNat
  resources : CExpr.ResourceProof ctx (shifted (d := d) ptr callee a body)

namespace CallOffset

theorem prepare (base : Defined p bindings ref first prev)
    (call : IntegerCall.Prepared ctx tree bindings x callee body)
    (step : ∀ i, (prev i : Int) + y i = (pos i : Int))
    (inside : ∀ i, pos i ≤ (len i).toNat)
    (resources : CExpr.ResourceProof ctx (shifted (d := d) ptr callee a body) :=
      by exact sourceResources) :
    CallOffset ctx p ref first prev pos tree bindings x callee body :=
  ⟨base,call,step,inside,resources⟩

theorem fixed (p : Pointer d ptr) (tree : Control a) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) (n : Nat) :
    let dest := shifted (d := d) ptr callee a body
    exprTimeFn dest n = exprTimeFn dest 0 ∧ exprMemFn dest n = exprMemFn dest 0 := by
  change exprTimeFn ptr n + exprTimeFn (invoke callee a body) n + 1 =
      exprTimeFn ptr 0 + exprTimeFn (invoke callee a body) 0 + 1 ∧
    max (exprMemFn ptr n) (exprMemFn (invoke callee a body) n) =
      max (exprMemFn ptr 0) (exprMemFn (invoke callee a body) 0)
  rw [(p.constant n).1,(p.constant n).2,(p.constant 0).2,(charges tree callee body n 0).1,
    (charges tree callee body 0 0).1,(tree.constant n).1,(charges tree callee body n 0).2,
    (charges tree callee body 0 0).2]
  exact ⟨rfl,rfl⟩

theorem prepareConstant (base : Defined p bindings ref first prev)
    (call : IntegerCall.Prepared (CExpr.constantLimits scope) tree bindings x callee body)
    (step : ∀ i, (prev i : Int) + y i = (pos i : Int))
    (inside : ∀ i, pos i ≤ (len i).toNat) :
    CallOffset (CExpr.constantLimits scope) p ref first prev pos tree bindings x callee body :=
  ⟨base,call,step,inside,CExpr.fixedResources (fixed p tree callee body)⟩

abbrev member (d : ScalarDecl) (ptr : CExpr (ScopedDraft scope) (CPointerType d.type))
    (callee : IntegerCall.Callee scope k r) (a : CExpr (ScopedDraft scope) (CIntType sz sg)) (body : Body k r x y) :=
  CExpr.deref (shifted (d := d) ptr callee a body)

theorem memberFixed (p : Pointer d ptr) (tree : Control a) (callee : IntegerCall.Callee scope k r) (body : Body k r x y) (n : Nat) :
    let dst := member d ptr callee a body
    exprTimeFn dst n = exprTimeFn dst 0 ∧ exprMemFn dst n = exprMemFn dst 0 :=
  ⟨congrArg Nat.succ (fixed p tree callee body n).1,(fixed p tree callee body n).2⟩

/-- Dereferencing requires a strict bound, expressed by a finite index.
Only reads need the old value to be known. -/
structure Read (h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body)
    (contents : I → Contents) (z : I → Int) : Prop where
  valid : ∀ i, ValidContents (heap i) (contents i)
  known : ∀ i, contents i (ref i).id (cell i).val = some (z i)
  resources : CExpr.ResourceProof ctx (member d ptr callee a body)

structure StoreAt (h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body)
    (contents : I → Contents)
    (rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64) : Prop where
  valid : ∀ i, ValidContents (heap i) (contents i)
  resources : CExpr.ResourceProof ctx (member d ptr callee a body) (storeRhs rhs.term.expr)

variable {h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body}

theorem prepareRead
    (h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (known : ∀ i, contents i (ref i).id (cell i).val = some (z i))
    (resources : CExpr.ResourceProof ctx (member d ptr callee a body) := by exact sourceResources) :
    h.Read contents z := ⟨valid,known,resources⟩

theorem prepareStore
    (h : CallOffset ctx p ref first prev (fun i => (cell i).val) tree bindings x callee body)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64)
    (resources : CExpr.ResourceProof ctx (member d ptr callee a body) (storeRhs rhs.term.expr) :=
      by exact sourceResources) : h.StoreAt contents rhs := ⟨valid,resources⟩

theorem prepareReadConstant
    (h : CallOffset (CExpr.constantLimits scope) p ref first prev (fun i => (cell i).val)
      tree bindings x callee body)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (known : ∀ i, contents i (ref i).id (cell i).val = some (z i)) :
    h.Read contents z := ⟨valid,known,CExpr.fixedResources (memberFixed p tree callee body)⟩

theorem prepareStoreConstant
    (h : CallOffset (CExpr.constantLimits scope) p ref first prev (fun i => (cell i).val)
      tree bindings x callee body)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) bindings d value .x86_64) :
    h.StoreAt contents rhs :=
  ⟨valid,CExpr.fixedAssignment (memberFixed p tree callee body) fun n =>
    ⟨(rhs.term.scalarCost n).1,(rhs.term.scalarCost n).2.1.trans (rhs.term.scalarCost 0).2.1.symm⟩⟩

theorem StoreAt.reload (s : h.StoreAt contents rhs)
    (resources : CExpr.ResourceProof ctx (member d ptr callee a body) := by exact sourceResources) :
    h.Read (fun i => write (contents i) (ref i) (cell i) (d.stored (value i)))
      (fun i => d.stored (value i)) :=
  ⟨fun i => ValidContents.write (s.valid i) _ _ (d.stored_range _),
    fun _ => ite_eq_left ⟨rfl,rfl⟩,
    resources⟩

end CallOffset
end LeanC.Native.Heap.Pointer
