import LeanC.CallOffset
import LeanC.IntegerPair

namespace LeanC.Native.Heap.Pointer.CallOffset
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.IntegerCall

variable {I : Type u} {scope : List Type} {ctx : ScopedDraft scope}
    {bindings : I → IntegerBindings} {sz sz' : CIntSize} {sg sg' : Bool}
    {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {b : CExpr (ScopedDraft scope) (CIntType sz' sg')}
    {l : Control a} {t : Control b} {k r j s dst : IntKind}
    {x y w v : I → Int} {f : IntegerCall.Callee scope k r} {g : IntegerCall.Callee scope j s} {left : Body k r x y} {right : Body j s w v}
    {one : IntegerCall.Prepared ctx l bindings x f left}
    {ptr : CExpr (ScopedDraft scope) (CPointerType (ScalarDecl.integer (.fixed dst)).type)}
    {p : Pointer (.integer (.fixed dst)) ptr} {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨.integer (.fixed dst),len i⟩}
    {first prev : I → Nat} {cell : ∀ i, Fin (len i).toNat} {contents : I → Contents}
    {h : CallOffset ctx p ref first prev (fun i => (cell i).val) t bindings w g right}

/-- The destination and the stored value both contain calls. Charge the
two calls, their arguments, the pointer path, the conversion and the store. -/
structure StoreCall
    (h : CallOffset ctx p ref first prev (fun i => (cell i).val) t bindings w g right)
    (contents : I → Contents) (one : IntegerCall.Prepared ctx l bindings x f left) : Prop where
  pair : Together one h.call
  valid : ∀ i, ValidContents (heap i) (contents i)
  resources : CExpr.ResourceProof ctx (member (.integer (.fixed dst)) ptr g b right)
    (storeRhs (converted dst f a left))

theorem prepareStoreCall
    (h : CallOffset ctx p ref first prev (fun i => (cell i).val) t bindings w g right)
    (pair : Together one h.call)
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (resources : CExpr.ResourceProof ctx (member (.integer (.fixed dst)) ptr g b right)
      (storeRhs (converted dst f a left)) := by exact sourceResources) :
    h.StoreCall contents one := ⟨pair,valid,resources⟩

theorem prepareStoreCallConstant
    {one : IntegerCall.Prepared (CExpr.constantLimits scope) l bindings x f left}
    (h : CallOffset (CExpr.constantLimits scope) p ref first prev (fun i => (cell i).val)
      t bindings w g right)
    (pair : Together one h.call)
    (valid : ∀ i, ValidContents (heap i) (contents i)) :
    h.StoreCall contents one :=
  ⟨pair,valid,CExpr.fixedAssignment (memberFixed p t g right) (convertedFixed l dst f left)⟩

theorem StoreCall.reload (store : h.StoreCall contents one)
    (resources : CExpr.ResourceProof ctx (member (.integer (.fixed dst)) ptr g b right) :=
      by exact sourceResources) :
    h.Read (fun i => write (contents i) (ref i) (cell i) (convertInt dst (y i)))
      (fun i => convertInt dst (y i)) :=
  ⟨fun i => ValidContents.write (store.valid i) (ref i) (cell i) (convert_range dst (y i)),
    fun _ => ite_eq_left ⟨rfl,rfl⟩,resources⟩

end LeanC.Native.Heap.Pointer.CallOffset
