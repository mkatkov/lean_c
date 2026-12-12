import LeanC.FieldConstruction
import LeanC.PointerConstruction

/-! Ordinary stores replace a complete scalar. Conversions are operations
on the checked right operand and participate in the source cost. -/
namespace LeanC.Clight.ScalarDecl
open LeanC.Native.Aggregate IntegerModel FloatModel ScalarModel

/-- The representation used by field carriers and the partial heap.
Floating observations include both explicit IEEE bits and results rounded
from integers. Width restriction is the identity on every checked result. -/
def stored : (d : ScalarDecl) → d.Value → Int
  | .integer k, z => convertInt k.kind z
  | .floating f, z => convertInt (floatBitsKind f) (encodeClass f (observationClass f z))

theorem stored_range (d : ScalarDecl) (z : d.Value) : scalarRange d.kind (d.stored z) := by
  cases d <;> exact convert_range _ _

end LeanC.Clight.ScalarDecl

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel
variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {d : ScalarDecl} {env : I → IntegerBindings} {value : I → d.Value}
    {rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64}

namespace Aggregate.FieldAccess
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead d.kind)}

/-- No initial value is required. The declared selection rules out
packed members and inherited volatile qualification. -/
structure PreparedStore (ctx : ScopedDraft scope)
    (_field : FieldAccess base source path u' tag v ds (.plainRead d.kind))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64) : Prop where
  domain : Nonempty I
  resources : CExpr.ResourceProof ctx source (storeRhs rhs.term.expr)

theorem prepareStore [Nonempty I] (field : FieldAccess base source path u' tag v ds (.plainRead d.kind))
    (ctx : ScopedDraft scope) (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64)
    (resources : CExpr.ResourceProof ctx source (storeRhs rhs.term.expr) := by exact sourceResources) :
    field.PreparedStore ctx rhs := ⟨inferInstance,resources⟩

theorem prepareStoreConstant [Nonempty I]
    (field : FieldAccess base source path u' tag v ds (.plainRead d.kind))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64) :
    field.PreparedStore (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) rhs :=
  ⟨inferInstance,CExpr.constantAssignment field.constant rhs.term.scalarCost⟩

theorem plain_observe {kind : ScalarModel.ScalarKind} {x : Int}
    (a : FieldAccess base source path u' tag v ds (.plainRead kind))
    (range : scalarRange kind x) : a.observe x = some x := by
  obtain ⟨y,read⟩ := (a.domain x).mpr range
  have h := read
  unfold observe at h
  obtain ⟨_,_,val⟩ := Option.bind_eq_some_iff.mp h
  cases kind <;> rw [readFieldValue] at val <;> split at val <;> try contradiction
  all_goals
    obtain ⟨rfl,_⟩ := checkInt_some.mp val
    exact read

theorem PreparedStore.readback (_h : field.PreparedStore ctx rhs) (i : I) :
    field.observe (d.stored (value i)) = some (d.stored (value i)) :=
  field.plain_observe (d.stored_range _)

/-- Consuming the result is a separate operation with its own charges. -/
theorem PreparedStore.reload (h : field.PreparedStore ctx rhs)
    (resources : CExpr.ResourceProof ctx source := by exact sourceResources) :
    field.PreparedRead ctx (fun i => d.stored (value i)) (fun i => d.stored (value i)) :=
  ⟨h.domain,h.readback,resources⟩

end Aggregate.FieldAccess

namespace Heap.Pointer
variable {dest : CExpr (ScopedDraft scope) (CPointerType d.type)} {path : Pointer d dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}

/-- The destination may be unknown before this operation. Every other
known live cell must already have a valid representation. -/
abbrev PreparedScalarStore (ctx : ScopedDraft scope) (path : Pointer d dest)
    {heap : I → CHeap scalarTarget} {len : I → Int}
    (out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩) (first : I → Nat)
    (element : ∀ i, Fin (len i).toNat) (contents : I → Contents)
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64) : Prop :=
  StoreContract ctx path out first element contents env rhs.term.expr

theorem prepareScalarStore (ctx : ScopedDraft scope)
    (defined : Defined path env out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64)
    (resources : CExpr.ResourceProof ctx (.deref dest) (storeRhs rhs.term.expr) := by exact sourceResources) :
    PreparedScalarStore ctx path out first element contents rhs := ⟨defined,valid,resources⟩

theorem prepareScalarStoreConstant (defined : Defined path env out first (fun i => (element i).val))
    (valid : ∀ i, ValidContents (heap i) (contents i))
    (rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64) :
    PreparedScalarStore (((ScopedDraft.empty scope).requiring (.time TimeComplexity_O1)).requiring
      (.memory MemoryComplexity_O1)) path out first element contents rhs :=
  ⟨defined,valid,CExpr.constantAssignment (fun n =>
    ⟨congrArg Nat.succ (path.constant n).1,(path.constant n).2⟩) rhs.term.scalarCost⟩

theorem PreparedScalarStore.written (h : PreparedScalarStore ctx path out first element contents rhs)
    (i : I) :
    let z := d.stored (value i)
    let updated := write (contents i) (out i) (element i) z
    ValidContents (heap i) updated ∧ read? updated (out i) (element i).val = some z :=
  StoreContract.written h i (d.stored_range _)

def PreparedScalarStore.updated (h : PreparedScalarStore ctx path out first element contents rhs)
    (i : I) : Input d :=
  ⟨heap i,len i,out i,write (contents i) (out i) (element i) (d.stored (value i)),
    (element i).val,d.stored (value i),(h.written i).2,d.stored_range _⟩

theorem PreparedScalarStore.reload (h : PreparedScalarStore ctx path out first element contents rhs)
    (resources : CExpr.ResourceProof ctx (.deref dest) := by exact sourceResources) :
    PreparedRead ctx path env first h.updated := by
  refine ⟨⟨h.defined.domain,h.defined.separate,?_⟩,fun i => (h.written i).1,resources⟩
  intro i
  simp only [updated,Int.toNat_natCast]
  exact h.defined.run i

end Heap.Pointer
end LeanC.Native
