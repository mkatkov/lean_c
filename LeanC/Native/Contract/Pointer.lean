import LeanC.Contract.Pointer
import LeanC.Native.HeapCallStore

/-! Clight dispatch after evaluating the address and value in order. -/
namespace LeanC.Native.PointerContract
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native
open LeanC.Native.IntegerCall LeanC.Native.Heap LeanC.Native.Heap.WriteThrough
open LeanC.Native.Resource LeanC.CExpr.ComputesScalar
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type}
    {κ : IntKind} {writer : FunctionRef scope (fixedDecl κ)}
    {root : CVarRef (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {inputs : I → IntegerBindings} {start : I → Nat}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {ref : ∀ i, CDynamicMemoryBlock (heap i) ⟨fixedDecl κ,len i⟩}
    {initial final : I → Contents}
    {p : CExpr (ScopedDraft scope) (CPointerType (fixedDecl κ).type)}
    {a : CExpr (ScopedDraft scope) (fixedDecl κ).type}
    {mid : I → Contents} {pos : I → Nat} {z : I → Int}

/-- The join and saved address required at dispatch. The second operand
can write the element used by the first to select that address. -/
theorem dispatch {ids i n le m xi g e}
    (ptr : Evaluation writer root inputs ref start p initial mid (.address pos))
    (arg : Evaluation writer root inputs ref start a mid final (.number z))
    (entry : ptr.entry ids i xi g e le m) :
    (∀ tr l after, ptr.result ids i n le m tr l after → arg.entry ids i xi g e l after) ∧
    ∀ tr l after, Certified.sequencePost (fun j => ptr.result ids j n)
      (fun j => arg.result ids j (n+1)) i le m tr l after →
      tr = E0 ∧ PTree.get (tempId (Evaluation.firstSlot scope n + 1)) l =
        some (ptrValue (fixedDecl κ) (ids (ref i).id) (pos i)) ∧
      (PTree.get (tempId (Evaluation.firstSlot scope (n+1))) l).bind (observeInt κ) =
        some (z i) ∧ Agrees (heap i) (final i) ids after := by
  refine ⟨fun _ _ _ r => r.2.advance entry arg,?_⟩
  rintro _ l after ⟨_,_,_,_,rfl,⟨rfl,one⟩,rfl,two⟩
  exact ⟨rfl,(two.kept _ (by unfold Evaluation.firstSlot; omega)).trans one.address.1,
    two.observe,two.agree⟩

end LeanC.Native.PointerContract
