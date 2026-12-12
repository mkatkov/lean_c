import LeanC.Native.OperationSequence
import LeanC.Native.FieldStore
import LeanC.Native.PointerConstruction

namespace LeanC.Native
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {d : ScalarDecl} {env : I → IntegerBindings} {value : I → d.Value}
    {rhs : CheckedScalarExpr (ScopedDraft scope) env d value .x86_64}

namespace Aggregate.FieldAccess
variable {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {field : FieldAccess base source path u' tag v ds (.plainRead d.kind)}

/-- Use the initialization established by the assignment, with no
intermediate memory or value supplied by the caller. -/
def PreparedStore.storeReload (h : field.PreparedStore ctx rhs)
    (checked : CExpr.SequenceProof ctx source (storeRhs rhs.term.expr) source none)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked
    (h.assign size extras (fun _ => initial.nextblock))
    ((h.reload checked.second).assign size extras)
    (h.covered size extras initial)
    (by
      rintro i xi ge e le m ⟨_,same,binding,_⟩ _ _ after ⟨_,_,_,_,off,_,_,_,ready⟩
      exact ⟨initial.nextblock,off,.Full,(ready ge e same binding).2.1⟩)
    tick keeps

end Aggregate.FieldAccess

namespace Heap.Pointer
variable {dest : CExpr (ScopedDraft scope) (CPointerType d.type)} {path : Pointer d dest}
    {heap : I → CHeap scalarTarget} {len : I → Int}
    {out : ∀ i, CDynamicMemoryBlock (heap i) ⟨d,len i⟩} {first : I → Nat}
    {element : ∀ i, Fin (len i).toNat} {contents : I → Contents}

/-- The second computation may repeat all the displacement tests. The
store preserves the inputs, allocation identities and the updated heap. -/
def PreparedScalarStore.storeReload (h : PreparedScalarStore ctx path out first element contents rhs)
    (checked : CExpr.SequenceProof ctx (.deref dest) (storeRhs rhs.term.expr) (.deref dest) none)
    (size : I → Nat) (extras : Rules ctx.rs)
    [Supports (guardedStoreHistory path.testsBound) extras ctx.store] [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked
    (h.assign size extras (fun _ => frameBlock initial.nextblock))
    (((h.reload checked.second).assign size extras).atInputs (fun i => (i,frameBlock initial.nextblock)))
    (h.covered size extras initial)
    (by
      rintro i xi ge e le m _ _ mid after ⟨_,_,_,_,ready,agree,_⟩
      exact ⟨ready,agree⟩)
    tick keeps

end Heap.Pointer
end LeanC.Native
