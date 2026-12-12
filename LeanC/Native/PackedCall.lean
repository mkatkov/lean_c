import LeanC.PackedCall
import LeanC.Native.PackedReload
import LeanC.Native.CallFrame
import LeanC.Native.OperandUse

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open LeanC.Native.Parameters LeanC.Native.IntegerCall
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {I : Type u} {ctx : ScopedDraft scope}
    {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {dst : IntKind} {w : Nat}
    {field : FieldAccess base source path u' tag v ds (.sliceRead dst w)}
    {sz : CIntSize} {sg : Bool} {a : CExpr (ScopedDraft scope) (CIntType sz sg)}
    {tree : Control a} {bindings : I → IntegerBindings} {k r : IntKind}
    {x y raw : I → Int} {callee : Callee scope k r} {body : Body k r x y}

/-- A pure integer callee preserves the initialized carrier and the
permission required by the following read-modify-write. -/
theorem preserveCarrier {b off bf ge e m changed} {prior : Int}
    (ready : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead dst w) prior ge e m b off bf)
    (writable : Mem.valid_access m (readChunk (.sliceRead dst w)) b (zOfInt off) .Writable)
    (same : Mem.unchanged_on (fun b _ => Mem.valid_block m b) m changed) :
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead dst w) prior ge e changed b off bf ∧
      Mem.valid_access changed (readChunk (.sliceRead dst w)) b (zOfInt off) .Writable := by
  obtain ⟨layout,range,bound,coord,loaded⟩ := ready
  refine ⟨⟨layout,range,bound,coord,Mem.load_unchanged_on _ _ _ _ _ _ _ same ?_ loaded⟩,?_,writable.2⟩
  · exact fun byte within => Mem.perm_valid_block _ _ _ _ _ (writable.1 byte within)
  · intro byte within
    have perm := writable.1 byte within
    have valid := Mem.perm_valid_block _ _ _ _ _ perm
    exact (same.unchanged_on_perm _ _ _ _ valid valid).mp perm

namespace PreparedCallUpdate
variable (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (size : I → Nat) (extras : Rules ctx.rs)
    [SupportsPure extras ctx.store] [Supports (frameHistory (bytes k)) extras ctx.store]
    [Supports storeHistory extras ctx.store]

def assign (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (blocks : I → block)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :=
  (h.call.operand size extras (tempId (scope.length+1)) tick).thenUse source h.resources
    (.Sassign field.lower.val.2.2) oneStepCosts
    (fun src write => PathCorrect base src path u' tag v ds field.lower.val.1 field.lower.val.2 ∧
      readable field.lower.val.2.1 = some (.sliceRead dst w) ∧
      FitsPointer field.lower.val.1 (annotation (root u' tag v ds)) ∧
      write = statement.Sassign field.lower.val.2.2)
    ⟨field.lower.property,field.readable_field,field.small,rfl⟩
    (fun i _ ge e _ m => ∃ off bf,
      InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
        (.sliceRead dst w) (raw i) ge e m (blocks i) off bf ∧
      Mem.valid_access m (readChunk (.sliceRead dst w)) (blocks i) (zOfInt off) .Writable)
    y
    (fun i => updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      dst w (y i) (blocks i))
    tick limits (by
      rintro i xi ge fn cont e le m ⟨_,_,ready,writable⟩ tr mid changed z out range _ _ _
      obtain ⟨_,same,_,eq⟩ := h.call.observed size extras tick _ out
      obtain ⟨init,valid⟩ := preserveCarrier (field := field) ready writable same
      refine ⟨eq,?_⟩
      rw [← eq]
      exact bitUpdateStep ctx extras (size i) field.lower.property field.small field.readable_field
        init valid (src := r) rfl range (temp_exact _ out.2.2) xi fn cont)

theorem covered
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok) :
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits).Covered := by
  obtain ⟨e,m,alloc,link⟩ := field.callFrame body
  refine ⟨h.call.arg.domain,fun i => ?_⟩
  obtain ⟨off,bf,after,_,_,ready,valid⟩ :=
    initialize_writable_field field.lower.property field.small field.readable_field rfl alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl (h.initialized i)
  exact ⟨Main.noProviders,_,e,_,after,⟨link,(bindings i).initialized scope⟩,off,bf,ready,valid⟩

def storeReload (h : field.PreparedCallUpdate ctx raw tree bindings x callee body)
    (checked : h.resources.ThenRead)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (limits : (h.call.operand size extras (tempId (scope.length+1)) tick).KeepsLimits :=
      by intro _ _ _ _ ok; exact ok)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked
    (h.assign size extras (fun _ =>
      (IntegerCall.initial body (tempId (scope.length+1)) field.layouts).nextblock) tick limits)
    ((h.reload checked.second).assign size extras)
    (h.covered size extras tick limits)
    (by
      rintro i xi ge e le m ⟨_,off,bf,init,writable⟩ _ _ after
        ⟨_,_,_,_,_,called,stored⟩
      obtain ⟨_,same,_,_⟩ := h.call.observed size extras tick _ called
      have ready := (preserveCarrier (field := field) init writable same).1
      exact ⟨_,off,bf,(initialized_after (field := field) ready stored).2⟩)
    tick keeps

end PreparedCallUpdate
end LeanC.Native.Aggregate.FieldAccess
