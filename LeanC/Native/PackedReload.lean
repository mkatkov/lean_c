import LeanC.Native.PackedStore

namespace LeanC.Native.Aggregate.FieldAccess
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int} {k : IntKind} {w : Nat}
    {bindings : I → IntegerBindings} {d : IntegerDecl}
    {rhs : CheckedInteger (ScopedDraft scope) bindings d value}
    {field : FieldAccess base source path u' tag v ds (.sliceRead k w)}

/-- Recover the complete carrier at the source position in the actual
post-memory. The read needs no assumption about the updated bytes. -/
theorem initialized_after {ge e m b off bf le tr mid after} {prior x : Int}
    (init : InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) prior ge e m b off bf)
    (post : updatePost base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      k w x b le m tr mid after) :
    Mem.store (readChunk (.sliceRead k w)) m b (zOfInt off)
      (carrier (.sliceRead k w) (Packed.replace field.point.2 w prior x)) = some after ∧
    InitializedAt base.toNat (root u' tag v ds) field.lower.val.1 field.lower.val.2.2
      (.sliceRead k w) (Packed.replace field.point.2 w prior x) ge e after b off bf := by
  obtain ⟨envEq,valid,bound,coord,load⟩ := init
  obtain ⟨_,_,_,_,same,written,_⟩ := post
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans same))
  obtain ⟨_,_,slice,_,fits,measured,_⟩ := field.lower.property.exact field.globals rfl
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  have position := congrArg Prod.snd (Option.some.inj (field.point_eq.symm.trans (field.located coord)))
  change field.point.2 = positionOf bf at position
  have ok := field.admits valid
  rw [position] at ok ⊢
  have stored := written.exactStore ok (by rw [fits.unsigned field.small]; exact load)
  rw [fits.unsigned field.small] at stored
  have next := Packed.range ok x
  refine ⟨stored,envEq,next,bound,coord,?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ stored,
    carrier_roundtrip (read_layout field.readable_field slice).2 next]

def PreparedUpdate.storeReload (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    [SupportsPure extras ctx.store] (checked : h.resources.ThenRead)
    (initial : mem := Mem.empty)
    (tick : ∀ n, Tick (required extras) (withExtras oneStepCosts ctx.store) n := by exact standard_tick)
    (keeps : Certified.KeepsLimits extras ctx.store := by intro _ _ _ _ ok; exact ok) :=
  Certified.sequence checked
    (h.assign size extras (fun _ => initial.nextblock))
    ((h.reload checked.second).assign size extras)
    (h.covered size extras initial)
    (by
      rintro i xi ge e le m ⟨_,off,bf,init,_⟩ tr mid after post
      exact ⟨_,off,bf,(initialized_after (field := field) init post.1).2⟩)
    tick keeps

end LeanC.Native.Aggregate.FieldAccess
