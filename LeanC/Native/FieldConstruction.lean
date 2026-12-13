import LeanC.FieldConstruction
import LeanC.Native.FieldCoordinates
import LeanC.Native.CertifiedUpdate
import LeanC.Native.Coverage

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {scope : List Type} {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef (ScopedDraft scope) S} {source : CExpr (ScopedDraft scope) α}
    {path : List Nat} {fs : List Type} {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs}
    {r : FieldRead} {ctx : ScopedDraft scope} {I : Type u} {raw value : I → Int}

namespace DeclaredPath
/-- Lowering computes the composite environment and the exact field tree.
It only requires evidence from the source declaration. -/
def lower (a : DeclaredPath base source path u' tag v ds) :=
  certifyPath u' tag v ds a.original a.agrees a.unique

theorem small (a : DeclaredPath base source path u' tag v ds) :
    FitsPointer a.lower.val.1 (annotation (root u' tag v ds)) := by
  have fits := a.fits
  rw [FieldLayout.root_eq a.lower.property.registration v] at fits
  exact fits

def layoutProgram (u' : Bool) (tag : Nat) (ds : MemberEncodings fs)
    (unique : UniqueTags (declarations u' tag ds)) : program :=
  let ce := register u' tag ds unique
  ⟨[],[],tempId 0,(declarations u' tag ds).map lowerRow,ce.val,ce.property⟩

def layouts (a : DeclaredPath base source path u' tag v ds) : program :=
  layoutProgram u' tag ds a.unique

def globals (a : DeclaredPath base source path u' tag v ds) : genv :=
  globalenv a.layouts

/-- Every successful target coordinate agrees with the byte and bit
offsets computed in the original LeanC expression. -/
theorem located (a : DeclaredPath base source path u' tag v ds) {x : Int} {bf : bitfield}
    (measured : coordinates a.lower.val.1 a.lower.val.2.2 = some (x,bf)) :
    FieldLayout.locate (FieldLayout.table (declarations u' tag ds)) (root u' tag v ds)
      source = some (x,positionOf bf) := by
  obtain ⟨_,_,same,src⟩ := FieldLayout.exact a.lower.property
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (measured.symm.trans same))
  exact src

/-- A source coordinate fixes the location in the lowered tree. -/
theorem atPosition (a : DeclaredPath base source path u' tag v ds) {x pos : Int}
    (measured : FieldLayout.locate (FieldLayout.table (declarations u' tag ds))
      (root u' tag v ds) source = some (x,pos)) :
    ∃ bf, coordinates a.lower.val.1 a.lower.val.2.2 = some (x,bf) ∧
      Slice a.lower.val.2.1.2.2.spec bf ∧ positionOf bf = pos := by
  obtain ⟨_,bf,slice,_,_,coord,_⟩ := a.lower.property.exact a.globals rfl
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (measured.symm.trans (a.located coord)))
  exact ⟨bf,coord,slice,rfl⟩

end DeclaredPath

namespace FieldAccess
variable {access : FieldAccess base source path u' tag v ds r}

theorem readable_field (a : FieldAccess base source path u' tag v ds r) :
    readable a.lower.val.2.1 = some r := by
  have ok := a.kind
  rw [readKind,FieldLayout.selected a.lower.property] at ok
  exact ok

/-- Initialize an actual local carrier after any initial memory. A read
or update can subsequently start in any equivalent matching state. -/
theorem initialized (a : FieldAccess base source path u' tag v ds r)
    (initial : mem) {x : Int} (init : rawRange r x) :
    ∃ e m off bf, InitializedAt base.toNat (root u' tag v ds) a.lower.val.1 a.lower.val.2.2
      r x a.globals e m initial.nextblock off bf ∧
      Mem.valid_access m (readChunk r) initial.nextblock (zOfInt off) .Writable := by
  let vars := [(tempId base.toNat,annotation (root u' tag v ds))]
  obtain ⟨e,m,alloc⟩ := allocate_frame a.globals empty_env initial vars
  obtain ⟨off,bf,after,_,_,ready,access⟩ :=
    initialize_writable_field a.lower.property a.small a.readable_field rfl alloc
      (List.nodup_cons.mpr ⟨List.not_mem_nil,.nil⟩) (n := 0) rfl init
  exact ⟨e,after,off,bf,ready,access⟩

def readPostAt (a : FieldAccess base source path u' tag v ds r)
    (dst : Nat) (x z : Int) (le : temp_env) (m : mem) : Post := fun tr le' m' =>
  tr = E0 ∧ m' = m ∧ a.observe x = some z ∧ scalarRange (resultOfRead r) z ∧
    le' = PTree.set (tempId dst) (scalarDatum (resultOfRead r) z) le ∧
    (PTree.get (tempId dst) le').bind (readBack (resultOfRead r)) = some z

theorem PreparedRead.resultAt (h : access.PreparedRead ctx raw value) (dst : Nat) (i : I)
    (le : temp_env) (m : mem) tr after final
    (post : fieldPost access.lower.val.1 access.lower.val.2.2 r (raw i)
      (tempId dst) le m tr after final) :
    access.readPostAt dst (raw i) (value i) le m tr after final := by
  obtain ⟨silent,same,off,bf,z,coord,read,range,written,back⟩ := post
  have src := h.read i
  rw [observe,access.located coord,Option.bind_some] at src
  cases Option.some.inj (src.symm.trans read)
  exact ⟨silent,same,h.read i,range,written,back⟩

def PreparedRead.assignAt (h : access.PreparedRead ctx raw value)
    (dst : Nat) (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  (certifyFieldReadIn ctx h.resources extras size raw access.lower.property (tempId dst)
    access.small access.readable_field).mapPost
      (fun i => access.readPostAt dst (raw i) (value i)) (h.resultAt dst)


abbrev readPost (a : FieldAccess base source path u' tag v ds r) := a.readPostAt scope.length

theorem PreparedRead.result (h : access.PreparedRead ctx raw value) (i : I)
    (le : temp_env) (m : mem) tr after final
    (post : fieldPost access.lower.val.1 access.lower.val.2.2 r (raw i)
      (tempId scope.length) le m tr after final) :
    access.readPost (raw i) (value i) le m tr after final :=
  h.resultAt scope.length i le m tr after final post

def PreparedRead.assign (h : access.PreparedRead ctx raw value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store] :=
  h.assignAt scope.length size extras

theorem PreparedRead.covered (h : access.PreparedRead ctx raw value)
    (size : I → Nat) (extras : Rules ctx.rs) [SupportsPure extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨e,m,off,bf,ready,_⟩ := access.initialized initial (h.ranges i).1
  exact ⟨Main.noProviders,access.globals,e,PTree.empty _,m,_,off,bf,ready⟩


variable {k : IntKind} {w : Nat} {d : IntegerDecl} {env : I → IntegerBindings}
    {rhs : CheckedInteger (ScopedDraft scope) env d value}
variable {field : FieldAccess base source path u' tag v ds (.sliceRead k w)}

theorem bitsAt (a : FieldAccess base source path u' tag v ds (.sliceRead k w)) {x pos : Int}
    (measured : FieldLayout.locate (FieldLayout.table (declarations u' tag ds))
      (root u' tag v ds) source = some (x,pos)) :
    ∃ sz sg, intType k = .Tint sz sg noattr ∧
      coordinates a.lower.val.1 a.lower.val.2.2 = some (x,.Bits sz sg (zOfInt pos) (zOfInt w)) := by
  obtain ⟨bf,coord,slice,rfl⟩ := a.atPosition measured
  have desc := (read_layout a.readable_field slice).2
  cases bf with
  | Full => contradiction
  | Bits sz sg p n =>
    obtain ⟨ty,rfl⟩ := desc
    rw [positionOf,zOfInt_intOfZ]
    exact ⟨sz,sg,ty,coord⟩

/-- Record the store at the *source* byte offset, in addition to the
actual Clight assignment and the subsequent read in the new memory. -/
def writtenPost (a : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (x : Int) (b : block) (le : temp_env) (m : mem) : Post := fun tr le' after =>
  updatePost base.toNat (root u' tag v ds) a.lower.val.1 a.lower.val.2.2 k w x b le m tr le' after ∧
    ∃ off bit datum,
      FieldLayout.locate (FieldLayout.table (declarations u' tag ds))
        (root u' tag v ds) source = some (off,bit) ∧
      Mem.store (readChunk (.sliceRead k w)) m b (zOfInt off) datum = some after

theorem written (a : FieldAccess base source path u' tag v ds (.sliceRead k w))
    (x : Int) (b : block) (le : temp_env) (m : mem) tr le' after
    (post : updatePost base.toNat (root u' tag v ds) a.lower.val.1 a.lower.val.2.2
      k w x b le m tr le' after) : a.writtenPost x b le m tr le' after := by
  refine ⟨post,?_⟩
  obtain ⟨_,_,off,bf,coord,update,_⟩ := post
  obtain ⟨_,_,_,_,range,measured,_⟩ := a.lower.property.exact a.globals rfl
  obtain ⟨rfl,rfl⟩ := Prod.mk.inj (Option.some.inj (coord.symm.trans measured))
  obtain ⟨datum,store⟩ := update.store
  rw [range.unsigned a.small] at store
  exact ⟨_,_,datum,a.located coord,store⟩

def PreparedUpdate.assign (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (blocks : I → block) :=
  let arg := rhs.inScope
  let c := certifyBitUpdateIn ctx extras size raw field.lower.property arg h.resources
    field.small field.readable_field
  (c.atInputs (fun i => (i,blocks i))).mapPost
    (fun i => field.writtenPost (value i) (blocks i))
    (fun i => field.written (value i) (blocks i))

theorem PreparedUpdate.covered (h : field.PreparedUpdate ctx raw rhs)
    (size : I → Nat) (extras : Rules ctx.rs) [Supports storeHistory extras ctx.store]
    (initial : mem := Mem.empty) :
    (h.assign size extras (fun _ => initial.nextblock)).Covered := by
  refine ⟨h.domain,?_⟩
  intro i
  obtain ⟨e,m,off,bf,ready,valid⟩ := field.initialized initial (h.initialized i)
  exact ⟨Main.noProviders,field.globals,e,_,m,(env i).initialized scope,off,bf,ready,valid⟩

end FieldAccess
end LeanC.Native.Aggregate
