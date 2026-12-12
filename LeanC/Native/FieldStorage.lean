import LeanC.Native.NestedFields

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.ObjectModel LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Common.AST (ident)
open CompCert4Lean.Lib.Maps
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Lib.Integers
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {ce : composite_env} {parent ty : Ctypes.type} {off : Int}

/-- Require the entire root layout to fit in the target's size_t. -/
def FitsPointer (ce : composite_env) (ty : Ctypes.type) : Prop :=
  intOfZ (sizeof ce ty) ≤ intOfZ Ptrofs.max_unsigned

theorem Within.unsigned (range : Within ce parent ty off) (small : FitsPointer ce parent) :
    Ptrofs.unsigned (Ptrofs.repr (zOfInt off)) = zOfInt off := by
  have sz : 0 ≤ intOfZ (sizeof ce ty) := sizeof_pos ce ty
  have := range.extent
  unfold FitsPointer at small
  apply Ptrofs.unsigned_repr_proof
  change 0 ≤ intOfZ (zOfInt off) ∧ intOfZ (zOfInt off) ≤ intOfZ Ptrofs.max_unsigned
  rw [intOfZ_zOfInt]
  exact ⟨range.nonneg, by omega⟩

def InField (ce : composite_env) (ty : Ctypes.type) (off : Int) (byte : Z) : Prop :=
  off ≤ intOfZ byte ∧ intOfZ byte < off + intOfZ (sizeof ce ty)

theorem Within.inside (range : Within ce parent ty off)
    {byte : Z} (h : InField ce ty off byte) :
    0 ≤ intOfZ byte ∧ intOfZ byte < intOfZ (sizeof ce parent) :=
  ⟨Int.le_trans range.nonneg h.1, Int.lt_of_lt_of_le h.2 range.extent⟩

/-- Clight locates this field at the proved byte offset, with permissions
for every byte of the selected subobject. This does not imply initialization. -/
structure LiveField (ge : genv) (e : env) (m : mem) (b : block)
    (first s : Selection) (code : expr) (off : Int) (bf : bitfield) : Prop where
  slice : Slice s.2.2.spec bf
  fits : SliceFits bf
  range : Within ge.genv_cenv (annotation first) (annotation s) off
  measured : coordinates ge.genv_cenv code = some (off,bf)
  unsigned : Ptrofs.unsigned (Ptrofs.repr (zOfInt off)) = zOfInt off
  valid : Mem.valid_block m b
  permission : ∀ byte k p, InField ge.genv_cenv (annotation s) off byte → Mem.perm m b byte k p
  location : ∀ le m', ExactLocation ge e le m' code b (Ptrofs.repr (zOfInt off)) bf
  revoked : ∀ {before after}, Mem.free_list before (blocks_of_env ge e) = some after →
    ∀ byte k p, InField ge.genv_cenv (annotation s) off byte → ¬Mem.perm after b byte k p

variable {Γ : Type u} [CContext Γ] {S α : Type} [IsCType S] [IsCType α]
    {base : CVarRef Γ S} {source : CExpr Γ α} {path : List Nat} {fs : List Type}
    {u' v : Bool} {tag : Nat} {ds : MemberEncodings fs} {out : Selection × expr}
    {ge : genv} {initial m : mem} {vars : List (ident × Ctypes.type)} {e : env} {n : Nat}

/-- The slot is a position in the surrounding frame, independent of the
source identifier. Offsets, alignment and permissions follow from the
declarations and allocation, with no assumption of successful field lookup. -/
theorem PathCorrect.live (cert : PathCorrect base source path u' tag v ds ce out)
    (envEq : ge.genv_cenv = ce) (small : FitsPointer ce (annotation (root u' tag v ds)))
    (run : alloc_variables ge empty_env initial vars e m) (unique : (vars.map Prod.fst).Nodup)
    (slot : vars[n]? = some (tempId base.toNat, annotation (root u' tag v ds))) :
    let b := frameBlock initial.nextblock n
    ¬Mem.valid_block initial b ∧
    (∃ after, Mem.free_list m (blocks_of_env ge e) = some after) ∧
    ∃ off bf, LiveField ge e m b (root u' tag v ds) out.1 out.2 off bf := by
  obtain ⟨found, valid, extent⟩ := allocated_local run unique slot
  obtain ⟨off, bf, slice, fits, range, measured, location⟩ := cert.exact ge envEq
  rw [← envEq] at small
  exact ⟨frame_fresh _ _, allocated_frame_releases run unique, off, bf, slice, fits, range, measured,
    range.unsigned small, valid, fun byte k p h => (extent byte k p).mpr (range.inside h),
    location found, fun released byte k p h => local_released ge found released byte k p (range.inside h)⟩

end LeanC.Native.Aggregate
