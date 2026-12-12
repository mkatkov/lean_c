import LeanC.Native.HeapScalar
import LeanC.Native.FieldInitialization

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
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)

/-- The original member must be a nonvolatile array and no enclosing
selection may have introduced volatility. -/
def PlainArray (s : Selection) (d : ScalarDecl) (n : Nat) :=
  s.1 = false ∧ s.2.2.spec = .arrayField d.kind n false

variable {s first : Selection} {d : ScalarDecl} {n : Nat} {bf : bitfield}
    {ge : genv} {e : env} {m : mem} {b : block} {a : expr} {off : Int}

def arrayType (d : ScalarDecl) (n : Nat) :=
  Ctypes.type.Tarray (scalarExprType d) (zOfInt n) noattr

theorem PlainArray.layout (ok : PlainArray s d n) (ce : composite_env) :
    annotation s = arrayType d n ∧ 0 < n ∧
    intOfZ (sizeof ce (annotation s)) = (Heap.offset d n : Int) ∧
    intOfZ (alignof ce (annotation s)) = (Heap.stride d : Int) := by
  have ty : annotation s = arrayType d n := by
    rw [annotation,ok.1,ok.2,selectedType,scalar_unqualified]
    rfl
  have valid := s.2.2.valid
  rw [ok.2] at valid
  rw [ty]
  refine ⟨rfl,valid,?_,(Heap.layout_exact ce d).2.1⟩
  rw [arrayType,sizeof,Layout.times,Layout.maximum,intOfZ_zOfInt,(Heap.layout_exact ce d).1]
  change (Heap.stride d : Int) * max 0 (n : Int) = _
  rw [Int.max_eq_right (Int.natCast_nonneg _),Heap.offset,Int.natCast_mul,Int.mul_comm]

theorem PlainArray.full (ok : PlainArray s d n) (slice : Slice s.2.2.spec bf) : bf = .Full := by
  rw [ok.2] at slice
  exact slice

theorem PlainArray.element (ok : PlainArray s d n) (ce : composite_env) (i : Fin n) :
    Within ce (annotation s) (scalarExprType d) (Heap.offset d i.val) := by
  obtain ⟨_,_,extent,align⟩ := ok.layout ce
  obtain ⟨width,boundary,_⟩ := Heap.layout_exact ce d
  refine ⟨Int.natCast_nonneg _,?_,?_,?_⟩
  · rw [extent,width,← Int.natCast_add]
    apply Int.ofNat_le.mpr
    have le := Nat.mul_le_mul_right (Heap.stride d) i.isLt
    rw [Nat.succ_mul] at le
    exact le
  · rw [boundary]
    exact Int.ofNat_dvd.mpr (Nat.dvd_mul_left _ _)
  · rw [align,boundary]
    exact Int.dvd_refl _

/-- The first byte one past the array is outside this subobject even
if the enclosing struct has another readable member there. -/
theorem PlainArray.outside (ok : PlainArray s d n) (ce : composite_env)
    (off : Int) {j : Nat} (past : n ≤ j) :
    ¬InField ce (annotation s) off (zOfInt (off + (Heap.offset d j : Int))) := by
  have le : Heap.offset d n ≤ Heap.offset d j := Nat.mul_le_mul_right _ past
  unfold InField
  rw [(ok.layout ce).2.2.1,intOfZ_zOfInt]
  omega

theorem PlainArray.inside (ok : PlainArray s d n) (ce : composite_env)
    (off : Int) (i : Fin n) {byte : Z}
    (inside : InField ce (scalarExprType d) (off + (Heap.offset d i.val : Int)) byte) :
    InField ce (annotation s) off byte := by
  have h := ok.element ce i
  have := h.extent
  have := h.nonneg
  unfold InField at *
  omega

def elementOffset (d : ScalarDecl) (off : Int) (i : Nat) := off + (Heap.offset d i : Int)

theorem LiveField.element_access (live : LiveField ge e m b first s a off bf)
    (ok : PlainArray s d n) (i : Fin n) (p : CompCert4Lean.Common.Memtype.permission) :
    Mem.valid_access m (scalarChunk d.kind) b (zOfInt (elementOffset d off i.val)) p := by
  have layout := Heap.layout_exact ge.genv_cenv d
  have element := ok.element ge.genv_cenv i
  constructor
  · intro byte h
    apply live.permission
    apply ok.inside _ _ i
    change intOfZ (zOfInt (elementOffset d off i.val)) ≤ intOfZ byte ∧ intOfZ byte <
      intOfZ (ZArith.BinInt.Z.add (zOfInt (elementOffset d off i.val)) (size_chunk (scalarChunk d.kind))) at h
    rw [Layout.plus,intOfZ_zOfInt,layout.2.2.1,← layout.1] at h
    exact h
  · apply Static.divisible
    rw [intOfZ_zOfInt]
    have aligned := (live.range.trans element).aligned
    rw [layout.2.1,← layout.2.2.1] at aligned
    exact Int.dvd_trans (Layout.divides (CompCert4Lean.Common.Memdata.align_size_chunk_divides _)) aligned

theorem LiveField.initialize_element (live : LiveField ge e m b first s a off bf)
    (ok : PlainArray s d n) (i : Fin n) {z : Int} (value : scalarRange d.kind z) :
    ∃ next, Mem.store (scalarChunk d.kind) m b (zOfInt (elementOffset d off i.val))
        (scalarDatum d.kind z) = some next ∧
      LiveField ge e next b first s a off bf ∧
      Mem.load (scalarChunk d.kind) next b (zOfInt (elementOffset d off i.val)) =
        some (scalarDatum d.kind z) := by
  obtain ⟨next,store⟩ := Mem.valid_access_store _ _ _ _ (scalarDatum d.kind z)
    (live.element_access ok i .Writable)
  refine ⟨next,store,live.after_store store,?_⟩
  rw [Mem.load_store_same _ _ _ _ _ _ store,scalar_roundtrip value]

theorem LiveField.element_revoked (live : LiveField ge e m b first s a off bf)
    (ok : PlainArray s d n) (i : Fin n) {before after : mem}
    (released : Mem.free_list before (blocks_of_env ge e) = some after) :
    ∀ byte k p, InField ge.genv_cenv (scalarExprType d) (elementOffset d off i.val) byte →
      ¬Mem.perm after b byte k p :=
  fun byte k p h => live.revoked released byte k p (ok.inside _ _ i h)

end LeanC.Native.Aggregate
