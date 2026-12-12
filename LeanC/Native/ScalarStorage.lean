import LeanC.ScalarStore
import LeanC.Native.FieldReadLayout
import LeanC.Native.ScalarExpr

namespace LeanC.Native.Resource
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native.Aggregate LeanC.Clight.FloatModel
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {d : ScalarDecl}

/-- The observation stored by LeanC determines the entire Clight value.
For floats the exact payload follows from encoding the decoded bits. -/
theorem scalar_stored {v} {x : d.Value} (h : ScalarResult d (d.observe x) v) :
    v = scalarDatum d.kind (d.stored x) := by
  cases d with
  | integer k =>
    have range : InRange k.kind x := h.1
    rw [ScalarDecl.stored,convert_preserves range]
    exact h.2.1
  | floating f =>
    obtain ⟨bits,rep,eq⟩ := h
    have range : InRange (floatBitsKind f) bits.toNat := by
      cases f <;> exact ⟨Int.natCast_nonneg _,Int.ofNat_lt.mpr bits.isLt⟩
    rw [ScalarDecl.stored,rep.decoded,encode_decode,convert_preserves range,ScalarDecl.kind,
      scalarDatum,BitVec.ofInt_natCast,BitVec.ofNat_toNat,BitVec.setWidth_eq]
    exact observe_float.mp eq

theorem scalar_result {v} {obs}
    (h : ScalarResult d obs v) :
    ∃ x, scalarRange d.kind x ∧ v = scalarDatum d.kind x := by
  cases d <;> cases obs
  · exact ⟨_,ScalarDecl.stored_range _ _,scalar_stored (x := _) h⟩
  · contradiction
  · contradiction
  · exact ⟨_,ScalarDecl.stored_range _ _,scalar_stored (x := _) h⟩

theorem scalar_cast (d : ScalarDecl) {x : Int} (h : scalarRange d.kind x) (m) :
    CompCert4Lean.Cfrontend.Cop.sem_cast (scalarDatum d.kind x) (scalarExprType d)
      (qualifiedScalar d.kind false) m = some (scalarDatum d.kind x) := by
  rw [scalar_unqualified]
  cases d with
  | floating f => cases f <;> rfl
  | integer i =>
    have cast := int_cast i.kind i.kind (x := x) h m
    rw [convert_preserves (show InRange i.kind x from h)] at cast
    exact cast

end LeanC.Native.Resource
