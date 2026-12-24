import LeanC.Native.PointerValidity

namespace LeanC.Native.Heap
open LeanC.Clight LeanC.Clight.IntegerModel
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

open CompCert4Lean.Lib.Integers CompCert4Lean.Cfrontend

variable {h : CHeap scalarTarget} {dn sn : Int} {start off : Nat} {d : ScalarDecl}
    {dst : CDynamicMemoryBlock h ⟨d,dn⟩} {src : CDynamicMemoryBlock h ⟨d,sn⟩}
    {ids : Blocks} {ge : genv} {e : env} {le : temp_env} {m : mem}

/-- Equality only compares dereferenceable addresses, including in the
different-block case. No loads or pointer ordering are needed. -/
theorem equal_address {a b : expr} (world : Realizes h ids m)
    (left : start < dn.toNat) (right : off < sn.toNat)
    (ta : typeof a = ptrType d) (tb : typeof b = ptrType d)
    (av : ExactValue ge e le m a (ptrValue d (ids dst.id) start))
    (bv : ExactValue ge e le m b (ptrValue d (ids src.id) off)) :
    ExactValue ge e le m (.Ebinop .Oeq a b (intType .s32))
      (intValue .s32 (truthInt (decide ((dst.id,start) = (src.id,off))))) := by
  have va := (world.valid_address dst (Nat.le_of_lt left)).mpr left
  have vb := (world.valid_address src (Nat.le_of_lt right)).mpr right
  apply binary_exact _ av bv
  rw [ta,tb]
  change (Val.cmplu_bool (Mem.valid_pointer m) .Ceq
    (.Vptr (ids dst.id) (sizeWord (offset d start)))
    (.Vptr (ids src.id) (sizeWord (offset d off)))).map Val.of_bool = _
  simp only [Val.cmplu_bool]
  rw [va,vb]
  cases eq_block (ids dst.id) (ids src.id) with
  | left same =>
    have gen := world.distinct _ _ dst.id_lt_next src.id_lt_next same
    change some (Val.of_bool (Ptrofs.eq _ _)) = _
    rw [gen]
    by_cases eq : start = off
    · subst off
      simp only [decide_true,Ptrofs.eq,WordCore.eq]
      rfl
    · have ne : Ptrofs.unsigned (sizeWord (offset d start)) ≠
          Ptrofs.unsigned (sizeWord (offset d off)) := by
        rw [world.unsigned dst (Nat.le_of_lt left),world.unsigned src (Nat.le_of_lt right)]
        intro h
        have val := congrArg intOfZ h
        rw [intOfZ_zOfInt,intOfZ_zOfInt] at val
        exact eq (Nat.eq_of_mul_eq_mul_right (stride_pos d) (Int.ofNat_inj.mp val))
      simp only [Prod.mk.injEq,true_and,eq,decide_false,Ptrofs.eq,WordCore.eq]
      change (sizeWord (offset d start)).intval ≠ (sizeWord (offset d off)).intval at ne
      rw [decide_eq_false ne]
      rfl
  | right diff =>
    have ne : dst.id ≠ src.id := fun eq => diff (congrArg ids eq)
    simp only [Prod.mk.injEq,ne,false_and,decide_false]
    rfl

end LeanC.Native.Heap
