import LeanC.PackedStore
import LeanC.Native.FieldConstruction
import LeanC.Native.OperationSequence

namespace LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ObjectModel LeanC.Native.Resource
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Packed
variable {k : IntKind} {w : Nat} {pos raw : Int}

private theorem wordBit (x : Int) {i : Z} (lo : 0 ≤ intOfZ i) :
    Int.testbit (word x) i = (x % 4294967296).toNat.testBit (intOfZ i).toNat := by
  rw [← word_bits]
  cases i with
  | Z0 => rfl
  | Zpos a =>
    simp only [Int.testbit,WordCore.testbit]
    apply congrArg (Nat.testBit (word x).val)
    clear lo
    induction a with
    | xH => rfl
    | xO _ ih => exact congrArg (fun n => 2 * n) ih
    | xI _ ih => exact congrArg (fun n => 2 * n + 1) ih
  | Zneg a =>
    have h : 0 < posToNat a := by clear lo; induction a <;> simp only [posToNat] <;> omega
    change 0 ≤ -(posToNat a : Int) at lo
    omega

private theorem rawBit (valid : (FieldRead.sliceRead k w).Admits pos raw)
    {i : Z} (lo : 0 ≤ intOfZ i) :
    Int.testbit (word raw) i = raw.toNat.testBit (intOfZ i).toNat := by
  obtain ⟨size,_,_,_,nonneg,bound⟩ := valid
  have lim : span k ≤ 4294967296 := by cases k <;> first | decide | contradiction
  rw [wordBit _ lo,Int.emod_eq_of_lt nonneg (by omega)]

private theorem convertedLow (valid : (FieldRead.sliceRead k w).Admits pos raw) (x : Int) :
    ((convertInt (bitResultKind k w) x % 4294967296).toNat % 2^w) = (x % shiftScale w).toNat := by
  obtain ⟨size,pos,start,stop,_⟩ := valid
  have eq : (shiftScale w).toNat = 2^w := by
    change (↑((2 : Nat)^((w : Int).toNat)) : Int).toNat = _
    simp only [Int.toNat_natCast]
  rw [← eq,← Int.toNat_emod (Int.emod_nonneg _ (by decide)) (Int.le_of_lt (scale_pos _)),
    convert_low (k := k) ⟨pos,by omega⟩ size]

/-- The actual target insertion produces the entire source carrier,
including the unchanged bits on either side of the selected field. -/
theorem inserted (valid : (FieldRead.sliceRead k w).Admits pos raw) (x : Int) :
    Int.bitfield_insert (zOfInt pos) (zOfInt w) (word raw)
      (word (convertInt (bitResultKind k w) x)) = word (replace pos w raw x) := by
  have new : (FieldRead.sliceRead k w).Admits pos (replace pos w raw x) :=
    ⟨valid.1,valid.2.1,valid.2.2.1,valid.2.2.2.1,range valid x⟩
  have start : 0 ≤ pos := valid.2.2.1
  have bound : Position (zOfInt pos) := by
    obtain ⟨size,width,_,stop,_⟩ := valid
    unfold Position
    rw [intOfZ_zOfInt]
    omega
  apply Int.same_bits_eq_proof
  intro i h
  change Position i at h
  have lo := h.1
  rw [inserted_bit _ _ bound (by rw [intOfZ_zOfInt]; omega) h,rawBit new lo,
    rawBit valid lo,bit]
  by_cases inside : Occupies (zOfInt pos) (zOfInt w) i
  · rw [ite_eq_left inside]
    unfold Occupies at inside
    rw [intOfZ_zOfInt,intOfZ_zOfInt] at inside
    rw [ite_eq_left (by omega),wordBit _ (by rw [Layout.minus,intOfZ_zOfInt]; omega),
      Layout.minus,intOfZ_zOfInt,← convertedLow valid x,Nat.testBit_mod_two_pow,
      decide_eq_true (by omega),Bool.true_and]
    rw [show (intOfZ i - pos).toNat = (intOfZ i).toNat - pos.toNat by omega]
  · rw [ite_eq_right inside]
    unfold Occupies at inside
    rw [intOfZ_zOfInt,intOfZ_zOfInt] at inside
    rw [ite_eq_right (by omega)]


/-- A successful packed write is exactly a full carrier store. The
original carrier is a precondition, and the complete new one is derived. -/
theorem Written.exactStore {a : expr} {b : block} {off : ptrofs} {bf : bitfield}
    {x : Int} {m after : mem}
    (written : Written a b off bf k w x m after)
    (valid : (FieldRead.sliceRead k w).Admits (positionOf bf) raw)
    (load : Mem.load (readChunk (.sliceRead k w)) m b (Ptrofs.unsigned off) =
      some (carrier (.sliceRead k w) raw)) :
    Mem.store (readChunk (.sliceRead k w)) m b (Ptrofs.unsigned off)
      (carrier (.sliceRead k w) (replace (positionOf bf) w raw x)) = some after := by
  obtain ⟨_,sz,sg,p,rfl,ty,write⟩ := written
  rw [slice_word ty] at write
  generalize intValue _ (windowValue _ _ _) = v at write
  generalize typeof a = t at write
  rw [readChunk,ty] at load ⊢
  cases write with
  | store_bitfield_intro _ _ _ _ _ _ _ _ old _ _ _ _ _ _ prior stored =>
    change Mem.load (Cop.chunk_for_carrier sz) m b (Ptrofs.unsigned off) = some (.Vint old) at prior
    cases val.Vint.inj (Option.some.inj (prior.symm.trans load))
    have exactBits := inserted valid x
    rw [positionOf,zOfInt_intOfZ] at exactBits
    rw [positionOf]
    change Mem.store (Cop.chunk_for_carrier sz) m b (Ptrofs.unsigned off)
      (.Vint (word (replace (intOfZ p) w raw x))) = _
    rw [← exactBits]
    exact stored

end Packed
end LeanC.Native.Aggregate
