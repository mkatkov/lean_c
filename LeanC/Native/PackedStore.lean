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

open CompCert4Lean.Common.Memdata

/-- One observation of a byte in the actual CompCert memory. -/
def ByteAt (m : mem) (b : block) (off : Int) (x : Fin 256) : Prop :=
  Mem.loadbytes m b (zOfInt off) (zOfInt 1) =
    some [memval.Byte (WordCore.Word.ofFin (bits := 8) x)]

theorem ByteAt.unique {m b off} {x y : Fin 256} (a : ByteAt m b off x) (c : ByteAt m b off y) :
    x = y := by
  have eq := memval.Byte.inj (List.cons.inj (Option.some.inj (a.symm.trans c))).1
  have bits := congrArg WordCore.Word.val eq
  rw [WordCore.Word.ofFin,WordCore.Word.ofFin,WordCore.val_repr_of_nat,WordCore.val_repr_of_nat,
    Nat.mod_eq_of_lt x.isLt,Nat.mod_eq_of_lt y.isLt] at bits
  exact Fin.ext bits

private theorem headByte (x : Int) :
    Byte.repr (zOfInt x) = WordCore.Word.ofFin (bits := 8) (byteAt x 0) := by
  apply WordCore.ext_of_val_eq
  change (WordCore.repr 8 (zOfInt x)).val = (WordCore.Word.ofFin (bits := 8) (byteAt x 0)).val
  rw [WordCore.Word.ofFin,WordCore.val_repr_of_nat,Nat.mod_eq_of_lt (byteAt x 0).isLt]
  exact WordCore.val_repr_of_int 8 x

/-- An integer byte string in x86-64 order is equivalent to observing
each of its bytes. Neither direction assumes an integer load. -/
theorem byte_reads (m : mem) (b : block) (off : Int) (n : Nat) (x : Int) :
    Mem.loadbytes m b (zOfInt off) (zOfInt n) =
        some (inj_bytes (encode_int n (zOfInt x))) ↔
      ∀ t : Nat, t < n → ByteAt m b (off + t) (byteAt x t) := by
  induction n generalizing off x with
  | zero =>
    exact ⟨fun _ _ h => (Nat.not_lt_zero _ h).elim,
      fun _ => Mem.loadbytes_empty _ _ _ _ (Int.le_refl _)⟩
  | succ n ih =>
    have len : zOfInt (↑(n+1 : Nat)) = ZArith.BinInt.Z.add (zOfInt 1) (zOfInt n) := by
      apply intOfZ_injective
      rw [Layout.plus,intOfZ_zOfInt,intOfZ_zOfInt,intOfZ_zOfInt]
      omega
    have addr : ZArith.BinInt.Z.add (zOfInt off) (zOfInt 1) = zOfInt (off+1) := by
      apply intOfZ_injective
      rw [Layout.plus,intOfZ_zOfInt,intOfZ_zOfInt,intOfZ_zOfInt]
    have step : inj_bytes (encode_int (n+1) (zOfInt x)) =
        memval.Byte (WordCore.Word.ofFin (bits := 8) (byteAt x 0)) ::
          inj_bytes (encode_int n (zOfInt (x / 256))) := by
      have div : ZArith.BinInt.Z.div (zOfInt x) (zOfInt 256) = zOfInt (x / 256) := by
        unfold ZArith.BinInt.Z.div
        rw [intOfZ_zOfInt,intOfZ_zOfInt]
        rfl
      rw [← headByte,← div]
      rfl
    have nonneg : ZArith.BinInt.Z.le (zOfInt 0) (zOfInt n) := by
      change 0 ≤ intOfZ (zOfInt n)
      rw [intOfZ_zOfInt]
      omega
    rw [len,step]
    constructor
    · intro read
      obtain ⟨l,r,left,right,cat⟩ := Mem.loadbytes_split _ _ _ _ _ _ read (by change (0 : Int) ≤ 1; decide) nonneg
      have one : l.length = 1 := Mem.loadbytes_length _ _ _ _ _ left
      obtain ⟨z,rfl⟩ := List.length_eq_one_iff.mp one
      rw [List.singleton_append] at cat
      obtain ⟨rfl,rfl⟩ := List.cons.inj cat
      change Mem.loadbytes m b (ZArith.BinInt.Z.add (zOfInt off) (zOfInt 1)) _ = _ at right
      rw [addr] at right
      rintro (_|i) hi
      · simpa only [Int.natCast_zero,Int.add_zero,ByteAt] using left
      · rw [byteAt, Int.natCast_succ,show off + (↑i + 1) = off + 1 + ↑i by omega]
        exact (ih _ _).mp right _ (Nat.lt_of_succ_lt_succ hi)
    · intro each
      have first := each 0 (Nat.zero_lt_succ _)
      rw [Int.natCast_zero,Int.add_zero] at first
      refine Mem.loadbytes_concat _ _ _ _ _ [_] _ first ?_ (by change (0 : Int) ≤ 1; decide) nonneg
      change Mem.loadbytes m b (ZArith.BinInt.Z.add (zOfInt off) (zOfInt 1)) _ = _
      rw [addr]
      apply (ih _ _).mpr
      intro t ht
      have next := each (t+1) (Nat.succ_lt_succ ht)
      rw [byteAt,Int.natCast_succ,show off + (↑t + 1) = off + 1 + ↑t by omega] at next
      exact next

/-- The carrier uses an unsigned integer chunk, independently of
the sign of the bit-field selected within it. -/
theorem carrier_bytes (m : mem) (b : block) (off : Int)
    (size : width k ≤ 32) (ok : rawRange (.sliceRead k w) raw) :
    Mem.loadbytes m b (zOfInt off) (size_chunk (readChunk (.sliceRead k w))) =
        some (encode_val (readChunk (.sliceRead k w)) (carrier (.sliceRead k w) raw)) ↔
      ∀ t : Nat, (t : Int) < scalarObjectBytes (.scalarInt k) →
        ByteAt m b (off + t) (byteAt raw t) := by
  have lim : span k ≤ 4294967296 := by cases k <;> first | decide | contradiction
  have repr : Int.unsigned (word raw) = zOfInt raw := by
    apply Int.unsigned_repr_proof_api
    change 0 ≤ intOfZ (zOfInt raw) ∧ intOfZ (zOfInt raw) ≤ 4294967295
    rw [intOfZ_zOfInt]
    exact ⟨ok.1,by have := ok.2; omega⟩
  let n := (scalarObjectBytes (.scalarInt k)).toNat
  have eq : encode_val (readChunk (.sliceRead k w)) (carrier (.sliceRead k w) raw) =
      inj_bytes (encode_int n (Int.unsigned (word raw))) := by
    cases k <;> first | rfl | contradiction
  have len : size_chunk (readChunk (.sliceRead k w)) = zOfInt n := by cases k <;> rfl
  rw [eq,len,repr,byte_reads]
  simp only [n,Int.lt_toNat]

theorem store_bytes {m after b off}
    (size : width k ≤ 32) (ok : rawRange (.sliceRead k w) raw)
    (put : Mem.store (readChunk (.sliceRead k w)) m b (zOfInt off)
      (carrier (.sliceRead k w) raw) = some after) :
    ∀ t : Nat, (t : Int) < scalarObjectBytes (.scalarInt k) →
      ByteAt after b (off + t) (byteAt raw t) :=
  (carrier_bytes _ _ _ size ok).mp (Mem.loadbytes_store_same _ _ _ _ _ _ put)

/-- Identical bytes and alignment imply the same typed load as the
round trip of a carrier store. The comparison store is only a proof
witness. The load is in the original memory. -/
theorem load_bytes {m b off bf}
    (size : width k ≤ 32) (ok : rawRange (.sliceRead k w) raw)
    (desc : Describes (.sliceRead k w) bf)
    (access : Mem.valid_access m (readChunk (.sliceRead k w)) b (zOfInt off) .Writable)
    (bytes : ∀ t : Nat, (t : Int) < scalarObjectBytes (.scalarInt k) →
      ByteAt m b (off + t) (byteAt raw t)) :
    Mem.load (readChunk (.sliceRead k w)) m b (zOfInt off) =
      some (carrier (.sliceRead k w) raw) := by
  have got := (carrier_bytes _ _ _ size ok).mpr bytes
  obtain ⟨after,put⟩ := Mem.valid_access_store _ _ _ _ (carrier (.sliceRead k w) raw) access
  have also := Mem.loadbytes_store_same _ _ _ _ _ _ put
  refine (Mem.loadbytes_load _ _ _ _ _ got access.2).trans
    ((Mem.loadbytes_load _ _ _ _ _ also access.2).symm.trans ?_)
  rw [Mem.load_store_same _ _ _ _ _ _ put,carrier_roundtrip desc ok]

end Packed
end LeanC.Native.Aggregate
