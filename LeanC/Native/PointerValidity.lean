import LeanC.Native.PointerOffset

namespace LeanC.Native.Heap
open LeanC.Native.Aggregate LeanC.Native.Resource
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
open LeanC.Clight.FloatModel
open CompCert4Lean.Common.AST (memory_chunk)
open CompCert4Lean.Common.Memdata (size_chunk align_chunk)
open CompCert4Lean.Common.Memtype (permission)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

variable {h : CHeap scalarTarget} {d : ScalarDecl} {n n' : Int}
    {ids : Blocks} {m : mem} {i j : Nat}

theorem Realizes.valid_address (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (inside : i ≤ n.toNat) :
    Mem.valid_pointer m (ids ref.id) (Ptrofs.unsigned (sizeWord (offset d i))) = true ↔
      i < n.toNat := by
  erw [Mem.valid_pointer_nonempty_perm, (world.live _ _ ref.live).permission, world.unsigned ref inside,
    intOfZ_zOfInt]
  change -8 ≤ (offset d i : Int) ∧ (offset d i : Int) < (offset d n.toNat : Int) ↔ _
  constructor
  · rintro ⟨_, lt⟩
    exact Nat.lt_of_not_ge fun ge => (Nat.not_lt_of_ge (Nat.mul_le_mul_right (stride d) ge))
      (Int.ofNat_lt.mp lt)
  · intro lt
    exact ⟨by omega, Int.ofNat_lt.mpr (Nat.mul_lt_mul_of_pos_right lt (stride_pos d))⟩

theorem Realizes.weak_valid (world : Realizes h ids m) (ref : CDynamicMemoryBlock h ⟨d,n⟩)
    (inside : i ≤ n.toNat) :
    Mem.weak_valid_pointer m (ids ref.id) (Ptrofs.unsigned (sizeWord (offset d i))) = true := by
  rcases Nat.lt_or_eq_of_le inside with lt|rfl
  · exact Mem.valid_pointer_implies _ _ _ ((world.valid_address ref inside).mpr lt)
  apply (Mem.weak_valid_pointer_spec _ _ _).mpr
  right
  erw [Mem.valid_pointer_nonempty_perm, (world.live _ _ ref.live).permission, world.unsigned ref inside]
  change -8 ≤ intOfZ (ZArith.BinInt.Z.sub (zOfInt (offset d n.toNat)) (zOfInt 1)) ∧
    intOfZ (ZArith.BinInt.Z.sub (zOfInt (offset d n.toNat)) (zOfInt 1)) < (offset d n.toNat : Int)
  rw [Layout.minus, intOfZ_zOfInt, intOfZ_zOfInt]
  omega

/-- Positions in the same live scalar declaration alias exactly at equal
generation and index. No conversion to a target word can identify two
different positions, even when one is the end of an array. -/
theorem Realizes.alias_iff (world : Realizes h ids m)
    (left : CDynamicMemoryBlock h ⟨d,n⟩) (right : CDynamicMemoryBlock h ⟨d,n'⟩)
    (li : i ≤ n.toNat) (rj : j ≤ n'.toNat) :
    ptrValue d (ids left.id) i = ptrValue d (ids right.id) j ↔
      left.id = right.id ∧ i = j := by
  constructor
  · intro eq
    obtain ⟨same, addr⟩ := val.Vptr.inj eq
    have off := congrArg (fun p => intOfZ (Ptrofs.unsigned p)) addr
    rw [world.unsigned left li, world.unsigned right rj, intOfZ_zOfInt, intOfZ_zOfInt] at off
    exact ⟨world.distinct _ _ left.id_lt_next right.id_lt_next same,
      Nat.eq_of_mul_eq_mul_right (stride_pos d) (Int.ofNat_inj.mp off)⟩
  · rintro ⟨eq,rfl⟩; rw [eq]

theorem Realizes.one_past_unwritable (world : Realizes h ids m)
    (ref : CDynamicMemoryBlock h ⟨d,n⟩) (chunk : memory_chunk) (v : val) (after : mem) :
    Mem.storev chunk m (ptrValue d (ids ref.id) n.toNat) v ≠ some after := by
  intro stored
  rw [ptrValue, Mem.storev, world.unsigned ref (Nat.le_refl _)] at stored
  have access := Mem.store_valid_access_3 _ _ _ _ _ _ stored
  let stop := zOfInt (offset d n.toNat)
  have positive : 0 < intOfZ (size_chunk chunk) := CompCert4Lean.Common.Memdata.size_chunk_pos _
  have byte := access.1 stop (by
    change intOfZ stop ≤ intOfZ stop ∧ intOfZ stop < intOfZ (ZArith.BinInt.Z.add stop (size_chunk chunk))
    rw [Layout.plus]
    omega)
  have out := (((world.live _ _ ref.live).permission _ _ _).mp byte).2
  unfold stop at out
  rw [intOfZ_zOfInt] at out
  exact Int.lt_irrefl _ out

end LeanC.Native.Heap
