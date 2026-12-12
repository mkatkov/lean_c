import LeanC.Native.HeapMemory

namespace LeanC.Native.Heap
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (memory_chunk Mptr)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers

variable {m after : mem} {src dst : block} {old new : Nat}

theorem Region.load_prefix (region : Region m src old) {k : Nat} (le : k ≤ old) :
    ∃ data, Mem.loadbytes m src .Z0 (zOfInt k) = some data ∧ data.length = k := by
  have access : Mem.range_perm m src .Z0 (ZArith.BinInt.Z.add .Z0 (zOfInt k)) .Cur .Readable := by
    intro byte h
    apply (region.permission _ _ _).mpr
    change 0 ≤ intOfZ byte ∧ intOfZ byte < intOfZ (zOfInt (0 + intOfZ (zOfInt k))) at h
    rw [intOfZ_zOfInt, intOfZ_zOfInt] at h
    omega
  have ok : ∃ data, Mem.loadbytes m src .Z0 (zOfInt k) = some data := by
    unfold Mem.loadbytes
    cases Mem.range_perm_dec m src .Z0 (ZArith.BinInt.Z.add .Z0 (zOfInt k)) .Cur .Readable with
    | left => exact ⟨_, rfl⟩
    | right no => exact False.elim (no access)
  obtain ⟨data, read⟩ := ok
  refine ⟨data, read, ?_⟩
  have len := Mem.loadbytes_length _ _ _ _ _ read
  change data.length = (intOfZ (zOfInt k)).toNat at len
  rw [intOfZ_zOfInt, Int.toNat_natCast] at len
  exact len

theorem Region.write_prefix (region : Region m dst new) (data : List memval) (le : data.length ≤ new) :
    ∃ after, Mem.storebytes m dst .Z0 data = some after ∧ Region after dst new ∧
      Mem.unchanged_on (Other dst) m after := by
  have access : Mem.range_perm m dst .Z0 (ZArith.BinInt.Z.add .Z0 (zOfInt data.length)) .Cur .Writable := by
    intro byte h
    apply (region.permission _ _ _).mpr
    change 0 ≤ intOfZ byte ∧ intOfZ byte < intOfZ (zOfInt (0 + intOfZ (zOfInt data.length))) at h
    rw [intOfZ_zOfInt, intOfZ_zOfInt] at h
    omega
  obtain ⟨next, written⟩ := Mem.range_perm_storebytes m dst .Z0 data access
  refine ⟨next, written, ⟨region.fits, Mem.storebytes_valid_block_1 _ _ _ _ _ written _ region.valid,
    ?_, ?_⟩, Mem.storebytes_unchanged_on _ _ _ _ _ _ written (fun _ _ ne => ne rfl)⟩
  · intro byte k p
    exact Iff.trans ⟨Mem.perm_storebytes_2 _ _ _ _ _ written _ _ _ _,
      Mem.perm_storebytes_1 _ _ _ _ _ written _ _ _ _⟩ (region.permission _ _ _)
  · rw [Mem.load_storebytes_other _ _ _ _ _ written Mptr dst header (.inr (.inl (Int.le_refl 0)))]
    exact region.size

/-- Use alignment 1 for the common prefix so this works across changes
of element declaration, including a prefix ending inside an element. -/
theorem copy_prefix (ge : Senv.t) (source : Region m src old) (dest : Region m dst new)
    (ne : src ≠ dst) :
    let len := zOfInt (Nat.min old new)
    ∃ after, extcall_memcpy_sem len (zOfInt 1) ge
        [.Vptr dst Ptrofs.zero, .Vptr src Ptrofs.zero] m E0 .Vundef after ∧
      Region after dst new ∧ Mem.unchanged_on (Other dst) m after ∧
      ∃ bytes, Mem.loadbytes m src .Z0 len = some bytes ∧
        Mem.loadbytes after dst .Z0 len = some bytes := by
  intro len
  obtain ⟨data, read, count⟩ := source.load_prefix (Nat.min_le_left old new)
  obtain ⟨next, written, kept, same⟩ := dest.write_prefix data (by rw [count]; exact Nat.min_le_right _ _)
  refine ⟨next, ?_, kept, same, data, read, ?_⟩
  · refine .extcall_memcpy_sem_intro _ _ _ _ _ data _ (.inl rfl) ?_ ?_
      (fun _ => ⟨.Z0,rfl⟩) (fun _ => ⟨.Z0,rfl⟩) (.inl ne) read written
    · change 0 ≤ intOfZ (zOfInt (Nat.min old new))
      rw [intOfZ_zOfInt]; omega
    · refine ⟨len, ?_⟩
      change len = zOfInt (1 * intOfZ len)
      rw [Int.one_mul, zOfInt_intOfZ]
  · have read' := Mem.loadbytes_storebytes_same _ _ _ _ _ written
    rw [count] at read'
    exact read'

end LeanC.Native.Heap
