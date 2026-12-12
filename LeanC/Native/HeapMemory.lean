import CompCert4Lean.Common.Events

namespace LeanC.Native.Heap
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (memory_chunk Mptr)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers

/-- CompCert stores the allocation size immediately before the payload.
The header is accessible to the allocator and outside the source array. -/
def header := zOfInt (-8)
def sizeWord (n : Nat) := Ptrofs.repr (zOfInt n)

theorem size_exact {n : Nat} (fits : n ≤ 18446744073709551615) :
    Ptrofs.unsigned (sizeWord n) = zOfInt n := by
  apply Int64.unsigned_repr_proof
  change 0 ≤ intOfZ (zOfInt n) ∧ intOfZ (zOfInt n) ≤ 18446744073709551615
  rw [intOfZ_zOfInt]
  omega

structure Region (m : mem) (b : block) (n : Nat) : Prop where
  fits : n ≤ 18446744073709551615
  valid : Mem.valid_block m b
  permission : ∀ off k p, Mem.perm m b off k p ↔ -8 ≤ intOfZ off ∧ intOfZ off < (n : Int)
  size : Mem.load Mptr m b header = some (Vptrofs (sizeWord n))

def Dead (m : mem) (b : block) := ∀ off k p, ¬ Mem.perm m b off k p
def Other (b : block) (x : block) (_ : Z) := x ≠ b

variable {b loc : block} {n : Nat} {m after : mem}

theorem Region.other (h : Region m b n) (same : Mem.unchanged_on (Other loc) m after)
    (ne : b ≠ loc) : Region after b n where
  fits := h.fits
  valid := Mem.valid_block_unchanged_on _ _ _ _ same h.valid
  permission off k p := (same.unchanged_on_perm b off k p ne h.valid).symm.trans (h.permission off k p)
  size := Mem.load_unchanged_on _ _ _ _ _ _ _ same (fun _ _ => ne) h.size

theorem header_store {middle : mem}
    (alloc : Mem.alloc m header (zOfInt n) = (middle, b)) :
    ∃ next, Mem.store Mptr middle b header (Vptrofs (sizeWord n)) = some next := by
  have writable : Mem.valid_access middle Mptr b header .Writable := by
    constructor
    · intro off h
      change -8 ≤ intOfZ off ∧ intOfZ off < 0 at h
      apply Mem.perm_implies _ _ _ _ _ _ (Mem.perm_alloc_2 _ _ _ _ _ alloc off _ ?_) (.perm_F_any _)
      change -8 ≤ intOfZ off ∧ intOfZ off < intOfZ (zOfInt n)
      rw [intOfZ_zOfInt]; omega
    · exact ⟨zOfInt (-1), rfl⟩
  obtain ⟨next, h⟩ := Mem.valid_access_store _ _ _ _ (Vptrofs (sizeWord n)) writable
  exact ⟨next,h⟩

/-- A granted, representable request can always take CompCert's malloc
transition. Payload reads in the new block yield only Vundef until written. -/
theorem malloc (ge : Senv.t) (m : mem) (n : Nat) (fits : n ≤ 18446744073709551615) :
    ∃ after, extcall_malloc_sem ge [Vptrofs (sizeWord n)] m E0 (.Vptr m.nextblock Ptrofs.zero) after ∧
      Region after m.nextblock n ∧ Mem.unchanged_on (Other m.nextblock) m after ∧
      ∀ chunk off v, 0 ≤ intOfZ off → Mem.load chunk after m.nextblock off = some v → v = .Vundef := by
  generalize alloc : Mem.alloc m header (zOfInt n) = pair
  obtain ⟨middle, b⟩ := pair
  have eq := Mem.alloc_result _ _ _ _ _ alloc
  subst b
  obtain ⟨after, stored⟩ := header_store alloc
  refine ⟨after, .extcall_malloc_sem_intro _ _ middle _ _ ?_ stored, ⟨fits, ?_, ?_, ?_⟩, ?_, ?_⟩
  · rw [size_exact fits]; exact alloc
  · exact Mem.store_valid_block_1 _ _ _ _ _ _ stored _ (Mem.valid_new_block _ _ _ _ _ alloc)
  · intro off k p
    have bounds : intOfZ (zOfInt n) = (n : Int) := intOfZ_zOfInt _
    rw [← bounds]
    exact ⟨fun perm => Mem.perm_alloc_3 _ _ _ _ _ alloc _ _ _
      (Mem.perm_store_2 _ _ _ _ _ _ stored _ _ _ _ perm),
      fun h => Mem.perm_store_1 _ _ _ _ _ _ stored _ _ _ _
        (Mem.perm_implies _ _ _ _ _ _ (Mem.perm_alloc_2 _ _ _ _ _ alloc _ _ h) (.perm_F_any _))⟩
  · rw [Mem.load_store_same _ _ _ _ _ _ stored]; rfl
  · exact Mem.unchanged_on_trans _ _ _ _ (Mem.alloc_unchanged_on _ _ _ _ _ _ alloc)
      (Mem.store_unchanged_on _ _ _ _ _ _ _ stored (fun _ _ ne => ne rfl))
  · intro chunk off v pos read
    rw [Mem.load_store_other _ _ _ _ _ _ stored _ _ _ (.inr (.inr pos))] at read
    exact Mem.load_alloc_same _ _ _ _ _ alloc _ _ _ read

theorem Region.release (h : Region m b n) (ge : Senv.t) :
    ∃ after, extcall_free_sem ge [.Vptr b Ptrofs.zero] m E0 .Vundef after ∧
      Dead after b ∧ Mem.unchanged_on (Other b) m after := by
  have perm : Mem.range_perm m b header (zOfInt n) .Cur .Freeable := by
    intro off inside
    apply (h.permission _ _ _).mpr
    rw [← intOfZ_zOfInt (n : Int)]; exact inside
  obtain ⟨after, freed⟩ := Mem.range_perm_free _ _ _ _ perm
  refine ⟨after, .extcall_free_sem_ptr _ _ (sizeWord n) _ _ h.size ?_, ?_,
    Mem.free_unchanged_on _ _ _ _ _ _ freed (fun _ _ ne => ne rfl)⟩
  · rw [size_exact h.fits]
    change Mem.free m b header (zOfInt (0 + intOfZ (zOfInt n))) = some after
    rw [Int.zero_add, zOfInt_intOfZ]; exact freed
  · intro off k p access
    have old := (h.permission _ _ _).mp (Mem.perm_free_3 _ _ _ _ _ freed _ _ _ _ access)
    rw [← intOfZ_zOfInt (n : Int)] at old
    exact Mem.perm_free_2 _ _ _ _ _ freed off k p old access

end LeanC.Native.Heap
