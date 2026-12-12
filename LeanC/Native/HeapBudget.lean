import LeanC.Native.HeapTransitions
import LeanC.Native.Resources

namespace LeanC.Native.Heap
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (memory_chunk Mptr)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers
open LeanC.Native.Resource

variable {n limit : Nat} {b : block} {m after : mem} {ge : Senv.t}
    {tr : trace} {args : List val} {v : val}

private def address (b : block) (i : Nat) : Address := (b, zOfInt ((i : Int) - 8))

private theorem distinct (b : block) {xs : List Nat} (h : xs.Nodup) :
    (xs.map (address b)).Nodup := by
  induction xs with
  | nil => exact .nil
  | cons i xs ih =>
    obtain ⟨ne,unique⟩ := List.nodup_cons.mp h
    refine List.nodup_cons.mpr ⟨?_, ih unique⟩
    intro he
    obtain ⟨j, present, eq⟩ := List.mem_map.mp he
    have delta := congrArg (fun a => intOfZ a.2) eq
    simp only [address, intOfZ_zOfInt] at delta
    exact ne (by rw [show i = j by omega]; exact present)

theorem malloc_other (run : extcall_malloc_sem ge args m tr (.Vptr b Ptrofs.zero) after)
    {a : Address} (perm : live after a) (apart : a.1 ≠ b) : live m a := by
  cases run with
  | extcall_malloc_sem_intro _ _ _ _ _ alloc store =>
    exact Mem.perm_alloc_4 _ _ _ _ _ alloc _ _ _ _
      (Mem.perm_store_2 _ _ _ _ _ _ store _ _ _ _ perm) apart

/-- The exact increase in accessible bytes includes the hidden size word.
Every smaller claim would fail on the list of all new addresses. -/
theorem malloc_space (run : extcall_malloc_sem ge args m tr (.Vptr b Ptrofs.zero) after)
    (region : Region after b n) : Extra m after limit ↔ n + 8 ≤ limit := by
  let bytes := (List.range (n+8)).map (address b)
  have len : bytes.length = n+8 := by rw [List.length_map, List.length_range]
  have fresh : ¬ Mem.valid_block m b := by
    cases run with
    | extcall_malloc_sem_intro _ _ _ _ _ alloc _ =>
      rw [Mem.alloc_result _ _ _ _ _ alloc]
      exact Nat.lt_irrefl _
  constructor
  · intro extra
    rw [← len]
    apply extra bytes (distinct b List.nodup_range)
    intro a present
    obtain ⟨i, inside, rfl⟩ := List.mem_map.mp present
    have bound := List.mem_range.mp inside
    refine ⟨(region.permission _ _ _).mpr ?_, fun h => fresh (Mem.perm_valid_block _ _ _ _ _ h)⟩
    simp only [address, intOfZ_zOfInt]
    omega
  · intro allowed xs unique all
    rw [← len] at allowed
    apply Nat.le_trans (unique.length_le_of_subset (l₂ := bytes) ?_) allowed
    rintro ⟨loc, off⟩ here
    obtain ⟨perm, absent⟩ := all _ here
    have eq : loc = b := by
      by_cases he : loc = b
      · exact he
      exact False.elim (absent (malloc_other run perm he))
    subst loc
    have range := (region.permission off _ _).mp perm
    refine List.mem_map.mpr ⟨(intOfZ off + 8).toNat, List.mem_range.mpr (by omega), ?_⟩
    unfold address
    rw [show (((intOfZ off + 8).toNat : Nat) : Int) - 8 = intOfZ off by omega, zOfInt_intOfZ]

theorem free_space (run : extcall_free_sem ge args m tr v after) : Extra m after 0 := by
  cases run with
  | extcall_free_sem_null => exact Extra.same _
  | extcall_free_sem_ptr _ _ _ _ _ _ free =>
    intro xs unique all
    apply Extra.same m xs unique
    intro a ha
    obtain ⟨perm, absent⟩ := all a ha
    exact ⟨Mem.perm_free_3 _ _ _ _ _ free _ _ _ _ perm, absent⟩

theorem copy_space {len align} (run : extcall_memcpy_sem len align ge args m tr v after) :
    Extra m after 0 := by
  cases run with
  | extcall_memcpy_sem_intro _ _ _ _ _ _ _ _ _ _ _ _ _ _ store =>
    intro xs unique all
    apply Extra.same m xs unique
    intro a ha
    obtain ⟨perm, absent⟩ := all a ha
    exact ⟨Mem.perm_storebytes_2 _ _ _ _ _ store _ _ _ _ perm, absent⟩

end LeanC.Native.Heap
