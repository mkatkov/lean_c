import LeanC.Native.HeapMemory
import LeanC.Allocation

namespace LeanC.Native.Heap
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (memory_chunk Mptr)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers

abbrev Blocks := Nat → block

def payload {Ty : Type u} (target : CAllocationTarget Ty) (r : CAllocationRequest Ty) : Nat :=
  match target.layout r.element with
  | some layout => r.count.toNat * layout.bytes
  | none => 0

/-- Keep the identity of every generation, including retired ones.
Other blocks in the same CompCert memory can belong to frames or globals. -/
structure Realizes {Ty : Type u} {target : CAllocationTarget Ty}
    (h : CHeap target) (ids : Blocks) (m : mem) : Prop where
  valid : ∀ i, i < h.nextId → Mem.valid_block m (ids i)
  distinct : ∀ i j, i < h.nextId → j < h.nextId → ids i = ids j → i = j
  live : ∀ i r, h.lookup i = some r → Region m (ids i) (payload target r)
  retired : ∀ i, i < h.nextId → h.lookup i = none → Dead m (ids i)

variable {Ty : Type u} {target : CAllocationTarget Ty} {h h' : CHeap target}
    {r : CAllocationRequest Ty} {ids : Blocks} {m after : mem} {b : block}

theorem payload_eq (p : CPreparedAllocation target r) : payload target r = p.bytes := by
  rw [payload, p.layoutOf]; rfl

theorem Realizes.empty (ids : Blocks) (m : mem) : Realizes (CHeap.empty target) ids m :=
  ⟨fun _ lt => False.elim (Nat.not_lt_zero _ lt), fun _ _ lt => False.elim (Nat.not_lt_zero _ lt),
    fun _ _ found => by contradiction, fun _ lt => False.elim (Nat.not_lt_zero _ lt)⟩

theorem Realizes.fresh (world : Realizes h ids m) :
    ∀ i, i < h.nextId → ids i ≠ m.nextblock :=
  fun i lt eq => by
    have valid := world.valid i lt
    rw [eq] at valid
    exact Nat.lt_irrefl _ valid

theorem Realizes.other (world : Realizes h ids m) (same : Mem.unchanged_on (Other b) m after)
    (apart : ∀ i, i < h.nextId → ids i ≠ b) : Realizes h ids after where
  valid i lt := Mem.valid_block_unchanged_on _ _ _ _ same (world.valid i lt)
  distinct := world.distinct
  live i r eq := (world.live i r eq).other same
    (apart i (CDynamicMemoryBlock.id_lt_next (heap := h) (r := r) ⟨i, eq⟩))
  retired i lt gone off k p access := world.retired i lt gone off k p
    ((same.unchanged_on_perm _ _ _ _ (apart i lt) (world.valid i lt)).mpr access)

/-- A payload store can change values in any number of aliases. The
allocation size header and permissions of every generation survive. -/
theorem Realizes.store (world : Realizes h ids m) {chunk off v} (payloadOffset : 0 ≤ intOfZ off)
    (stored : Mem.store chunk m b off v = some after) : Realizes h ids after where
  valid i lt := Mem.store_valid_block_1 _ _ _ _ _ _ stored _ (world.valid i lt)
  distinct := world.distinct
  live i r eq := by
    have old := world.live i r eq
    refine ⟨old.fits, Mem.store_valid_block_1 _ _ _ _ _ _ stored _ old.valid, ?_, ?_⟩
    · exact fun pos k p => Iff.trans ⟨Mem.perm_store_2 _ _ _ _ _ _ stored _ _ _ _,
        Mem.perm_store_1 _ _ _ _ _ _ stored _ _ _ _⟩ (old.permission pos k p)
    · erw [Mem.load_store_other _ _ _ _ _ _ stored Mptr _ header (.inr (.inl payloadOffset))]
      exact old.size
  retired i lt gone pos k p access := world.retired i lt gone pos k p
    (Mem.perm_store_2 _ _ _ _ _ _ stored _ _ _ _ access)

theorem Realizes.release (world : Realizes h ids m) (ref : CDynamicMemoryBlock h r) (ge : Senv.t) :
    ∃ after, extcall_free_sem ge [.Vptr (ids ref.id) Ptrofs.zero] m E0 .Vundef after ∧
      Realizes (h.free ref) ids after ∧ Dead after (ids ref.id) ∧
      Mem.unchanged_on (Other (ids ref.id)) m after := by
  obtain ⟨next, free, dead, same⟩ := (world.live _ _ ref.live).release ge
  refine ⟨next, free, ⟨fun i lt => Mem.valid_block_unchanged_on _ _ _ _ same (world.valid i lt),
    world.distinct, ?_, ?_⟩, dead, same⟩
  · intro i req eq
    have lt : i < h.nextId := CDynamicMemoryBlock.id_lt_next (heap := h.free ref) (r := req) ⟨i,eq⟩
    by_cases gone : i = ref.id
    · rw [gone, CHeap.free_dead] at eq; contradiction
    rw [CHeap.free_other _ _ gone] at eq
    exact (world.live i req eq).other same (fun he => gone (world.distinct _ _ lt ref.id_lt_next he))
  · intro i lt gone
    by_cases eq : i = ref.id
    · subst i; exact dead
    rw [CHeap.free_other _ _ eq] at gone
    have ne : ids i ≠ ids ref.id := fun he => eq (world.distinct _ _ lt ref.id_lt_next he)
    intro off k p perm
    exact world.retired _ lt gone off k p
      ((same.unchanged_on_perm _ _ _ _ ne (world.valid i lt)).mpr perm)

def install (ids : Blocks) (i : Nat) (b : block) : Blocks :=
  fun j => if j = i then b else ids j

theorem Realizes.extend (world : Realizes h ids m)
    (next : h'.nextId = h.nextId + 1)
    (lookup : ∀ i, h'.lookup i = if i = h.nextId then some r else h.lookup i)
    (new : Region m b (payload target r)) (apart : ∀ i, i < h.nextId → ids i ≠ b) :
    Realizes h' (install ids h.nextId b) m := by
  constructor
  · intro i lt
    rw [next] at lt
    unfold install
    split
    · exact new.valid
    · exact world.valid i (by omega)
  · intro i j hi hj eq
    rw [next] at hi hj
    unfold install at eq
    split at eq <;> split at eq
    · omega
    · exact False.elim (apart j (by omega) eq.symm)
    · exact False.elim (apart i (by omega) eq)
    · exact world.distinct _ _ (by omega) (by omega) eq
  · intro i req eq
    rw [lookup] at eq
    unfold install
    split at eq
    · rename_i same
      rw [ite_eq_left same]
      cases eq
      exact new
    · rename_i ne
      rw [ite_eq_right ne]
      exact world.live _ _ eq
  · intro i lt eq
    rw [next] at lt
    rw [lookup] at eq
    split at eq
    · contradiction
    · rename_i ne
      rw [install, ite_eq_right ne]
      exact world.retired _ (by omega) eq

end LeanC.Native.Heap
