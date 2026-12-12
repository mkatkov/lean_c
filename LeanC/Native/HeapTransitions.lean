import LeanC.Native.HeapRelation
import LeanC.Native.HeapCopy

namespace LeanC.Native.Heap
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.AST (memory_chunk Mptr)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers

/-- All outcomes of the particular CompCert external operation, including
its trace and post-memory. -/
def ExactCall (sem : extcall_sem) (ge : Senv.t) (args : List val) (m : mem)
    (out : val) (after : mem) : Prop :=
  ∀ t v next, sem ge args m t v next ↔ t = E0 ∧ v = out ∧ next = after

theorem silent_call {sem : extcall_sem} {sg ge args m out after}
    (law : extcall_properties sem sg) (run : sem ge args m E0 out after) :
    ExactCall sem ge args m out after := by
  intro t v next
  constructor
  · intro other
    obtain ⟨traces, equal⟩ := law.ec_determ _ _ _ _ _ _ _ _ _ other run
    have silent : t = E0 := by cases traces; rfl
    exact ⟨silent, equal silent⟩
  · rintro ⟨rfl, rfl, rfl⟩
    exact run

variable {Ty : Type u} {target : CAllocationTarget Ty} {h h' : CHeap target}
    {r : CAllocationRequest Ty} {ids : Blocks} {m after : mem} {b : block}
variable {reply : CAllocatorReply} {ref : CDynamicMemoryBlock h' r}

/-- A declined or invalid request requires no external operation.
All previous blocks and contents remain available. -/
theorem Realizes.no_block {action : CAllocationAction h} (world : Realizes h ids m)
    (outcome : CAllocationResult action r reply h') (absent : outcome.block? = none) :
    Realizes h' ids m := by rw [outcome.unchanged_of_no_block absent]; exact world

private theorem representable {action : CAllocationAction h}
    (limit : target.sizeMax ≤ 18446744073709551615)
    (outcome : CAllocationResult action r reply h') (grant : outcome.block? = some ref) :
    payload target r ≤ 18446744073709551615 := by
  obtain ⟨prepared, _⟩ := outcome.granted grant
  rw [payload_eq prepared]
  exact Nat.le_trans prepared.fits limit

theorem Realizes.allocate (world : Realizes h ids m) (limit : target.sizeMax ≤ 18446744073709551615)
    (outcome : CAllocationResult (.fresh (heap := h)) r reply h')
    (grant : outcome.block? = some ref) (ge : Senv.t) :
    let mapped := install ids h.nextId m.nextblock
    ∃ next, ExactCall extcall_malloc_sem ge [Vptrofs (sizeWord (payload target r))] m
        (.Vptr (mapped ref.id) Ptrofs.zero) next ∧
      Realizes h' mapped next ∧ Mem.unchanged_on (Other m.nextblock) m next ∧
      ∀ chunk off v, 0 ≤ intOfZ off → Mem.load chunk next (mapped ref.id) off = some v → v = .Vundef := by
  intro mapped
  obtain ⟨next, call, new, same, uninit⟩ := malloc ge m _ (representable limit outcome grant)
  obtain ⟨idx, _, last⟩ := outcome.fresh_generation grant
  have addr : mapped ref.id = m.nextblock := by unfold mapped install; rw [idx]; exact ite_eq_left rfl
  rw [addr]
  rw [idx] at last
  exact ⟨next, silent_call extcall_malloc_ok call,
    (world.other same world.fresh).extend last (outcome.lookup_after grant) new world.fresh,
    same, uninit⟩

/-- Successful resize allocates first, copies the common byte prefix
and only then retires the old generation. No alias of that generation
retains any permission. The other generations keep their identities. -/
theorem Realizes.resize {old : CAllocationRequest Ty} (world : Realizes h ids m)
    (limit : target.sizeMax ≤ 18446744073709551615) (original : CDynamicMemoryBlock h old)
    (outcome : CAllocationResult (.resize original) r reply h')
    (grant : outcome.block? = some ref) (ge : Senv.t) :
    let mapped := install ids h.nextId m.nextblock
    let len := zOfInt (Nat.min (payload target old) (payload target r))
    let src := ids original.id
    let dst := mapped ref.id
    ∃ allocated copied next,
      ExactCall extcall_malloc_sem ge [Vptrofs (sizeWord (payload target r))] m
        (.Vptr dst Ptrofs.zero) allocated ∧
      ExactCall (extcall_memcpy_sem len (zOfInt 1)) ge
        [.Vptr dst Ptrofs.zero, .Vptr src Ptrofs.zero] allocated .Vundef copied ∧
      ExactCall extcall_free_sem ge [.Vptr src Ptrofs.zero] copied .Vundef next ∧
      Realizes h' mapped next ∧ src ≠ dst ∧ Dead next src ∧
      (∃ data, Mem.loadbytes m src .Z0 len = some data ∧ Mem.loadbytes next dst .Z0 len = some data) ∧
      Mem.unchanged_on (fun b _ => b ≠ dst ∧ b ≠ src) m next := by
  intro mapped len src dst
  obtain ⟨idx, _, last⟩ := outcome.fresh_generation grant
  have addr : dst = m.nextblock := by unfold dst mapped install; rw [idx]; exact ite_eq_left rfl
  rw [addr]
  rw [idx] at last
  have apart : src ≠ m.nextblock := world.fresh _ original.id_lt_next
  obtain ⟨allocated, alloc, new, same, _⟩ := malloc ge m _ (representable limit outcome grant)
  have prev := world.live _ _ original.live
  obtain ⟨copied, copy, kept, rest, data, loaded, moved⟩ :=
    copy_prefix ge (prev.other same apart) new apart
  have prior := (world.other same world.fresh).other rest world.fresh
  obtain ⟨next, release, retired, dead, free⟩ := prior.release original ge
  have extended : Realizes h' mapped next := retired.extend (r := r) last (outcome.lookup_after grant)
    (kept.other free (Ne.symm apart)) world.fresh
  refine ⟨allocated, copied, next, silent_call extcall_malloc_ok alloc,
    silent_call (extcall_memcpy_ok _ _) copy, silent_call extcall_free_ok release,
    extended, apart, dead, ⟨data, ?_, ?_⟩, ?_⟩
  · erw [← Mem.loadbytes_unchanged_on_1 _ _ _ _ _ _ same prev.valid (fun _ _ => apart)]
    exact loaded
  · exact Mem.loadbytes_unchanged_on _ _ _ _ _ _ _ free (fun _ _ => Ne.symm apart) moved
  · exact Mem.unchanged_on_trans _ _ _ _
      (Mem.unchanged_on_implies _ _ _ _ (Mem.unchanged_on_trans _ _ _ _ same rest)
        (fun _ _ ne _ => ne.1))
      (Mem.unchanged_on_implies _ _ _ _ free (fun _ _ ne _ => ne.2))

end LeanC.Native.Heap
