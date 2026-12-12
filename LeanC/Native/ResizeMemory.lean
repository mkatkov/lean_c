import LeanC.Native.ResizeContents
import LeanC.Native.CopyLength

namespace LeanC.Native.Heap
open LeanC.Native.Resource LeanC.Native.Aggregate
open LeanC.Clight LeanC.Clight.IntegerModel LeanC.Clight.ScalarModel
open CompCert4Lean.Cfrontend CompCert4Lean.Cfrontend.Clight CompCert4Lean.Cfrontend.Ctypes
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Values
open CompCert4Lean.Common.Memtype CompCert4Lean.Common.Memdata
open CompCert4Lean.Common.Globalenvs CompCert4Lean.Common.Events
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.AST (memory_chunk Mptr ident)
open CompCert4Lean.Foundation.Numbers.Rocq.Coq
open CompCert4Lean.Lib.Integers CompCert4Lean.Lib.Maps
open CompCert4Lean.Flocq.IEEE754.Binary (binary64_normalize_certificate_proof binary32_normalize_certificate_proof)
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

namespace Resize

variable {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents} {m acquired changed after : mem}
    {prev d : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}
    {scope : List Type} {ctx : ScopedDraft scope} {extras : Rules ctx.rs}
    {xi : ExternalCalls} {ge : genv} {fn : function} {k : cont} {e : env} {le : temp_env}
    {slot toId fromId allocId freeId : ident}

/-- The old pointer may still exist in a temporary, but every alias
has lost permission. Bytes above the common extent remain uninitialized. -/
structure Result (ids : Blocks) (contents : Contents) (m : mem)
    (original : CDynamicMemoryBlock h ⟨prev,old⟩) (ref : CDynamicMemoryBlock h' ⟨d,count⟩)
    (after : mem) : Prop where
  fresh : install ids h.nextId m.nextblock ref.id = m.nextblock
  world : Realizes h' (install ids h.nextId m.nextblock) after
  agree : Agrees h' (resizedContents contents original d count) (install ids h.nextId m.nextblock) after
  gone : Dead after (ids original.id)
  copied : Copied m (ids original.id) after m.nextblock
    (min (offset prev old.toNat) (offset d count.toNat))
  untouched : Mem.unchanged_on (fun b _ => b ≠ m.nextblock ∧ b ≠ ids original.id) m after
  tail : ∀ chunk off v, (min (offset prev old.toNat) (offset d count.toNat) : Nat) ≤ intOfZ off →
    Mem.load chunk after m.nextblock off = some v → v = .Vundef

theorem finish (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (world : Realizes h ids m) (agree : Agrees h contents ids m)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref)
    (allocated : Region acquired m.nextblock (offset d count.toNat))
    (same : Mem.unchanged_on (Other m.nextblock) m acquired)
    (empty : ∀ chunk off v, 0 ≤ intOfZ off →
      Mem.load chunk acquired m.nextblock off = some v → v = .Vundef)
    (new : Region changed m.nextblock (offset d count.toNat))
    (outside : Mem.unchanged_on (Outside m.nextblock
      (min (offset prev old.toNat) (offset d count.toNat))) acquired changed)
    (copy : Copied acquired (ids original.id) changed m.nextblock
      (min (offset prev old.toNat) (offset d count.toNat)))
    (se : Senv.t) :
    ∃ after, ExactCall extcall_free_sem se [.Vptr (ids original.id) Ptrofs.zero] changed .Vundef after ∧
      Result ids contents m original ref after := by
  obtain ⟨idx,_,last⟩ := outcome.fresh_generation grant
  rw [idx] at last
  have apart := world.fresh _ original.id_lt_next
  have prior := (world.other same world.fresh).other (outside_other outside) world.fresh
  obtain ⟨after,release,retired,dead,free⟩ := prior.release original se
  have extended : Realizes h' (install ids h.nextId m.nextblock) after :=
    retired.extend (r := ⟨d,count⟩) last (outcome.lookup_after grant)
      (new.other free apart.symm) world.fresh
  have untouched : Mem.unchanged_on (fun b _ => b ≠ m.nextblock ∧ b ≠ ids original.id) m after :=
    Mem.unchanged_on_trans _ _ _ _
      (Mem.unchanged_on_implies _ _ _ _ (Mem.unchanged_on_trans _ _ _ _ same (outside_other outside))
        (fun _ _ ne _ => ne.1))
      (Mem.unchanged_on_implies _ _ _ _ free (fun _ _ ne _ => ne.2))
  have moved : Copied m (ids original.id) after m.nextblock
      (min (offset prev old.toNat) (offset d count.toNat)) := by
    intro i bound
    exact Eq.trans (Mem.loadbytes_unchanged_on_1 _ _ _ _ _ _ free new.valid (fun _ _ => apart.symm))
      ((copy i bound).trans (Mem.loadbytes_unchanged_on_1 _ _ _ _ _ _ same
        (world.valid _ original.id_lt_next) (fun _ _ => apart)))
  refine ⟨after,silent_call extcall_free_ok release,?_,extended,
    agree.resize world original outcome grant moved untouched,dead,moved,untouched,?_⟩
  · unfold install
    exact ite_eq_left idx
  · intro chunk off v start load
    apply empty chunk off v (by omega)
    have priorLoad := (Mem.load_unchanged_on_1 _ _ _ chunk m.nextblock off free new.valid
      (fun _ _ => apart.symm)).symm.trans load
    exact (Mem.load_unchanged_on_1 _ _ _ chunk m.nextblock off outside allocated.valid
      (fun _ inside => .inr (.inl (Int.le_trans start inside.1)))).symm.trans priorLoad

variable {original : CDynamicMemoryBlock h ⟨prev,old⟩} {z : Int} {p : expr}

/-- A complete retained element is readable through any alias of the
new pointer, including when its original value was known separately. -/
theorem Result.read (result : Result ids contents m original ref after)
    (same : prev.kind = d.kind) (i : Fin old.toNat) (inside : i.val < count.toNat)
    (init : Initialized ids m original i z)
    (ptr : ExactValue ge e le after p (.Vptr m.nextblock (sizeWord (offset d i.val)))) :
    ExactValue ge e le after (.Ederef p (scalarExprType d)) (scalarDatum d.kind z) := by
  have strideEq : stride prev = stride d := by unfold stride; rw [same]
  have left := (element_range original i).1
  have right := (element_range ref ⟨i.val,inside⟩).1
  have loaded := init.load
  simp only [offset,strideEq,same] at loaded left
  apply result.world.read (ref := ref) (i := ⟨i.val,inside⟩) _ (by rw [result.fresh]; exact ptr)
  refine ⟨same ▸ init.range,?_⟩
  rw [result.fresh]
  apply result.copied.chunk _ loaded
  rw [(layout_exact (PTree.empty _) d).2.2.1,← Int.natCast_add]
  exact Int.ofNat_le.mpr (Nat.le_min.mpr ⟨by unfold offset; rw [strideEq]; exact left,right⟩)

theorem Result.uninitialized (result : Result ids contents m original ref after)
    (i : Fin count.toNat) (beyond : offset prev old.toNat ≤ offset d i.val) :
    ¬Initialized (install ids h.nextId m.nextblock) after ref i z := by
  intro init
  have loaded := init.load
  rw [result.fresh] at loaded
  have eq := result.tail _ _ _ (by rw [intOfZ_zOfInt]; omega) loaded
  generalize d.kind = kind at eq
  cases kind with
  | scalarFloat f => cases f <;> cases eq
  | scalarInt k => cases k <;> cases eq

theorem Result.stale (result : Result ids contents m original ref after)
    (kind : ScalarDecl) {ofs : ptrofs}
    (ptr : ExactValue ge e le after p (.Vptr (ids original.id) ofs)) (v : val) :
    ¬eval_expr ge e le after (.Ederef p (scalarExprType kind)) v :=
  dead_unreadable kind result.gone ptr v

end Resize
end LeanC.Native.Heap
