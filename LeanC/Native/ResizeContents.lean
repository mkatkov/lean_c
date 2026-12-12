import LeanC.Native.HeapPrefix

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

variable {h h' : CHeap scalarTarget} {ids : Blocks} {contents : Contents} {m after : mem}
    {prev d : ScalarDecl} {old count : Int} {reply : CAllocatorReply}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}

/-- A new generation inherits known values only for a matching
representation and complete elements in the common extent. Unknown
elements stay unknown even if an earlier heap used the same index. -/
def resizedContents (contents : Contents) (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (d : ScalarDecl) (count : Int) : Contents := fun g j =>
  if g = h.nextId then
    if prev.kind = d.kind ∧ j < old.toNat ∧ j < count.toNat then contents original.id j else none
  else contents g j

theorem read_resized (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref) {x z : Int} :
    read? (resizedContents contents original d count) ref x = some z ↔
      prev.kind = d.kind ∧ x < count ∧ read? contents original x = some z := by
  have idx := (outcome.fresh_generation grant).1
  rw [read_some,read_some]
  simp only [resizedContents,idx,ite_true]
  constructor
  · rintro ⟨j,rfl,known⟩
    split at known
    · rename_i eq
      exact ⟨eq.1,by omega,⟨j.val,eq.2.1⟩,rfl,known⟩
    · contradiction
  · rintro ⟨kind,inside,i,rfl,known⟩
    have fits : i.val < count.toNat := by omega
    exact ⟨⟨i.val,fits⟩,rfl,by rw [ite_eq_left ⟨kind,i.isLt,fits⟩]; exact known⟩

theorem Agrees.resize (agree : Agrees h contents ids m) (world : Realizes h ids m)
    (original : CDynamicMemoryBlock h ⟨prev,old⟩)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref)
    (copied : Copied m (ids original.id) after m.nextblock
      (min (offset prev old.toNat) (offset d count.toNat)))
    (kept : Mem.unchanged_on (fun b _ => b ≠ m.nextblock ∧ b ≠ ids original.id) m after) :
    Agrees h' (resizedContents contents original d count) (install ids h.nextId m.nextblock) after := by
  intro t n other j z known
  have live := other.live
  rw [outcome.lookup_after grant] at live
  unfold resizedContents at known
  by_cases fresh : other.id = h.nextId
  · rw [ite_eq_left fresh] at known live
    cases Option.some.inj live
    split at known
    · rename_i conditions
      obtain ⟨same,inside,_⟩ := conditions
      have init := agree original ⟨j.val,inside⟩ known
      have strideEq : stride prev = stride d := by unfold stride; rw [same]
      have bound : offset d j.val + stride d ≤ min (offset prev old.toNat) (offset d count.toNat) := by
        refine Nat.le_min.mpr ⟨?_,?_⟩
        · have h := (element_range original ⟨j.val,inside⟩).1
          simp only [offset,strideEq] at h ⊢
          exact h
        · exact (element_range ref j).1
      have loaded := init.load
      simp only [same,offset,strideEq] at loaded
      refine ⟨same ▸ init.range,?_⟩
      unfold install
      erw [ite_eq_left fresh]
      apply copied.chunk _ loaded
      rw [(layout_exact (PTree.empty _) d).2.2.1,← Int.natCast_add]
      exact Int.ofNat_le.mpr bound
    · contradiction
  · rw [ite_eq_right fresh] at known live
    change (h.free original).lookup other.id = some _ at live
    have ne : other.id ≠ original.id := by
      intro eq
      rw [eq,CHeap.free_dead] at live
      contradiction
    rw [CHeap.free_other _ _ ne] at live
    let prior : CDynamicMemoryBlock h ⟨t,n⟩ := ⟨other.id,live⟩
    have init := agree prior j known
    have apart : ids prior.id ≠ ids original.id :=
      fun eq => ne (world.distinct _ _ prior.id_lt_next original.id_lt_next eq)
    refine ⟨init.range,?_⟩
    unfold install
    erw [ite_eq_right fresh]
    exact Mem.load_unchanged_on _ _ _ _ _ _ _ kept
      (fun _ _ => ⟨world.fresh _ prior.id_lt_next,apart⟩) init.load

end LeanC.Native.Heap
