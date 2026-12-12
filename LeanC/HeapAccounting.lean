import LeanC.HeapSource

/-! Source heap accounting sums only live generations. Retired identifiers
are never reused and contribute no storage, even after later allocations. -/
namespace LeanC
variable {Ty : Type u} {target : CAllocationTarget Ty}
    {h h' : CHeap target} {r : CAllocationRequest Ty}

namespace CHeap

private def amount (weight : CAllocationRequest Ty → Nat) (h : CHeap target) (i : Nat) :=
  ((h.lookup i).map weight).getD 0

private def total (weight : CAllocationRequest Ty → Nat) (h : CHeap target) : Nat → Nat
  | 0 => 0
  | n+1 => total weight h n + amount weight h n

def liveSize (h : CHeap target) (weight : CAllocationRequest Ty → Nat) :=
  total weight h h.nextId

def liveCells (h : CHeap target) := h.liveSize (fun r => r.count.toNat)

theorem empty_size (target : CAllocationTarget Ty) (weight : CAllocationRequest Ty → Nat) :
    (empty target).liveSize weight = 0 := rfl

private theorem total_same (w : CAllocationRequest Ty → Nat) (n : Nat)
    (eq : ∀ i, i < n → h.lookup i = h'.lookup i) : total w h n = total w h' n := by
  induction n with
  | zero => rfl
  | succ n ih =>
    rw [total,total,ih (fun i lt => eq i (by omega)),amount,amount,eq n (by omega)]

theorem free_size (b : CDynamicMemoryBlock h r) (w : CAllocationRequest Ty → Nat) :
    (h.free b).liveSize w + w r = h.liveSize w := by
  have diff (n : Nat) (bound : b.id < n) :
      total w (h.free b) n + w r = total w h n := by
    induction n with
    | zero => omega
    | succ n ih =>
      rw [total,total]
      by_cases same : n = b.id
      · subst n
        rw [total_same (h' := h) w b.id (fun i lt => h.free_other b (Nat.ne_of_lt lt)),
          amount,amount,free_dead,b.live]
        simp
      · have prior := ih (by omega)
        rw [amount,amount,h.free_other b same]
        omega
  exact diff _ b.id_lt_next

private theorem new_size {b : CDynamicMemoryBlock h' r} (w : CAllocationRequest Ty → Nat)
    (atEnd : b.id = h.nextId) (next : h'.nextId = b.id + 1)
    (same : ∀ i, i < h.nextId → h'.lookup i = h.lookup i) :
    h'.liveSize w = h.liveSize w + w r := by
  rw [liveSize,next,total,amount,b.live,atEnd,total_same w _ same]
  rfl

end CHeap

variable {reply : CAllocatorReply} {b : CDynamicMemoryBlock h' r} {old : CAllocationRequest Ty}
    {original : CDynamicMemoryBlock h old}

theorem CAllocationResult.fresh_size
    (outcome : CAllocationResult (.fresh (heap := h)) r reply h') (grant : outcome.block? = some b)
    (w : CAllocationRequest Ty → Nat) : h'.liveSize w = h.liveSize w + w r := by
  obtain ⟨idx,_,next⟩ := outcome.fresh_generation grant
  apply CHeap.new_size w idx next
  intro i lt
  rw [outcome.lookup_after grant,ite_eq_right (Nat.ne_of_lt lt)]

/-- The old and new objects coexist during the copy. Only the new one
survives it. The equality also covers a shrink and an element-type change. -/
theorem CAllocationResult.resize_size
    (outcome : CAllocationResult (.resize original) r reply h') (grant : outcome.block? = some b)
    (w : CAllocationRequest Ty → Nat) : h'.liveSize w + w old = h.liveSize w + w r := by
  obtain ⟨idx,_,next⟩ := outcome.fresh_generation grant
  have size : h'.liveSize w = (h.free original).liveSize w + w r := by
    apply CHeap.new_size (h := h.free original) w idx next
    intro i lt
    change i < h.nextId at lt
    rw [outcome.lookup_after grant,ite_eq_right (Nat.ne_of_lt lt)]
  rw [size,Nat.add_right_comm,CHeap.free_size]


end LeanC

namespace LeanC.Native.Heap
open LeanC.Clight

variable {h h' : CHeap scalarTarget} {contents : Contents}
    {d prev : ScalarDecl} {count old : Int} {reply : CAllocatorReply}
    {original : CDynamicMemoryBlock h ⟨prev,old⟩}
    {ref : CDynamicMemoryBlock h' ⟨d,count⟩}

theorem ValidContents.free (ok : ValidContents h contents)
    (b : CDynamicMemoryBlock h ⟨d,count⟩) : ValidContents (h.free b) contents := by
  intro kind len other i z known
  have live := other.live
  by_cases same : other.id = b.id
  · rw [same,CHeap.free_dead] at live
    contradiction
  rw [CHeap.free_other h b same] at live
  exact ok ⟨other.id,live⟩ i known

theorem ValidContents.fresh (ok : ValidContents h contents)
    (outcome : CAllocationResult (.fresh (heap := h)) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref) :
    ValidContents h' (forget contents h.nextId) := by
  intro kind len other i z known
  have live := other.live
  unfold forget at known
  split at known
  · contradiction
  · rename_i notNew
    rw [outcome.lookup_after grant, ite_eq_right notNew] at live
    exact ok ⟨other.id,live⟩ i known

theorem ValidContents.resize (ok : ValidContents h contents)
    (outcome : CAllocationResult (.resize original) ⟨d,count⟩ reply h')
    (grant : outcome.block? = some ref) :
    ValidContents h' (resizedContents contents original d count) := by
  intro kind len other i z known
  have live := other.live
  rw [outcome.lookup_after grant] at live
  unfold resizedContents at known
  split at known
  · rename_i same
    rw [ite_eq_left same] at live
    cases live
    split at known
    · rename_i kept
      rw [← kept.1]
      exact ok original ⟨i.val,kept.2.1⟩ known
    · contradiction
  · rename_i notNew
    rw [ite_eq_right notNew] at live
    exact (ok.free original) ⟨other.id,live⟩ i known

/-- A single arithmetic and admission condition covers fresh requests
and resizes. This is a predicate on the computed source request. -/
def Admitted (d : ScalarDecl) (count : Int) (reply : CAllocatorReply) : Prop :=
  0 < count ∧ offset d count.toNat ≤ scalarTarget.sizeMax ∧
    reply (offset d count.toNat) (stride d) = true

theorem admitted_iff {action : CAllocationAction h}
    (outcome : CAllocationResult action ⟨d,count⟩ reply h') :
    Admitted d count reply ↔ ∃ ref, outcome.block? = some ref := by
  constructor
  · rintro ⟨pos,fits,yes⟩
    exact outcome.exists_of_grant ⟨scalarLayout d,rfl,pos,fits⟩ yes
  · rintro ⟨ref,grant⟩
    obtain ⟨⟨layout,known,pos,fits⟩,yes⟩ := outcome.granted grant
    change some (scalarLayout d) = some layout at known
    cases known
    exact ⟨pos,fits,yes⟩

end LeanC.Native.Heap
