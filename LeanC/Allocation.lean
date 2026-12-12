/-!
# Dynamic allocation of evaluated object shapes

Heap addresses in this model are a fresh block generation and a byte offset.
The target describes allocatable object layouts. The allocator reply is an
input to a transition, allowing clients to cover both success and failure.
-/
namespace LeanC
universe u v w

structure CObjectLayout where
  bytes : Nat
  alignment : Nat
  bytesPositive : 0 < bytes
  alignmentPositive : 0 < alignment
  strideAligned : alignment ∣ bytes

structure CAllocationTarget (Ty : Type u) where
  layout : Ty → Option CObjectLayout
  sizeMax : Nat

/-- Both fields can be computed by the source program. Signed counts survive validation. -/
structure CAllocationRequest (Ty : Type u) where
  element : Ty
  count : Int
  deriving DecidableEq, Repr

variable {Ty : Type u} {target : CAllocationTarget Ty}

structure CPreparedAllocation (target : CAllocationTarget Ty) (r : CAllocationRequest Ty) where
  layout : CObjectLayout
  layoutOf : target.layout r.element = some layout
  positive : 0 < r.count
  fits : r.count.toNat * layout.bytes ≤ target.sizeMax

def CPreparedAllocation.bytes {r} (p : CPreparedAllocation target r) : Nat :=
  r.count.toNat * p.layout.bytes

structure CHeap (target : CAllocationTarget Ty) where
  private mk ::
  nextId : Nat
  lookup : Nat → Option (CAllocationRequest Ty)
  fresh : ∀ id, nextId ≤ id → lookup id = none
  valid : ∀ id r, lookup id = some r → Nonempty (CPreparedAllocation target r)

def CHeap.empty (target : CAllocationTarget Ty) : CHeap target :=
  ⟨0, fun _ => none, by simp, by simp⟩

/-- A handle refers to one generation and one evaluated element type and count. -/
structure CDynamicMemoryBlock (heap : CHeap target) (r : CAllocationRequest Ty) where
  id : Nat
  live : heap.lookup id = some r

def CHeap.free (heap : CHeap target) {r} (block : CDynamicMemoryBlock heap r) : CHeap target where
  nextId := heap.nextId
  lookup id := if id = block.id then none else heap.lookup id
  fresh id h := by simp [heap.fresh id h]
  valid id r h := by
    split at h
    · contradiction
    · exact heap.valid id r h

@[simp] theorem CHeap.free_dead (heap : CHeap target) {r} (block : CDynamicMemoryBlock heap r) :
    (heap.free block).lookup block.id = none := by simp [CHeap.free]

theorem CHeap.free_other (heap : CHeap target) {r} (block : CDynamicMemoryBlock heap r)
    {id : Nat} (other : id ≠ block.id) : (heap.free block).lookup id = heap.lookup id := by
  simp [CHeap.free, other]

theorem CDynamicMemoryBlock.id_lt_next {heap : CHeap target} {r}
    (block : CDynamicMemoryBlock heap r) : block.id < heap.nextId := by
  apply Nat.lt_of_not_ge
  intro h
  have absent := heap.fresh block.id h
  rw [block.live] at absent
  contradiction

/-- The only transition which introduces a generation requires a checked extent. -/
private def CHeap.reserve (heap : CHeap target) {r} (p : CPreparedAllocation target r) :
    CHeap target where
  nextId := heap.nextId + 1
  lookup id := if id = heap.nextId then some r else heap.lookup id
  fresh id h := by
    have ne : id ≠ heap.nextId := by omega
    simp [ne, heap.fresh id (by omega)]
  valid id other h := by
    split at h
    · cases h
      exact ⟨p⟩
    · exact heap.valid id other h

/-- Resize retires its old generation precisely when the allocator succeeds. -/
inductive CAllocationAction (heap : CHeap target) where
  | fresh
  | resize {old : CAllocationRequest Ty} (block : CDynamicMemoryBlock heap old)

private def CAllocationAction.base {heap : CHeap target} :
    CAllocationAction heap → CHeap target
  | .fresh => heap
  | .resize block => heap.free block

/-- An allocator can grant or decline a valid request for these bytes and alignment. -/
abbrev CAllocatorReply := Nat → Nat → Bool

/-- All allocation outcomes are indexed by the resulting heap. -/
inductive CAllocationResult {heap : CHeap target} (action : CAllocationAction heap)
    (r : CAllocationRequest Ty) (reply : CAllocatorReply) : CHeap target → Type u where
  | negative (h : r.count < 0) : CAllocationResult action r reply heap
  | empty (h : r.count = 0) : CAllocationResult action r reply heap
  | unsupported (positive : 0 < r.count) (h : target.layout r.element = none) :
      CAllocationResult action r reply heap
  | oversized (positive : 0 < r.count) (layout : CObjectLayout)
      (known : target.layout r.element = some layout)
      (h : target.sizeMax < r.count.toNat * layout.bytes) : CAllocationResult action r reply heap
  | failed (p : CPreparedAllocation target r) (declined : reply p.bytes p.layout.alignment = false) :
      CAllocationResult action r reply heap
  | allocated (p : CPreparedAllocation target r) (granted : reply p.bytes p.layout.alignment = true) :
      CAllocationResult action r reply (action.base.reserve p)

/-- Evaluate the modeled transition for an allocation or a resize. Zero requests leave the heap intact. -/
def CHeap.allocate (heap : CHeap target) (action : CAllocationAction heap)
    (r : CAllocationRequest Ty) (reply : CAllocatorReply) :
    (after : CHeap target) × CAllocationResult action r reply after := by
  by_cases hn : r.count < 0
  · exact ⟨heap, .negative hn⟩
  by_cases hz : r.count = 0
  · exact ⟨heap, .empty hz⟩
  have hp : 0 < r.count := by omega
  match hl : target.layout r.element with
  | none => exact ⟨heap, .unsupported hp hl⟩
  | some layout =>
    if fits : r.count.toNat * layout.bytes ≤ target.sizeMax then
      let p : CPreparedAllocation target r := ⟨layout, hl, hp, fits⟩
      if grant : reply p.bytes p.layout.alignment = true then
        exact ⟨_, .allocated p grant⟩
      else exact ⟨heap, .failed p (by simpa using grant)⟩
    else exact ⟨heap, .oversized hp layout hl (by omega)⟩

def CAllocationResult.block? {heap after : CHeap target} {action : CAllocationAction heap}
    {r reply} (result : CAllocationResult action r reply after) :
    Option (CDynamicMemoryBlock after r) :=
  match result with
  | .allocated p _ => some ⟨action.base.nextId, by simp [CHeap.reserve]⟩
  | .negative _ | .empty _ | .unsupported .. | .oversized .. | .failed .. => none

theorem CAllocationResult.unchanged_of_no_block {heap after : CHeap target}
    {action : CAllocationAction heap} {r reply} (result : CAllocationResult action r reply after)
    (h : result.block? = none) : after = heap := by
  cases result <;> first | rfl | simp [block?] at h

theorem CAllocationResult.fresh_generation {heap after : CHeap target}
    {action : CAllocationAction heap} {r reply} (result : CAllocationResult action r reply after)
    {block : CDynamicMemoryBlock after r} (h : result.block? = some block) :
    block.id = heap.nextId ∧ heap.lookup block.id = none ∧ after.nextId = block.id + 1 := by
  cases result <;> simp [block?] at h
  subst block
  cases action <;> simp [CAllocationAction.base, CHeap.free, CHeap.reserve, heap.fresh]

theorem CAllocationResult.resize_retires_old {heap after : CHeap target}
    {old r reply} (block : CDynamicMemoryBlock heap old)
    (result : CAllocationResult (.resize block) r reply after)
    {newBlock : CDynamicMemoryBlock after r} (h : result.block? = some newBlock) :
    after.lookup block.id = none := by
  have ne := Nat.ne_of_lt block.id_lt_next
  cases result <;> simp [block?] at h
  simp [CAllocationAction.base, CHeap.reserve, CHeap.free, ne]

/-- All other live generations survive either outcome of an allocation or resize. -/
theorem CAllocationResult.preserves_other {heap after : CHeap target}
    {action : CAllocationAction heap} {r reply} (result : CAllocationResult action r reply after)
    {old} (block : CDynamicMemoryBlock heap old)
    (keep : match action with | .fresh => True | .resize replaced => block.id ≠ replaced.id) :
    after.lookup block.id = some old := by
  have ne := Nat.ne_of_lt block.id_lt_next
  cases result <;> try exact block.live
  cases action <;> simp_all [CAllocationAction.base, CHeap.reserve, CHeap.free, block.live]

/-- An accepted request has the exact checked size supplied to the allocator. -/
theorem CAllocationResult.granted {heap after : CHeap target} {action : CAllocationAction heap}
    {r reply} (result : CAllocationResult action r reply after)
    {block : CDynamicMemoryBlock after r} (h : result.block? = some block) :
    ∃ p : CPreparedAllocation target r, reply p.bytes p.layout.alignment = true := by
  cases result with
  | allocated p ok => exact ⟨p, ok⟩
  | _ => contradiction

theorem CAllocationResult.exists_of_grant {heap after : CHeap target} {action : CAllocationAction heap}
    {r reply} (result : CAllocationResult action r reply after)
    (p : CPreparedAllocation target r) (grant : reply p.bytes p.layout.alignment = true) :
    ∃ block, result.block? = some block := by
  cases result with
  | allocated _ _ => exact ⟨_, rfl⟩
  | negative h => exact False.elim (Int.lt_asymm p.positive h)
  | empty h => exact False.elim (Int.ne_of_gt p.positive h)
  | unsupported _ missing => rw [p.layoutOf] at missing; contradiction
  | oversized _ layout known tooBig =>
    cases Option.some.inj (known.symm.trans p.layoutOf)
    exact False.elim (Nat.not_lt_of_ge p.fits tooBig)
  | failed q declined =>
    have eq : q = p := by
      have same := Option.some.inj (q.layoutOf.symm.trans p.layoutOf)
      cases q; cases p; cases same; rfl
    rw [eq, grant] at declined
    contradiction

/-- The metadata after success is precisely one fresh entry above the
original heap, or above the heap with the replaced generation retired. -/
theorem CAllocationResult.lookup_after {heap after : CHeap target} {action : CAllocationAction heap}
    {r reply} (result : CAllocationResult action r reply after)
    {block : CDynamicMemoryBlock after r} (h : result.block? = some block) :
    ∀ id, after.lookup id = if id = heap.nextId then some r else
      match action with
      | .fresh => heap.lookup id
      | .resize old => (heap.free old).lookup id := by
  cases result with
  | allocated p ok => cases action <;> intro id <;> rfl
  | _ => contradiction

/-- Static and dynamic objects use the same signed index check. A
negative value must be rejected before converting it to a natural. -/
def boundedIndex? (count : Nat) (i : Int) : Option (Fin count) :=
  if h : 0 ≤ i ∧ i.toNat < count then some ⟨i.toNat, h.2⟩ else none

theorem boundedIndex?_some {count : Nat} {i : Int} {j : Fin count} :
    boundedIndex? count i = some j ↔ i = (j.val : Int) := by
  unfold boundedIndex?
  split
  · rename_i ok
    rw [Option.some.injEq, Fin.ext_iff]
    simp only
    omega
  · rename_i bad
    simp only [reduceCtorEq, false_iff]
    omega

theorem boundedIndex?_domain (count : Nat) (i : Int) :
    (boundedIndex? count i).isSome ↔ 0 ≤ i ∧ i < (count : Int) := by
  unfold boundedIndex?
  split <;> simp only [Option.isSome_some, Option.isSome_none, Bool.false_eq_true, true_iff, false_iff] <;> omega

/-- An evaluated signed index becomes a bounded element position in this live block. -/
def CDynamicMemoryBlock.atIndex? {heap : CHeap target} {r}
    (_ : CDynamicMemoryBlock heap r) (i : Int) : Option (Fin r.count.toNat) :=
  boundedIndex? r.count.toNat i

/-- The element occupies whole, aligned bytes inside the prepared extent. -/
theorem CPreparedAllocation.element_range {r} (p : CPreparedAllocation target r)
    (i : Fin r.count.toNat) :
    (i.val + 1) * p.layout.bytes ≤ p.bytes ∧ p.layout.alignment ∣ i.val * p.layout.bytes :=
  ⟨Nat.mul_le_mul_right _ i.isLt, Nat.dvd_mul_left_of_dvd p.layout.strideAligned _⟩

/-- The expression implementation supplies this relation. Allocation starts in the exact
post-evaluation state, using the element type and count witnessed for that expression. -/
structure CEvaluatedAllocation (target : CAllocationTarget Ty) {Term : Type v} {Env : Type w}
    (eval : Term → Env → CHeap target → CAllocationRequest Ty → CHeap target → Prop)
    (term : Term) (env : Env) (before : CHeap target) where
  request : CAllocationRequest Ty
  ready : CHeap target
  evaluated : eval term env before request ready

def CEvaluatedAllocation.allocate {Term : Type v} {Env : Type w} {eval term env before}
    (evaluated : @CEvaluatedAllocation Ty target Term Env eval term env before)
    (action : CAllocationAction evaluated.ready) (reply : CAllocatorReply) :=
  evaluated.ready.allocate action evaluated.request reply

end LeanC
