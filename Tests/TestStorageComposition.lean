import LeanC.OperationSequence
import Examples.SourceAllocation

/-! Source-only checks for peak and retained cells using the existing expression traversal. -/
namespace TestStorageComposition
open LeanC LeanC.CExpr LeanC.Native LeanC.Native.Resource

/-- Both projections are upper bounds at every input size. A decision
itself retains no cells and uses no extra scratch in this model. -/
def storageLaw : SourceLaw Storage where
  covers a b := ∀ n, a.peak.val n ≤ b.peak.val n ∧ a.retained.val n ≤ b.retained.val n
  selected := id
  merge _ _ := ⟨fun _ => ⟨Nat.le_max_left _ _,Nat.le_max_left _ _⟩,
    fun _ => ⟨Nat.le_max_right _ _,Nat.le_max_right _ _⟩⟩
  refl _ _ := ⟨Nat.le_refl _, Nat.le_refl _⟩
  trans h k n := ⟨Nat.le_trans (h n).1 (k n).1, Nat.le_trans (h n).2 (k n).2⟩
  empty _ _ := ⟨Nat.zero_le _, Nat.zero_le _⟩
  seq h k n := ⟨max_mono (h n).1 (Nat.add_le_add (h n).2 (k n).1),
    Nat.add_le_add (h n).2 (k n).2⟩
  yes _ h n := ⟨Nat.le_trans (h n).1 (Nat.le_max_left _ _),
    Nat.le_trans (h n).2 (Nat.le_max_left _ _)⟩
  no _ h n := ⟨Nat.le_trans (h n).1 (Nat.le_max_right _ _),
    Nat.le_trans (h n).2 (Nat.le_max_right _ _)⟩

variable {scope : List Type} {α β : Type} [IsCType α] [IsCType β]
    {ctx : ScopedDraft scope} {a : CExpr (ScopedDraft scope) α} {b : CExpr (ScopedDraft scope) β}
    {left right : Option (StoreRhs scope)}

/-- Given an admitted pair, tightening the context by this storage model
is equivalent to three inequalities. All earlier requirements stay in force. -/
theorem admission_iff (h : SequenceProof ctx a left b right)
    (prices : SourceCharges Storage) (limit : Storage) :
    SequenceProof (ctx.limiting prices storageLaw limit) a left b right ↔
      ∀ n, let x := a.operationCharges left prices
           let y := b.operationCharges right prices
           x.peak.val n ≤ limit.peak.val n ∧
           x.retained.val n + y.peak.val n ≤ limit.peak.val n ∧
           x.retained.val n + y.retained.val n ≤ limit.retained.val n := by
  rw [h.limiting_iff prices storageLaw limit]
  let x := a.operationCharges left prices
  let y := b.operationCharges right prices
  have combined : storageLaw.covers (h.charges prices) limit ↔
      ∀ n, x.peak.val n ≤ limit.peak.val n ∧
        x.retained.val n + y.peak.val n ≤ limit.peak.val n ∧
        x.retained.val n + y.retained.val n ≤ limit.retained.val n := by
    apply forall_congr'
    intro n
    exact (and_congr_left' Nat.max_le).trans and_assoc
  rw [combined]
  refine ⟨fun ok => ok.2.2, fun ok => ⟨?_, ?_, ok⟩⟩
  · intro n
    exact ⟨(ok n).1, Nat.le_trans (Nat.le_add_right _ _) (ok n).2.2⟩
  · intro n
    exact ⟨Nat.le_trans (Nat.le_add_left _ _) (ok n).2.1,
      Nat.le_trans (Nat.le_add_left _ _) (ok n).2.2⟩

/-- Retain one log cell per variable read through the end of a sequence.
Use this model only for the call-free examples below. -/
def logReads : SourceCharges Storage where
  literal _ := CResource.zero
  variableAt _ _ := ⟨⟨fun _ => 1⟩, ⟨fun _ => 1⟩⟩
  address _ _ := CResource.zero
  unary _ _ _ := CResource.zero
  binary _ _ _ _ := CResource.zero
  conversion _ := CResource.zero
  pointerAdd _ _ := CResource.zero
  load _ := CResource.zero
  index _ _ _ := CResource.zero
  field _ _ _ := CResource.zero
  invoke _ _ := CResource.zero
  dispatch := CResource.zero
  store _ := CResource.zero
  returning _ := CResource.zero
  reserve _ _ := CResource.zero
  copyPrefix _ _ _ := CResource.zero
  release _ := CResource.zero

open Examples.NativeAdmission
open Examples.NativeHeap (element)

abbrev oneCell := (ScopedDraft.empty slots).limiting logReads storageLaw
  ⟨⟨fun _ => 1⟩, ⟨fun _ => 2⟩⟩

/-- Isolate the peak check by allowing both retained cells. -/
theorem overlap :
    ResourceProof oneCell count.term.expr ∧ ResourceProof oneCell reply.term.expr ∧
    ¬ SequenceProof oneCell count.term.expr none reply.term.expr none := by
  refine ⟨.derive trivial ⟨trivial, fun _ => ⟨Nat.le_refl 1, Nat.le_succ 1⟩⟩,
    .derive trivial ⟨trivial, fun _ => ⟨Nat.le_refl 1, Nat.le_succ 1⟩⟩, ?_⟩
  intro both
  exact (by decide : ¬ 2 ≤ 1) (both.additional.2 0).1

open Examples.NativeResize

def logLimit (n : Nat → Nat) : Storage := ⟨⟨n⟩, ⟨n⟩⟩

abbrev logged (ctx : ScopedDraft slots) (cap : Nat) :=
  ctx.limiting logReads storageLaw (logLimit (fun _ => cap))

/-- The guard may read both inputs. On a grant the count is read again. -/
theorem fresh_iff (cap : Nat) :
    Heap.PreparedFresh (logged (Heap.freshLimits slots) cap) check decision element count
      response requested id ↔ 3 ≤ cap := by
  constructor
  · exact fun h => (h.additional.2 0).1
  · intro ok
    exact admission.prepareFresh _ count requested id fresh.fits fresh.accepted
      ⟨fresh.additional, fun _ => ⟨ok,ok⟩⟩

/-- Resize also reads the original pointer. Its old count is a literal. -/
theorem resize_iff (cap : Nat) :
    Heap.PreparedResize (logged (Heap.resizeLimits slots) cap) check decision base old element count
      response requested id ↔ 4 ≤ cap := by
  constructor
  · exact fun h => (h.additional.2 0).1
  · intro ok
    exact admission.prepareResize _ base old count resize.possible requested id resize.fits
      resize.separate resize.accepted ⟨resize.additional, fun _ => ⟨ok,ok⟩⟩

theorem release_iff (cap : Nat) :
    Heap.PreparedRelease (logged constant cap) base ↔ 1 ≤ cap := by
  constructor
  · exact fun h => (h.additional.2 0).1
  · intro ok
    exact Heap.prepareRelease _ base release.accepted ⟨release.additional, fun _ => ⟨ok,ok⟩⟩

/-- Each of the three counterexamples formerly delivered a statement
with a zero-cell allowance. They now fail before lowering. -/
theorem zero_rejected :
    ¬ Heap.PreparedFresh (logged (Heap.freshLimits slots) 0) check decision element count
        response requested id ∧
    ¬ Heap.PreparedResize (logged (Heap.resizeLimits slots) 0) check decision base old element count
        response requested id ∧
    ¬ Heap.PreparedRelease (logged constant 0) base := by
  rw [fresh_iff,resize_iff,release_iff]
  decide

/-- A second model retains one log cell per reserved element, copied byte
and release. It ignores reads. Capacities use the caller's size measure. -/
def logHeap : SourceCharges Storage := {logReads with
  variableAt := fun _ _ => CResource.zero
  reserve := fun _ cells => logLimit cells
  copyPrefix := fun _ _ bytes => logLimit bytes
  release := fun _ => logLimit (fun _ => 1)}

abbrev both (reads : Nat) (limit : Nat → Nat) :=
  (logged (Heap.resizeLimits slots) reads).limiting logHeap storageLaw (logLimit limit)

/-- With a U16 destination every n-element grant needs a uniform price
for at most 2n copied bytes. Adding a heap limit preserves the read cap. -/
theorem both_iff (reads : Nat) (limit : Nat → Nat) :
    Heap.PreparedResize (both reads limit) check decision base old element count response requested id ↔
      4 ≤ reads ∧ ∀ n, n + 2*n + 1 ≤ limit n := by
  constructor
  · intro h
    refine ⟨(h.additional.1.2 0).1, fun n => ?_⟩
    have bound := (h.additional.2 n).2
    change 0 + max (0 + (0 + (0 + (n + (n*2 + 1))))) 0 ≤ limit n at bound
    omega
  · rintro ⟨ok,fits⟩
    refine admission.prepareResize _ base old count resize.possible requested id resize.fits
      resize.separate resize.accepted ⟨((resize_iff reads).mpr ok).additional, fun n => ?_⟩
    have h := fits n
    change max 0 (0 + max (max 0 (0 + max 0 (0 + max 0 (0 + max n (n + max (n*2) (n*2 + 1)))))) 0) ≤
        limit n ∧ 0 + max (0 + (0 + (0 + (n + (n*2 + 1))))) 0 ≤ limit n
    omega

end TestStorageComposition
