import Examples.SourceRecord
import Tests.TestLibcPair
import Tests.TestConsumeRecord

/-! The resource counts each dereference (including a destination)
and dispatch. Prices come from all the original expression operands. -/
namespace Tests.ProcedurePublication
open LeanC LeanC.MemoryLibrary LeanC.LibcLimits LeanC.CResource
open LeanC.RecordClient (procedure activation)
open LeanC.ConsumeRecord (remaining)
open Examples.CopyIndex (countLaw)
open Examples.SourceRecord
open Tests.ArgumentBinding Tests.ConsumeRecord

private theorem loop (a : ExactCount) (n : Nat) :
    (IterationCost.remaining seqCombine ⟨0⟩ a ⟨0⟩ n).val = n*a.val := by
  induction n with
  | zero => exact (Nat.zero_mul _).symm
  | succ n ih =>
    rw [IterationCost.remaining,Nat.succ_mul]
    change 0+(a.val+(0+_)) = _
    rw [ih,Nat.zero_add,Nat.zero_add,Nat.add_comm]

private theorem probe (n : Nat) : (BoundedScan.charges MoveDirection.expr n loads).val = 0 :=
  (counted _ _).trans (Nat.mul_zero n)

private theorem search (n : Nat) : (Traversal.search.price n loads).val = n :=
  (counted Traversal.search.expr n).trans (Nat.mul_one n)

theorem fillPrice (n : Nat) : (MemoryWriter.fill.price n loads).val = n := by
  change 0+(IterationCost.remaining seqCombine ⟨0⟩ (⟨1⟩ : ExactCount) ⟨0⟩ n).val+0 = n
  rw [loop,Nat.zero_add,Nat.add_zero]
  exact Nat.mul_one _

private theorem move (n : Nat) : (MemoryWriter.move.price n loads).val = n*2 := by
  let transfer := (IterationCost.remaining seqCombine ⟨0⟩ (⟨2⟩ : ExactCount) ⟨0⟩ n).val
  change (BoundedScan.charges MoveDirection.expr n loads).val +
    max (0+transfer) (0+transfer)+0 = n*2
  unfold transfer
  rw [probe,loop]
  simp

theorem miss (n : Nat) : (activation (n := n) none loads).val = n+1 := by
  change 0+(0+(0+((Traversal.search.price n loads).val+1)))+(0+max 0 0)+0 = _
  rw [search]
  omega

theorem hit {n : Nat} (i : Fin n) : (activation (some i) loads).val = 3*n+2-i.val := by
  let use := fun x : Nat => 0+(0+(0+(x+1)))
  change use (Traversal.search.price n loads).val +
    (0+max 0 ((BoundedScan.charges MoveDirection.expr n loads).val +
      (0+((use (MemoryWriter.move.price (remaining i) loads).val+0) +
        (0+use (MemoryWriter.fill.price (i.val+1) loads).val)))))+0 = _
  unfold use
  rw [search,probe,move,fillPrice]
  unfold remaining
  omega

theorem price_iff (n cap : Nat) :
    (procedure.price n loads).val ≤ cap ↔ (if n = 0 then 1 else 3*n+2) ≤ cap := by
  have rule := Alternatives.price_iff loads (Alternatives.search n) activation countLaw
    (fun _ _ _ x y => Nat.max_le.mpr ⟨x,y⟩) ⟨cap⟩
  change _ ↔ ∀ i : Option (Fin n), (activation i loads).val ≤ cap at rule
  refine rule.trans ?_
  constructor
  · intro all
    cases n with
    | zero => exact Nat.le_trans (Nat.le_of_eq (miss 0).symm) (all none)
    | succ n =>
      have bound := all (some 0)
      rw [hit] at bound
      exact bound
  · rintro bound (_|i)
    · rw [miss]; split at bound <;> omega
    · rw [hit]
      have := i.isLt
      split at bound <;> omega

theorem exactPrice (n : Nat) :
    (procedure.price n loads).val = if n = 0 then 1 else 3*n+2 :=
  Nat.le_antisymm ((price_iff n _).mpr (Nat.le_refl _)) ((price_iff n _).mp (Nat.le_refl _))

theorem callPrice (n : Nat) :
    (charge n loads).val = (if n = 0 then 1 else 3*n+2)+1 := by
  change 0+(0+(0+((procedure.price n loads).val+1))) = _
  rw [exactPrice]
  omega

/-- The first return is two. Pricing the second at three would reject
this caller. Pricing a miss alone would admit a caller that cannot pay. -/
theorem pair (cap : Nat) : Ready loads countLaw ⟨cap⟩ original 0 allBytes 7 3 ↔ 21 ≤ cap := by
  have paid (n : Nat) := callPrice n
  have a : (charge 3 loads).val = 12 := paid 3
  have b : (charge 2 loads).val = 9 := paid 2
  have size : ConsumeRecord.length (LibcScan.memchr allBytes 7) = 2 := by decide +kernel
  constructor
  · intro ok
    have bound := ok.joint
    rw [size] at bound
    change (charge 3 loads).val + (charge 2 loads).val ≤ cap at bound
    omega
  · intro ok
    constructor
    · apply (accepted loads countLaw _ entire (by decide)).mpr
      change (charge 3 loads).val ≤ cap
      omega
    · rw [size]
      apply (accepted loads countLaw _ frontSlice (by decide)).mpr
      change (charge 2 loads).val ≤ cap
      omega
    · rw [size]
      change (charge 3 loads).val + (charge 2 loads).val ≤ cap
      omega

example : ¬ Ready loads countLaw ⟨20⟩ original 0 allBytes 7 3 :=
  fun bad => (by decide : ¬ 21 ≤ 20) ((pair 20).mp bad)

example : ¬ Accepted loads countLaw ⟨5⟩ original 0 42 3 := by
  rw [accepted loads countLaw _ entire (by decide)]
  change ¬ (charge 3 loads).val ≤ 5
  rw [callPrice]
  decide

/-- Every post-state supplies a valid prefix at the returned length.
This arbitrary-size admission uses the first call's contract alone. -/
theorem allSizes {h : CHeap Native.Heap.scalarTarget} {dn c d : Int} {start n : Nat}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,dn⟩} {w : Native.Heap.Contents}
    {xs : LibcScan.Bytes n} (ok : Native.Heap.ValidContents h w) (s : LibcDifference.Slice w ref start xs)
    (a : Clight.IntegerModel.InRange .s32 c) (b : Clight.IntegerModel.InRange .s32 d) :
    Ready loads countLaw ⟨6*n+6⟩ ref start xs c d := by
  have contract := consumerContract ref start xs
  obtain ⟨r,actual,eq,init⟩ := contract.covers c w ⟨ok,s,a⟩
  have post : ConsumeRecord.Post w ref start xs c (ConsumeRecord.length (LibcScan.memchr xs c)) r.final := by
    have p := contract.ensures r actual
    change ConsumeRecord.Post r.initial ref start xs r.input r.result r.final at p
    rw [init,eq] at p
    exact p.count_eq ▸ p
  have cost (m : Nat) : (charge m loads).val ≤ 3*m+3 := by rw [callPrice]; split <;> omega
  have joint : (charge n loads).val +
      (charge (ConsumeRecord.length (LibcScan.memchr xs c)) loads).val ≤ 6*n+6 := by
    have := length_le (LibcScan.memchr xs c)
    have := Nat.add_le_add (cost n) (cost (ConsumeRecord.length (LibcScan.memchr xs c)))
    omega
  exact ⟨(accepted loads countLaw _ s a).mpr (Nat.le_trans (Nat.le_add_right _ _) joint),
    (accepted loads countLaw _ (nextSlice post) b).mpr (Nat.le_trans (Nat.le_add_left _ _) joint),
    joint⟩

/-- Branching costs one decision in this model, while publishing the
same two possibilities must preserve their maximum. -/
example : let a : StepCost := ⟨fun _ => 7⟩
          let b : StepCost := ⟨fun _ => 4⟩
          (merge a b).val 0 = 7 ∧ (branchCombine a b).val 0 = 8 := ⟨rfl,rfl⟩

end Tests.ProcedurePublication
