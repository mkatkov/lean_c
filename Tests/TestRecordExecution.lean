import LeanC.Contract.RecordExecution
import Tests.TestByteIteration
import Tests.TestConsumeRecord
import Tests.TestLibcLimits

namespace Tests.RecordExecution
open LeanC LeanC.LibcScan LeanC.ByteTransfer LeanC.ConsumeRecord
open Tests.ByteIteration Tests.ArgumentBinding Tests.ConsumeRecord
open Examples.CopyIndex (countLaw)
open LeanC.LibcLimits (loads)
open LeanC.LibcMemchr (probeExpr needle growth bounds)

theorem linearAdmitted (n : Nat) : Admitted (linear LibcBuffer.scope) n := by
  refine ⟨⟨fun _ => .derive ?_,⟨trivial,growth⟩,trivial⟩,fun _ => admitted false _,
    fun _ => fillPaid _,⟨trivial,RecordCost.complexity⟩,fun _ => trivial⟩
  exact ⟨trivial,BigO.trans (BigO.const_le_one _ (K := 7) (fun _ => Nat.le_refl _))
    (bigO_one_le_poly 1),BigO.const_le_one _ (K := 0) (fun _ => Nat.le_refl _)⟩

/-- This extension prices every dereference node, including one on
the left of an assignment. It counts the destination of a write-only clear. -/
private theorem assignmentLoads {scope : List Type}
    {α β : Type} [IsCType α] [IsCType β]
    (dst : CExpr (ScopedDraft scope) α) (src : CExpr (ScopedDraft scope) β) (k : Nat) :
    (IterationCost.charges dst src k loads).val =
      k * (dst.operationCharges (storeRhs src) loads).val := by
  let a := dst.operationCharges (storeRhs src) loads
  let rest := IterationCost.remaining CResource.seqCombine (IterationCost.guard loads) a
    (IterationCost.advance loads)
  change 0 + (rest k).val = k * a.val
  rw [Nat.zero_add]
  induction k with
  | zero => rw [Nat.zero_mul]; rfl
  | succ k ih =>
    change 0 + (a.val + (0 + (rest k).val)) = (k+1)*a.val
    rw [ih,Nat.succ_mul]
    simp [Nat.add_comm]

private theorem scanLoads (n : Nat) : (BoundedScan.charges probeExpr n loads).val = n := by
  rw [LibcLimits.counted]
  exact Nat.mul_one _

theorem price {n : Nat} (cut : Option (Fin n)) :
    (charges cut loads).val = match cut with
      | none => n
      | some i => n + n + remaining i := by
  cases cut with
  | none => exact scanLoads _
  | some i =>
    change (BoundedScan.charges probeExpr n loads).val + max
      ((IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false) (remaining i) loads).val +
       (IterationCost.charges fillDst needle.expr (i.val+1) loads).val) 0 = n + n + remaining i
    rw [scanLoads,assignmentLoads,assignmentLoads]
    change n + max (remaining i * 2 + (i.val+1) * 1) 0 = _
    have := partition i
    omega

def limited (n t m cap : Nat) :=
  ((linear LibcBuffer.scope).requiring (fun w s => w.val n ≤ t ∧ s.val n ≤ m)).limiting
    loads countLaw ⟨cap⟩

private theorem budget (n : Nat) : RecordCost.work.val n = 8 + n * 21 ∧ RecordCost.cells.val n = 2 := by
  refine ⟨?_,Nat.le_antisymm (RecordCost.bound n).2 ?_⟩
  · change (BoundedScan.scanWork probeExpr).val n +
      (max ((IterationCost.work (ByteOffset.dst false) (ByteOffset.src false)).val n +
        (IterationCost.work fillDst needle.expr).val 0) 0 + 1) = _
    rw [LibcLimits.exact_work,IterationCost.work_eq,IterationCost.work_eq]
    change 3+n*10+(max (2+n*11+(2+0*9)) 0 + 1) = _
    omega
  · exact Nat.succ_le_succ (Nat.le_trans (Nat.le_add_right 1 _) (Nat.le_max_left _ _))

/-- These thresholds characterize admission under the compositional
bounds. The longest scan and the longest move need not occur together. -/
theorem admission_iff (n t m cap : Nat) :
    Admitted (limited n t m cap) n ↔ 8 + n * 21 ≤ t ∧ 2 ≤ m ∧ n + n + (n-1) ≤ cap := by
  obtain ⟨work,cells⟩ := budget n
  constructor
  · intro h
    have pair : RecordCost.work.val n ≤ t ∧ RecordCost.cells.val n ≤ m := h.accepted.2
    rw [work,cells] at pair
    refine ⟨pair.1,pair.2,?_⟩
    by_cases pos : 0 < n
    · have worst : (charges (some ⟨0,pos⟩) loads).val ≤ cap := (h.additional (some ⟨0,pos⟩)).2
      rw [price] at worst
      exact worst
    · omega
  · rintro ⟨time,space,limit⟩
    have old := linearAdmitted n
    refine ⟨?_,?_,?_,⟨old.accepted,by rwa [work],by rwa [cells]⟩,?_⟩
    · refine ⟨fun pos => .derive ⟨(old.search.body pos).accepted,?_,Nat.zero_le _⟩
        ⟨trivial,?_⟩,⟨old.search.accepted,?_,Nat.le_trans (bounds n).2 (by omega)⟩,⟨trivial,?_⟩⟩
      · change 7 ≤ t; omega
      · change 1 ≤ cap; omega
      · exact Nat.le_trans (bounds n).1 (by omega)
      · change (BoundedScan.charges probeExpr n loads).val ≤ cap
        rw [scanLoads]; omega
    · intro i
      have := partition i
      refine ⟨fun pos => .derive ⟨((old.move i).body pos).accepted,?_,Nat.zero_le _⟩
        ⟨trivial,?_⟩,⟨(old.move i).accepted,?_,?_⟩,⟨trivial,?_⟩⟩
      · change 9 ≤ t; omega
      · change 2 ≤ cap; omega
      · rw [IterationCost.work_eq]
        change 2+n*11 ≤ t; omega
      · rw [IterationCost.cells_eq]
        change 1+(if n = 0 then 0 else 0) ≤ m; simp; omega
      · change (IterationCost.charges (ByteOffset.dst false) (ByteOffset.src false) (remaining i) loads).val ≤ cap
        rw [assignmentLoads]
        change remaining i * 2 ≤ cap; omega
    · intro i
      refine ⟨fun pos => .derive ⟨((old.clear i).body pos).accepted,?_,Nat.zero_le _⟩
        ⟨trivial,?_⟩,⟨(old.clear i).accepted,?_,?_⟩,⟨trivial,?_⟩⟩
      · change 7 ≤ t; omega
      · change 1 ≤ cap; omega
      · rw [IterationCost.work_eq]
        change 2+n*9 ≤ t; omega
      · rw [IterationCost.cells_eq]
        change 1+(if n = 0 then 0 else 0) ≤ m; simp; omega
      · change (IterationCost.charges fillDst needle.expr (i.val+1) loads).val ≤ cap
        rw [assignmentLoads]
        change (i.val+1) * 1 ≤ cap; omega
    · intro cut
      refine ⟨trivial,?_⟩
      change (charges cut loads).val ≤ cap
      cases cut with
      | none => rw [price]; change n ≤ cap; omega
      | some i =>
        rw [price]; change n + n + remaining i ≤ cap
        have := partition i
        omega

theorem paid : Admitted (limited 3 71 2 8) 3 :=
  (admission_iff ..).mpr (by decide)

theorem oneShort :
    ¬ Admitted (limited 3 70 2 8) 3 ∧ ¬ Admitted (limited 3 71 1 8) 3 ∧
    ¬ Admitted (limited 3 71 2 7) 3 := by
  simp only [admission_iff]
  decide

def hitLog : History := ([0],[((original.id,0),3),((original.id,1),3),((original.id,2),0)])

/-- The suffix occupies cells 1 and 2 and the destination occupies 0 and 1. -/
theorem overlap :
    ¬ Disjoint original 0 original 1 2 ∧
    runs original 0 allBytes ⟨7,data,2,compacted,hitLog⟩ := by
  refine ⟨by unfold Disjoint; decide,(runs_iff paid _).mpr
    ⟨⟨valid,entire,by decide⟩,prefixRemoved,?_⟩⟩
  change hitLog = (List.range (LibcMemchr.endOfReads (memchr allBytes 7)),
    trace original 0 allBytes (memchr allBytes 7))
  rw [show memchr allBytes 7 = some 0 by decide +kernel]
  rfl

theorem hitCost :
    (RecordCost.usage (BoundedScan.scan (matchByte allBytes 7) 0) [0]).Fits 71 2 ∧
    (charges (memchr allBytes 7) loads).val ≤ 8 := by
  obtain ⟨standard,extra,path⟩ := costs paid overlap.2
  exact ⟨path.relax standard.2.1 standard.2.2,extra.2⟩

theorem unchanged : runs original 0 allBytes ⟨42,data,3,data,([0,1,2],[])⟩ := by
  refine (runs_iff paid _).mpr ⟨⟨valid,entire,by decide⟩,absent,?_⟩
  change ([0,1,2],[]) = (List.range (LibcMemchr.endOfReads (memchr allBytes 42)),
    trace original 0 allBytes (memchr allBytes 42))
  rw [show memchr allBytes 42 = none by decide +kernel]
  rfl

theorem emptyAtEnd :
    runs original 3 (n := 0) Fin.elim0 ⟨7,data,0,data,([],[])⟩ := by
  have allowed := (admission_iff 0 8 2 0).mpr (by decide)
  refine (runs_iff allowed _).mpr ⟨⟨valid,emptySlice,by decide⟩,Tests.ConsumeRecord.empty,?_⟩
  change ([],[]) = (List.range (LibcMemchr.endOfReads (memchr (n := 0) Fin.elim0 7)),
    trace original 3 Fin.elim0 (memchr (n := 0) Fin.elim0 7))
  rw [show memchr (n := 0) Fin.elim0 7 = none by decide +kernel]
  rfl

theorem extraRead :
    ¬ runs original 0 allBytes ⟨7,data,2,compacted,([0,1],hitLog.2)⟩ := by
  intro run
  have bad : [0,1] = List.range (LibcMemchr.endOfReads (memchr allBytes 7)) :=
    congrArg Prod.fst ((runs_iff paid _).mp run).2.2
  rw [show memchr allBytes 7 = some 0 by decide +kernel] at bad
  exact (by decide : [0,1] ≠ [0]) bad

theorem staleState :
    ¬ runs original 0 allBytes ⟨7,data,2,(clearPlan entire 0 data).final,hitLog⟩ :=
  fun run => staleClearRejected ((holds paid original 0 allBytes).ensures _ run)

end Tests.RecordExecution
