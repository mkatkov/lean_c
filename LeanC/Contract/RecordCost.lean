import LeanC.Contract.ByteIteration
import LeanC.Contract.ConsumeRecord

/-! Source cost of searching, then compacting and clearing on a hit.
One slot retains the cut across the two loops. This is a body cost.
The enclosing activation supplies arguments and the final return. -/
namespace LeanC.RecordCost
open LeanC.BoundedScan LeanC.LibcMemchr LeanC.LibcScan
open LeanC.ByteTransfer LeanC.ConsumeRecord LeanC.CResource
open LeanC.CExpr (Usage)

abbrev moveWork := IterationCost.work (ByteOffset.dst false) (ByteOffset.src false)
abbrev moveCells := IterationCost.cells (ByteOffset.dst false) (ByteOffset.src false)
abbrev clearWork := IterationCost.work fillDst needle.expr
abbrev clearCells := IterationCost.cells fillDst needle.expr

/-- The two extents partition the original slice. Each cleared byte
costs at most one moved byte, so the joint bound needs just one pass
at the larger rate and the fixed overhead of the other pass. -/
def writesWork : StepCost := seqCombine moveWork ⟨fun _ => clearWork.val 0⟩
def writesCells : CellCost := seqCombine moveCells clearCells

theorem writes_bound {a b n : Nat} (fits : a+b ≤ n) :
    moveWork.val a + clearWork.val b ≤ writesWork.val n ∧
    max (moveCells.val a) (clearCells.val b) ≤ writesCells.val n := by
  change _ ≤ moveWork.val n + clearWork.val 0 ∧ _ ≤ max (moveCells.val n) (clearCells.val n)
  simp only [moveWork,moveCells,clearWork,clearCells,IterationCost.work_eq,IterationCost.cells_eq]
  constructor
  · change 2 + a * 11 + (2 + b * 9) ≤ 2 + n * 11 + (2 + 0 * 9)
    omega
  · change max (1 + if a = 0 then 0 else 0) (1 + if b = 0 then 0 else 0) ≤
      max (1 + if n = 0 then 0 else 0) (1 + if n = 0 then 0 else 0)
    simp

def work : StepCost := seqCombine (scanWork probeExpr) (branchCombine writesWork zero)
def cells : CellCost :=
  ⟨fun n => (seqCombine (scanCells probeExpr) (branchCombine writesCells zero)).val n + 1⟩

theorem bound (n : Nat) : work.val n ≤ 8 + n * 21 ∧ cells.val n ≤ 2 := by
  obtain ⟨t,m⟩ := LibcMemchr.bounds n
  change (scanWork probeExpr).val n + (max (moveWork.val n + clearWork.val 0) 0 + 1) ≤ _ ∧
    max ((scanCells probeExpr).val n) (max (max (moveCells.val n) (clearCells.val n)) 0) + 1 ≤ _
  simp only [moveWork,clearWork,moveCells,clearCells,IterationCost.work_eq,IterationCost.cells_eq]
  change (scanWork probeExpr).val n + (max (2 + n * 11 + (2 + 0 * 9)) 0 + 1) ≤ _ ∧
    max ((scanCells probeExpr).val n)
      (max (max (1 + if n = 0 then 0 else 0) (1 + if n = 0 then 0 else 0)) 0) + 1 ≤ _
  simp only [ite_self]
  omega

theorem complexity : SourceRequirement.complexity (TimeComplexity_poly 1)
    MemoryComplexity_O1 work cells := by
  refine ⟨⟨29,0,fun n _ => ?_⟩,BigO.const_le_one _ (K := 2) (fun n => (bound n).2)⟩
  change work.val n ≤ 29 * max (n ^ 1) 1
  rw [Nat.pow_one]
  have := (bound n).1
  omega

variable {n : Nat} {p : Fin n → Option Unit} {r : Option (Fin n × Unit)} {tr : List Nat}

/-- Only the selected branch contributes. On a miss there are no
cursor initializations for either writing loop. -/
def writesUsage : Option (Fin n) → Usage
  | none => Usage.exactCost 0 0
  | some i =>
    (IterationCost.usage (ByteOffset.dst false) (ByteOffset.src false) (remaining i)).seq
      (IterationCost.usage fillDst needle.expr (i.val+1))

theorem writes_fit (result : Option (Fin n)) :
    (writesUsage result).Fits (writesWork.val n) (writesCells.val n) := by
  cases result with
  | none => exact (Usage.exact_fits 0 0).relax (Nat.zero_le _) (Nat.zero_le _)
  | some i =>
    have h := writes_bound (Nat.le_of_eq (partition i))
    exact ((IterationCost.usage_fits _ _ _).seq (IterationCost.usage_fits _ _ _)).relax h.1 h.2

def usage (r : Option (Fin n × Unit)) (tr : List Nat) : Usage := fun t m =>
  ∃ s, ((scanUsage probeExpr r tr).seq (Usage.unit.seq (writesUsage (r.map Prod.fst)))) t s ∧
    m = s+1

theorem usage_fits (v : Visits p 0 r tr) :
    (usage r tr).Fits (work.val n) (cells.val n) := by
  have h := (scan_fits probeExpr v).seq ((Usage.exact_fits 1 0).seq (writes_fit (r.map Prod.fst)))
  obtain ⟨t,m,run⟩ := h.1
  refine ⟨⟨t,m+1,m,run,rfl⟩,?_⟩
  rintro _ _ ⟨_,path,rfl⟩
  obtain ⟨t',m'⟩ := h.2 path
  change _ ≤ (scanWork probeExpr).val n + (max (writesWork.val n) 0 + 1) ∧
    _ ≤ max ((scanCells probeExpr).val n) (max (writesCells.val n) 0) + 1
  omega

theorem fits (xs : Bytes n) (c : Int) :
    let r := scan (matchByte xs c) 0
    (usage r (List.range (stop r))).Fits (8 + n * 21) 2 :=
  (usage_fits (complete (matchByte xs c))).relax (bound n).1 (bound n).2

end LeanC.RecordCost
