import LeanC.Contract.RecordClient

/-! The prices at each call site come from the admitted providers.
They hold for each selected length as well as the caller's input length. -/
namespace LeanC.RecordClient
open LeanC.BoundedScan LeanC.ByteTransfer LeanC.LibcMemchr

private theorem scan {s : List Type} (e : CExpr (ScopedDraft s) CInt32Type)
    (k : Nat) (rate : ∀ n, (iterWork e).val n = k ∧ (iterCells e).val n = 0) (n : Nat) :
    (scanWork e).val n = 3+n*k ∧ (scanCells e).val n = 1 := by
  have t (j : Nat) : forNTimeAux j (fun _ => iterWork e) n = j*k := by
    induction j with
    | zero => exact (Nat.zero_mul _).symm
    | succ j ih => rw [forNTimeAux,ih,Nat.succ_mul,(rate n).1]
  have m := forNMemAux_le (body := fun _ => iterCells e) (K := 0)
    (fun _ i => Nat.le_of_eq (rate i).2) n n
  exact ⟨congrArg (3+·) (t n),congrArg (1+·) (Nat.eq_zero_of_le_zero m)⟩

theorem locate_cost (n : Nat) : (scanWork MoveDirection.expr).val n = 3+n*8 ∧
    (scanCells MoveDirection.expr).val n = 1 := scan MoveDirection.expr 8 (fun _ => ⟨rfl,rfl⟩) n

theorem search_cost (n : Nat) :
    (searchCall.resource CExpr.work).val n = 8+n*10 ∧
    (searchCall.resource CExpr.scratch).val n = 4 := by
  change 1+(1+(1+((scanWork probeExpr).val n+1+1))) = _ ∧
    max 0 (max 0 (max 0 ((scanCells probeExpr).val n+0+3))) = _
  obtain ⟨t,m⟩ := scan probeExpr 10 charge n
  rw [t,m]
  omega

theorem move_cost (n : Nat) :
    (moveCall.resource CExpr.work).val n = 11+n*25 ∧
    (moveCall.resource CExpr.scratch).val n = 5 := by
  change 1+(1+(1+((MoveDirection.work.val n+1)+1))) = _ ∧
    max 0 (max 0 (max 0 (MoveDirection.cells.val n+3))) = _
  open MoveDirection in
    change 1+(1+(1+(((scanWork MoveDirection.expr).val n +
      (max ((copyWork true).val n) ((copyWork false).val n) + 1)+1)+1))) = _ ∧
      max 0 (max 0 (max 0 (max ((scanCells MoveDirection.expr).val n)
        (max ((copyCells true).val n) ((copyCells false).val n)) + 1+3))) = _
  rw [(locate_cost n).1,(locate_cost n).2]
  simp only [MoveDirection.copyWork,MoveDirection.copyCells,IterationCost.work_eq,IterationCost.cells_eq]
  change 1+(1+(1+((3+n*8+(max (2+n*17) (2+n*11) + 1)+1)+1))) = _ ∧
    max 0 (max 0 (max 0 (max 1 (max (1+if n = 0 then 0 else 0)
      (1+if n = 0 then 0 else 0)) + 1+3))) = _
  simp only [ite_self]
  omega

theorem fill_cost (n : Nat) :
    (fillCall.resource CExpr.work).val n = 7+n*9 ∧
    (fillCall.resource CExpr.scratch).val n = 4 := by
  change 1+(1+(1+(((IterationCost.work fillDst needle.expr).val n+1)+1))) = _ ∧
    max 0 (max 0 (max 0 ((IterationCost.cells fillDst needle.expr).val n+3))) = _
  rw [IterationCost.work_eq, IterationCost.cells_eq]
  change 1+(1+(1+((2+n*9+1)+1))) = _ ∧
    max 0 (max 0 (max 0 (1+(if n = 0 then 0 else 0)+3))) = _
  simp only [ite_self]
  omega

theorem block_cost (n : Nat) : blockWork.val n = 59+n*52 ∧ blockCells.val n = 10 := by
  change (searchCall.resource CExpr.work).val n + (2+(max 3 ((scanWork MoveDirection.expr).val n +
    (14+(((moveCall.resource CExpr.work).val n+3)+(10+(fillCall.resource CExpr.work).val n))))+1)) = _ ∧
    max ((searchCall.resource CExpr.scratch).val n)
      (max 0 (max 0 (max ((scanCells MoveDirection.expr).val n)
        (max 0 (max (max ((moveCall.resource CExpr.scratch).val n) 0)
          (max 0 ((fillCall.resource CExpr.scratch).val n))))))) + 5 = _
  rw [(search_cost n).1,(search_cost n).2,(locate_cost n).1,(locate_cost n).2,
    (move_cost n).1,(move_cost n).2,(fill_cost n).1,(fill_cost n).2]
  omega

theorem cost (n : Nat) : work.val n = 60+n*52 ∧ cells.val n = 13 := by
  change blockWork.val n + 1 = _ ∧ blockCells.val n + 3 = _
  rw [(block_cost n).1,(block_cost n).2]
  omega

def requirement := SourceRequirement.complexity (TimeComplexity_poly 1) MemoryComplexity_O1
def context (_ : Nat) := (ScopedDraft.empty scope).requiring requirement

private theorem linear {t : StepCost} {m : CellCost} {a b c : Nat}
    (h : ∀ n, t.val n = a+n*b ∧ m.val n = c) : requirement t m := by
  refine ⟨⟨a+b,0,fun n _ => ?_⟩,BigO.const_le_one _ (K := c) (fun n => Nat.le_of_eq (h n).2)⟩
  change t.val n ≤ (a+b) * max (n ^ 1) 1
  rw [(h n).1,Nat.pow_one,Nat.add_mul,Nat.mul_comm n b]
  exact Nat.add_le_add (Nat.le_mul_of_pos_right _ (by omega))
    (Nat.mul_le_mul_left _ (Nat.le_max_left _ _))

private theorem fixed {t : StepCost} {m : CellCost}
    (h : ∀ n, t.val n = t.val 0 ∧ m.val n = m.val 0) : requirement t m := by
  exact linear (a := t.val 0) (b := 0) (c := m.val 0) (by simpa using h)

theorem complexity : requirement work cells := linear cost

theorem ready : Ready context := by
  intro n
  refine ⟨.derive ⟨trivial,linear search_cost⟩ trivial,?_,fun _ => ⟨fun _ => ?_,
    ⟨trivial,linear locate_cost⟩,trivial⟩,fun _ => ⟨?_,?_,?_⟩,
    fun _ => .derive ⟨trivial,linear move_cost⟩ trivial,fun _ => ⟨?_,?_,?_⟩,
    fun _ => .derive ⟨trivial,linear fill_cost⟩ trivial,?_,trivial,fun _ => trivial,
    fun _ => trivial,⟨⟨trivial,linear block_cost⟩,⟨trivial,complexity⟩⟩,
    fun _ => ⟨trivial,trivial⟩⟩
  all_goals exact CExpr.ResourceProof.derive ⟨trivial,fixed (fun _ => ⟨rfl,rfl⟩)⟩ trivial

end LeanC.RecordClient
