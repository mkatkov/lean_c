import LeanC.Contract.RecordSetup
import Tests.TestRecordExecution

namespace Tests.RecordSetup
open LeanC LeanC.RecordSetup LeanC.CResource
open Tests.ByteIteration Tests.ArgumentBinding Tests.ConsumeRecord
open Examples.CopyIndex (countLaw)

private theorem constant {α : Type} [IsCType α] {lhs rhs : CExpr (ScopedDraft RecordSetup.scope) α}
    (time : ∀ n, (IterationCost.bodyWork lhs rhs).val n = (IterationCost.bodyWork lhs rhs).val 0)
    (space : ∀ n, (IterationCost.bodyCells lhs rhs).val n = 0) :
    CExpr.ResourceProof (linear RecordSetup.scope) lhs (storeRhs rhs) :=
  .derive ⟨trivial,BigO.trans (BigO.const_le_one _ (fun n => Nat.le_of_eq (time n)))
    (bigO_one_le_poly 1),BigO.const_le_one _ (fun n => Nat.le_of_eq (space n))⟩

theorem linearAdmitted (n : Nat) : Admitted (linear LibcBuffer.scope) n := by
  refine ⟨RecordExecution.linearAdmitted _,fun _ => ⟨?_,?_,?_⟩,fun _ => ⟨?_,?_,?_⟩,?_,
    ⟨trivial,complexity⟩,fun _ => trivial⟩
  all_goals exact constant (fun _ => rfl) (fun _ => rfl)

/-- Count references to variables in the setup scope only. Repricing
the search or the move as six-slot expressions would change this number. -/
def setupPrices : SourceCharges ExactCount :=
  { LibcLimits.loads with
    load := fun _ => ⟨0⟩
    variableAt := fun slots _ => ⟨if slots.length = 6 then 1 else 0⟩ }

def limited (t m cap : Nat) :=
  ((ScopedDraft.empty LibcBuffer.scope).requiring (fun w s => w.val 3 ≤ t ∧ s.val 3 ≤ m)).limiting
    setupPrices countLaw ⟨cap⟩

theorem scopePrices :
    (charges (n := 3) none setupPrices).val = 2 ∧
    (∀ i : Fin 3, (charges (some i) setupPrices).val = 14) ∧
    (∀ cut : Option (Fin 3), (ConsumeRecord.charges cut setupPrices).val = 0) := by
  refine ⟨rfl,by decide +kernel,?_⟩
  rintro (_|i)
  · rfl
  · exact (by decide +kernel : ∀ j : Fin 3, (ConsumeRecord.charges (some j) setupPrices).val = 0) i

private theorem loops (t m cap : Nat) (time : 95 ≤ t) (space : 4 ≤ m) :
    ConsumeRecord.Admitted (limited t m cap) 3 := by
  have move : ∀ i : Fin 3, (IterationCost.charges (ByteOffset.dst false)
      (ByteOffset.src false) (ConsumeRecord.remaining i) setupPrices).val = 0 := by decide +kernel
  have clear : ∀ i : Fin 3, (IterationCost.charges ByteTransfer.fillDst
      LibcMemchr.needle.expr (i.val+1) setupPrices).val = 0 := by decide +kernel
  refine ⟨⟨fun _ => .derive ⟨trivial,?_,?_⟩ ⟨trivial,Nat.zero_le _⟩,
      ⟨trivial,?_,?_⟩,⟨trivial,Nat.zero_le _⟩⟩,
    fun i => ⟨fun _ => .derive ⟨trivial,?_,?_⟩ ⟨trivial,Nat.zero_le _⟩,
      ⟨trivial,?_,?_⟩,⟨trivial,Nat.le_trans (Nat.le_of_eq (move i)) (Nat.zero_le _)⟩⟩,
    fun i => ⟨fun _ => .derive ⟨trivial,?_,?_⟩ ⟨trivial,Nat.zero_le _⟩,
      ⟨trivial,?_,?_⟩,⟨trivial,Nat.le_trans (Nat.le_of_eq (clear i)) (Nat.zero_le _)⟩⟩,
    ⟨trivial,?_,?_⟩,
    fun cut => ⟨trivial,Nat.le_trans (Nat.le_of_eq (scopePrices.2.2 cut)) (Nat.zero_le _)⟩⟩
  all_goals first
    | exact Nat.le_trans (by decide +kernel) time
    | exact Nat.le_trans (by decide +kernel) space

/-- The largest hit charge includes both the move setup and the clear
setup. Every loop alone is free under this particular extension. -/
theorem admission_iff (t m cap : Nat) :
    Admitted (limited t m cap) 3 ↔ 95 ≤ t ∧ 4 ≤ m ∧ 14 ≤ cap := by
  constructor
  · intro paid
    exact ⟨paid.accepted.2.1,paid.accepted.2.2,(paid.additional (some 0)).2⟩
  · rintro ⟨time,space,extra⟩
    refine ⟨loops _ _ _ time space,fun _ => ⟨?_,?_,?_⟩,fun _ => ⟨?_,?_,?_⟩,?_,
      ⟨trivial,time,space⟩,?whole⟩
    case whole =>
      intro found
      refine ⟨trivial,?_⟩
      change (charges found setupPrices).val ≤ cap
      cases found with
      | none => rw [scopePrices.1]; omega
      | some i => rw [scopePrices.2.1 i]; exact extra
    all_goals
      exact CExpr.ResourceProof.derive
        ⟨trivial,Nat.le_trans (by decide +kernel) time,Nat.le_trans (by decide +kernel) space⟩
        ⟨trivial,Nat.le_trans (by decide +kernel) extra⟩

theorem paid : Admitted (limited 95 4 14) 3 := (admission_iff ..).mpr (by decide)

theorem oneShort :
    ¬ Admitted (limited 94 4 14) 3 ∧ ¬ Admitted (limited 95 3 14) 3 ∧
    ¬ Admitted (limited 95 4 13) 3 := by
  simp only [admission_iff]
  decide

theorem hitCost :
    (usage (BoundedScan.scan (LibcScan.matchByte allBytes 7) 0) [0]).Fits 95 4 :=
  costs RecordExecution.overlap.2

theorem missCost :
    (usage (BoundedScan.scan (LibcScan.matchByte allBytes 42) 0) [0,1,2]).Fits 95 4 :=
  costs RecordExecution.unchanged

/-- The last possible delimiter gives an empty suffix. Its pointer may
be formed at the endpoint and the clear still starts at the original base. -/
theorem atEnd :
    Native.Heap.Pointer.EvalIn (afterCut (2 : Fin 3)) 3 0 suffixPath 3 0 ∧
    Native.Heap.Pointer.EvalIn (afterMove (2 : Fin 3)) 3 0 clearPath 0 0 ∧
    result.Evaluates (clearing (2 : Fin 3) 3) 0 :=
  ⟨suffix_eval original entire.1 2,clear_eval original entire.1 2,
    ((clear_args (by decide) (2 : Fin 3)).2.2 3 (by decide)).2.2.2⟩

theorem hitPath :
    ∃ v b : ExactCount, (setupPaths countLaw setupPrices (some (0 : Fin 3))).has b ∧
      (seqCombine (seqCombine (setupPrices.store CUInt64Type)
        (BoundedScan.selected countLaw setupPrices (fun _ => v) true [0]))
        (countLaw.selected b)).val ≤ 14 := by
  obtain ⟨v,hv⟩ := (CExpr.operationPaths_fits countLaw setupPrices
    (source := LibcMemchr.probeExpr) (write := none)).1
  obtain ⟨a,b,_⟩ := setup_paths countLaw setupPrices
  obtain ⟨z,hz⟩ := (a.seq ((IterationCost.paths_fit (ByteOffset.dst false) (ByteOffset.src false)
    2 countLaw setupPrices).seq (b.seq (IterationCost.paths_fit ByteTransfer.fillDst
      LibcMemchr.needle.expr 1 countLaw setupPrices)))).1
  have hit : LibcScan.memchr allBytes 7 = some 0 := by decide +kernel
  have cert := paid.paths RecordExecution.overlap.2 (fun _ => v) (fun _ _ => hv)
    (branch := z) (by dsimp only; rw [hit]; exact hz)
  dsimp only at cert
  rw [hit] at cert
  exact ⟨v,z,hz,cert⟩

end Tests.RecordSetup
