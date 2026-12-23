import LeanC.Contract.SearchRead
import Tests.TestLibcPrice
import Examples.ComplexityLinear

/-! A single registered search supplies a result register. The source
budget covers both the call and the guarded consumer on every branch. -/
namespace Tests.SearchBudget
open LeanC LeanC.Contracts.GuardedRead LeanC.LibcLimits Tests.LibcRegister
open Examples.CopyIndex (countLaw)

/-- The caller supplies a result register distinct from its three inputs. -/
def slot : CVarRef (ScopedDraft (LibcRegistry.callerScope compareLib ++ [Traversal.VoidPtr]))
    Traversal.VoidPtr := ⟨5,rfl⟩

def ctx (n time cells cap : Nat) :=
  SizedCall.budget (ScopedDraft.empty (LibcRegistry.callerScope compareLib)) searchSite
    Traversal.search.price n time cells loads countLaw ⟨cap⟩

theorem standard (n : Nat) :
    (work searchCall slot).val n = 15 + 10*n ∧ (cells searchCall slot).val n = 4 := by
  change (searchCall.resource CExpr.work).val n + 7 = _ ∧
    max ((searchCall.resource CExpr.scratch).val n) 0 = _
  rw [(searchCall.standard n).1,(searchCall.standard n).2,LibcPrice.time_eq,LibcPrice.space_eq]
  exact ⟨by omega,rfl⟩

/-- The uniform bound charges the more expensive branch even when a
particular input misses. The consumer pays for at most one byte load. -/
theorem additional (n : Nat) :
    (charges searchCall slot (SizedCall.quote searchSite.slot Traversal.search.price id n loads)).val
      = n+2 := by
  change (LibcPrice.cost compareLib n loads).val + 1 = _
  rw [LibcPrice.cost_value]

theorem paid_iff (n time space cap : Nat) :
    Paid (ctx n time space cap) searchCall slot ↔
      15 + 10*n ≤ time ∧ 4 ≤ space ∧ n+2 ≤ cap := by
  constructor
  · intro h
    rw [← (standard n).1,← (standard n).2,← additional n]
    exact ⟨h.accepted.2.1,h.accepted.2.2,h.additional.2⟩
  rintro ⟨t,m,c⟩
  refine ⟨.derive ?_ ⟨trivial,?_⟩,.derive ?_ ⟨trivial,?_⟩,
    ⟨trivial,Nat.le_trans (Nat.le_of_eq (standard n).1) t,
      Nat.le_trans (Nat.le_of_eq (standard n).2) m⟩,trivial,?_⟩
  · apply (ScopedDraft.standardAdmits_iff ..).mpr
    change True ∧ exprTimeFn searchCall n ≤ time ∧ exprMemFn searchCall n ≤ space
    rw [LibcPrice.time_eq,LibcPrice.space_eq]
    exact ⟨trivial,by omega,m⟩
  · change (LibcPrice.cost compareLib n loads).val ≤ cap
    rw [LibcPrice.cost_value]
    omega
  · change True ∧ 7 ≤ time ∧ 0 ≤ space
    exact ⟨trivial,by omega,Nat.zero_le _⟩
  · change 1 ≤ cap
    omega
  · exact Nat.le_trans (Nat.le_of_eq (additional n)) c

theorem paid (n : Nat) : Paid (ctx n (15+10*n) 4 (n+2)) searchCall slot :=
  (paid_iff ..).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩

theorem call_only_rejected (n : Nat) :
    ¬ Paid (ctx n (8+10*n) 4 (n+2)) searchCall slot ∧
    ¬ Paid (ctx n (15+10*n) 4 (n+1)) searchCall slot := by
  rw [paid_iff,paid_iff]
  omega

def timeSpec : CostSpec StepCost .time TimeComplexity_linear (work searchCall slot) := by
  refine ⟨fun n => 15 + 10*n,funext fun n => (standard n).1,25,0,fun n _ => ?_⟩
  change (work searchCall slot).val n ≤ 25 * max n 1
  rw [(standard n).1]
  omega

def memorySpec : CostSpec CellCost .memory MemoryComplexity_O1 (cells searchCall slot) :=
  ⟨fun _ => 4,funext fun n => (standard n).2,BigO.const_le_one _ (K := 4) (fun n => Nat.le_of_eq (standard n).2)⟩

open LeanC.Native.Heap LeanC.Clight LeanC.LibcScan

abbrev prices (n : Nat) :=
  SizedCall.quote searchSite.slot Traversal.search.price id n loads

variable {h : CHeap scalarTarget} {w : Contents} {count : Int}
    {ref : CDynamicMemoryBlock h ⟨LibcBuffer.byte,count⟩}

/-- The admissible path is selected by the evaluation of the saved
pointer. Null charges no load, including when the slice is empty. -/
theorem consumer_path (n : Nat) {location result reads}
    (ev : Eval w ref slot (expr slot) location result reads) :
    (CExpr.operationPaths countLaw (prices n) (expr slot) none).has ⟨reads.length⟩ := by
  cases ev with
  | null => exact ⟨⟨0⟩,⟨0⟩,⟨_,_,rfl,rfl,rfl⟩,⟨⟨0⟩,.inl rfl,rfl⟩,rfl⟩
  | load =>
    refine ⟨⟨0⟩,⟨1⟩,⟨_,_,rfl,rfl,rfl⟩,⟨⟨1⟩,.inr ?_,rfl⟩,rfl⟩
    exact ⟨_,_,⟨_,_,⟨_,_,rfl,rfl,rfl⟩,rfl,rfl⟩,rfl,rfl⟩

theorem call_path {n visits : Nat} (le : visits ≤ n) :
    (CExpr.operationPaths countLaw (prices n) searchCall none).has ⟨visits + 1⟩ := by
  refine ⟨⟨0⟩,⟨visits+1⟩,rfl,⟨⟨0⟩,⟨visits+1⟩,rfl,⟨⟨0⟩,⟨visits+1⟩,rfl,?_,?_⟩,?_⟩,?_⟩
  · change visits + 1 ≤ ((prices n).invoke (LibcRegistry.callerScope compareLib) searchSite).val + 1
    rw [prices,SizedCall.quote_same]
    exact Nat.add_le_add_right (Nat.le_trans le (Nat.le_of_eq (LibcRegistry.body_loads n).symm)) _
  all_goals exact congrArg ExactCount.mk (Nat.zero_add _).symm

/-- Every run's actual visit history, dispatch and consumer read history
fit the additional allowance through the very same path model. -/
theorem history_paid {n start time space cap : Nat} {xs : Bytes n} {needle : Int} {r}
    (checked : CContext.Satisfies (ctx n time space cap)
      (spec start xs needle searchCall slot) (fun _ _ => False)
      (runs w ref start xs needle slot) (work searchCall slot) (cells searchCall slot)
      (charges searchCall slot))
    (run : runs w ref start xs needle slot r) :
    r.history.1.length + 1 + r.history.2.length ≤ n+2 := by
  have callPaid := call_path (checked.history _ run).1
  obtain ⟨_,_,_,ev⟩ := run
  exact (paid n).paths.2 _ ⟨_,_,callPaid,consumer_path n ev,rfl⟩

end Tests.SearchBudget
