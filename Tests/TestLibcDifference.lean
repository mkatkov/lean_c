import LeanC.Contract.Activation
import Tests.TestLibcPair

/-!
Can the same two reads justify the sign, the bounds and the early exit?
Both paths use one source heap and partial contents, so overlapping
slices agree wherever both operands read. No target imports are needed.
-/
namespace LeanC.LibcDifference
open LeanC LeanC.BoundedScan LeanC.Contracts LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.Native LeanC.Native.Heap
open LeanC.LibcLimits LeanC.LibcScan
open Examples.CopyIndex (countLaw)
def limits (n work cells cap : Nat) :=
  ((ScopedDraft.empty pairSlots).requiring (fun w m => w.val n ≤ work ∧ m.val n ≤ cells)).limiting
    loads countLaw ⟨cap⟩

def limitsAt (n : Nat) := limits n (4 + n * 12) 5 (n * 2)

theorem costs (n : Nat) :
    (scanWork LibcLimits.difference).val n = 3 + n * 12 ∧
    (scanCells LibcLimits.difference).val n = 1 := by
  have t (k : Nat) : forNTimeAux k (fun _ => iterWork LibcLimits.difference) n = k * 12 := by
    induction k with
    | zero => rfl
    | succ k ih =>
      rw [forNTimeAux,ih,Nat.succ_mul]
      rfl
  have m := forNMemAux_le (body := fun _ => iterCells LibcLimits.difference) (K := 0)
    (fun _ _ => Nat.le_refl _) n n
  exact ⟨congrArg (3 + ·) (t n),congrArg (1 + ·) (Nat.eq_zero_of_le_zero m)⟩

/-- The activation adds one return, the three parameters and a cell
for the saved difference to every possible path, including exhaustion. -/
theorem activation_fits {n : Nat} {xs ys : Bytes n} {r tr}
    (v : Visits (LibcScan.difference xs ys) 0 r tr) :
    CExpr.Usage.Fits (fun t m => ∃ a b, scanUsage LibcLimits.difference r tr a b ∧
      t = a + 1 ∧ m = b + 1 + 3) (4 + n * 12) 5 := by
  have bound := scan_fits LibcLimits.difference v
  rw [(costs n).1,(costs n).2] at bound
  obtain ⟨a,b,path⟩ := bound.1
  refine ⟨⟨_,_,a,b,path,rfl,rfl⟩,?_⟩
  rintro _ _ ⟨_,_,run,rfl,rfl⟩
  have := bound.2 run
  omega

theorem admitted_iff (n t m cap : Nat) :
    Admitted (saving ((limits n t m cap).forActivation 3)) LibcLimits.difference n ↔
      4 + n * 12 ≤ t ∧ 5 ≤ m ∧ n * 2 ≤ cap := by
  obtain ⟨work,cells⟩ := costs n
  constructor
  · intro ok
    have a := ok.accepted.2.2.2
    change (scanWork LibcLimits.difference).val n + 1 ≤ t ∧
      (scanCells LibcLimits.difference).val n + 1 + 3 ≤ m at a
    have c : (charges LibcLimits.difference n loads).val ≤ cap := ok.additional.1.2
    rw [work,cells] at a
    rw [two_buffers] at c
    omega
  · rintro ⟨time,space,reads⟩
    have both {w : StepCost} {s : CellCost} (t' : w.val n + 1 ≤ t) (m' : s.val n + 1 + 3 ≤ m) :
        (saving ((limits n t m cap).forActivation 3)).requiresCost w s :=
      ⟨⟨⟨trivial,by omega,by omega⟩,trivial,t',by change s.val n + 3 ≤ m; omega⟩,
        ⟨trivial,by omega,by change s.val n + 1 ≤ m; omega⟩,trivial,t',m'⟩
    have extra {c : SourceCosts} (h : (c loads).val ≤ cap) :
        (saving ((limits n t m cap).forActivation 3)).requiresResources c :=
      ⟨⟨trivial,h⟩,trivial,Nat.le_trans (Nat.le_of_eq (Nat.add_zero _)) h⟩
    refine ⟨?_,both (by rw [work]; omega) (by rw [cells]; omega),extra (by rwa [two_buffers])⟩
    intro pos
    apply CExpr.ResourceProof.derive
    · exact both (show 9 + 1 ≤ t by omega) (show 0 + 1 + 3 ≤ m by omega)
    · exact extra (show 2 ≤ cap by omega)

theorem ready : Ready limitsAt :=
  fun _ => (admitted_iff ..).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩

example : ¬ Ready (fun n => limits n (4 + n * 12) 4 (n * 2)) := by
  intro h
  have := (admitted_iff ..).mp (h 0)
  omega

example : ¬ Ready (fun n => limits n (4 + n * 12) 5 (n * 2 - 1)) := by
  intro h
  have := (admitted_iff ..).mp (h 1)
  omega

end LeanC.LibcDifference
