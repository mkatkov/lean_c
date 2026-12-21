import Tests.TestLibraryReuse

/-! Common goal and arithmetic lemma for scripts/benchmark_library_reuse.py.
The concrete clients still have to construct each registered definition and
check that its actual charges agree with the preceding declaration. -/
namespace TestLibraryScaling
open LeanC TestProgram

def Cost (d : Nat) (f : CFunc.{0}) : Prop :=
  ∀ n, f.declaredTime n + 4 = 6 * 2^d ∧ f.declaredMem n = 0

def Goal (d : Nat) : Prop :=
  ∃ p : CProgram.{0}, p.ScalarRegistry ∧ p.requiresCost = demoProg.requiresCost ∧
    programFindFunc p 0 = some demoFunc ∧ p.mods.length = d + 1 ∧
    (programFuncs p).length = d + 1 ∧ (programCallsComputed p).length = 2 * d ∧
    ∃ entry, programFindFunc p p.main = some entry ∧ Cost d entry

example (d : Nat) : Goal d := TestLibraryReuse.reuse d

theorem initial : Cost 0 demoFunc := fun _ => ⟨rfl,rfl⟩

/-- Checking the recurrence locally avoids normalizing the full cost
expression at the final call site. Each client discharges both recurrence
equations by reduction of one layer of the existing source rules. -/
theorem step {d : Nat} {old next : CFunc.{0}} (prior : Cost d old)
    (cost : ∀ n, next.declaredTime n = (0 + old.declaredTime n + 1) +
      (0 + old.declaredTime n + 1) + 1 + 1 ∧
      next.declaredMem n = Nat.max (old.declaredMem n) (old.declaredMem n)) :
    Cost (d+1) next := by
  intro n
  rw [(cost n).1, (cost n).2, Nat.pow_succ, (prior n).2]
  exact ⟨by have := (prior n).1; omega,rfl⟩

end TestLibraryScaling
