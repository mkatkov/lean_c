import Tests.TestLibcLoop
import Tests.TestLibcPair

/-!
Do the mandatory caps and a separate read limit constrain the entire
scan? Replace one byte probe by a two-buffer difference under the same
resource interpretation. The pricing calculation has no target inputs.
-/
namespace Tests.LibcLimits
open LeanC LeanC.BoundedScan
open Examples.CopyIndex (countLaw)
open Tests.LibcMemchr

def limits (n t m cap : Nat) :=
  ((ScopedDraft.empty slots).requiring (fun w s => w.val n ≤ t ∧ s.val n ≤ m)).limiting
    loads countLaw ⟨cap⟩

theorem exact_work (n : Nat) : (scanWork probeExpr).val n = 3 + n * 10 := by
  suffices ∀ k, forNTimeAux k (fun _ => iterWork probeExpr) n = k * 10 from
    congrArg (3 + ·) (this n)
  intro k
  induction k with
  | zero => rfl
  | succ k ih => rw [forNTimeAux, ih,Nat.succ_mul,(charge n).1]

theorem admission_iff (n t m cap : Nat) :
    Admitted (limits n t m cap) probeExpr n ↔
      3 + n * 10 ≤ t ∧ 1 ≤ m ∧ n ≤ cap := by
  rw [limits,Admitted.limiting_iff]
  have loadPrice : (charges probeExpr n loads).val = n := by
    rw [counted]
    exact Nat.mul_one _
  constructor
  · rintro ⟨ok,_,all⟩
    have work := ok.accepted.2.1
    rw [exact_work] at work
    have mem := ok.accepted.2.2
    exact ⟨work,Nat.le_trans (Nat.le_add_right 1 _) mem,loadPrice ▸
      (show (charges probeExpr n loads).val ≤ cap from all)⟩
  · rintro ⟨work,mem,reads⟩
    refine ⟨⟨?_,⟨trivial,?_,Nat.le_trans (bounds n).2 mem⟩,trivial⟩,
      fun pos => Nat.le_trans pos reads,?_⟩
    · intro pos
      refine CExpr.ResourceProof.derive ?_ trivial
      exact ⟨trivial,(show 7 ≤ t by omega),Nat.zero_le _⟩
    · rwa [exact_work]
    · change (charges probeExpr n loads).val ≤ cap
      rwa [loadPrice]

example : Admitted (limits 0 3 1 0) probeExpr 0 := (admission_iff ..).mpr (by decide)
example : Admitted (limits 3 33 1 3) probeExpr 3 := (admission_iff ..).mpr (by decide)
example : ¬ Admitted (limits 3 33 1 2) probeExpr 3 := by rw [admission_iff]; decide
example : ¬ Admitted (limits 3 32 1 3) probeExpr 3 := by rw [admission_iff]; decide
example : ¬ Admitted (limits 3 33 0 3) probeExpr 3 := by rw [admission_iff]; decide

open LeanC.Clight.IntegerModel LeanC.Native.Heap
open Tests.LibcLoop Tests.LibcBuffer Tests.LibcScan

/-- The caller supplies a live slice and the C int argument. The
allocation supplies the size bound. Every allowed traversal returns
the reference answer, and one exists even when n is zero. -/
theorem verified {h : CHeap scalarTarget} {count : Int} {n start : Nat}
    (ref : CDynamicMemoryBlock h ⟨byte,count⟩) (xs : Bytes n)
    (fits : start + n ≤ count.toNat) (range : ∀ i, InRange .u8 (xs i))
    (c : Int) (arg : InRange .s32 c) :
    let ctx := limits n (3 + n * 10) 1 n
    let actual := traversals (inv xs) (body ref xs start)
    CContext.Satisfies ctx (traversalSpec probeExpr (inv xs) (matchByte xs)) (fun _ _ => False)
      actual (scanWork probeExpr) (scanCells probeExpr) (charges probeExpr n) ∧
    (∃ r, actual r ∧ r.initial = c) ∧
    ∀ r, actual r → r.initial = c →
      r.result.map Prod.fst = memchr xs c ∧ r.final = c ∧ r.history.length ≤ n := by
  intro ctx actual
  have bound := extent_bound ref fits
  have ok : domain c xs := ⟨arg,by
    change 0 ≤ (n : Int) ∧ (n : Int) < 18446744073709551616
    omega,range⟩
  have paid : Admitted ctx probeExpr n := (admission_iff ..).mpr ⟨Nat.le_refl _,Nat.le_refl _,Nat.le_refl _⟩
  have cert := checked ref xs fits paid
  obtain ⟨r,run,_,initial⟩ := cert.covers () c ok
  refine ⟨cert,⟨r,run,initial⟩,?_⟩
  rintro r run rfl
  exact ⟨(reference ref xs fits run).2.1,run.2.1,(cert.history r run).2⟩

end Tests.LibcLimits
