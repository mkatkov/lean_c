import Tests.TestLibcLimits
import Tests.TestLibcLinkSource

namespace LeanC.LibcFunction
open LeanC LeanC.BoundedScan LeanC.Clight LeanC.Clight.IntegerModel
open LeanC.LibcScan LeanC.LibcMemchr LeanC.LibcLimits

def limitsAt (n : Nat) := limits n (4 + n * 10) 4 n

theorem ready : Ready limitsAt := by
  intro n
  have inner := (admission_iff n (4+n*10) 4 n).mpr (by omega)
  constructor
  · intro pos
    have single := inner.body pos
    refine CExpr.ResourceProof.derive ⟨single.accepted,?_⟩ ⟨single.additional,?_⟩
    · exact ⟨trivial,(show 7+1 ≤ 4+n*10 by omega),(by decide : 3 ≤ 4)⟩
    · exact ⟨trivial,(show 1+0 ≤ n from pos)⟩
  · refine ⟨inner.accepted,trivial,?_,?_⟩
    · change (scanWork probeExpr).val n + 1 ≤ 4 + n*10
      rw [exact_work]
      omega
    · exact Nat.add_le_add_right (bounds n).2 3
  · exact ⟨inner.additional,trivial,Nat.le_trans (Nat.le_of_eq (Nat.add_zero _)) inner.additional.2⟩

theorem rejects_short_frame : ¬ Ready (fun n => limits n (4+n*10) 3 n) := by
  intro h
  have bad := (h 0).accepted.2.2
  exact (by decide : ¬ 4 ≤ 3) bad.2

end LeanC.LibcFunction
