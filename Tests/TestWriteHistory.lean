import LeanC.Native.Contract.WriteHistory
import Tests.TestContractPreservation

namespace TestWriteHistory
open LeanC LeanC.Clight LeanC.Clight.IntegerModel LeanC.Native LeanC.Native.Static
open LeanC.Contracts LeanC.Contracts.Table LeanC.Native.WriteHistory
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)

namespace Examples
open _root_.Examples.CopyIndex TestRegisteredContract.Trial
open TestContractPreservation.Order (reversed reversedReady)

def repeated : Returning _root_.Examples.CopyIndex.lit
    (fun s => Copy.updated _ dst dst (Copy.updated _ dst dst s))
    (fun s => convertInt .s32 (s dst)) :=
  ⟨.seq (.one (.copy dst dst)) (.one (.copy dst dst)),.cell dst⟩

theorem admitted : Admitted repeated requiresBody :=
  Copy.admitConstant repeated [] twice_ready.admitted.writable

/-- Both assignments copy a cell to itself. The final table equals
the initial table on every input, but neither occurrence disappears. -/
theorem repeated_self (slots : Nat) (xi : ExternalCalls)
    (s : Contents _root_.Examples.CopyIndex.lit) (valid : Valid _ s)
    (js : List (Cell _root_.Examples.CopyIndex.lit)) :
    observed admitted slots xi (Valid _) ⟨(),s,convertInt .s32 (s dst),s,js⟩ ↔ js = [dst,dst] := by
  rw [exact_history _ _ _ _ (fun _ h => h)]
  constructor
  · rintro ⟨_,_,eq⟩
    exact (congrArg Run.history eq).symm
  · rintro rfl
    have same : Copy.updated _ dst dst s = s := by
      funext j
      unfold Copy.updated
      split
      · subst j; rfl
      · rfl
    refine ⟨s,valid,?_⟩
    change Run.mk () s (convertInt .s32 (Copy.updated _ dst dst (Copy.updated _ dst dst s) dst))
      (Copy.updated _ dst dst (Copy.updated _ dst dst s)) [dst,dst] = _
    rw [same,same]

/-- The earlier projection equates these linked implementations at
every input. Recording the actual assignments distinguishes them. -/
theorem reversal (slots : Nat) (xi : ExternalCalls) :
    TestContractPreservation.observed alternate_ok.admitted slots xi (Valid _) =
      TestContractPreservation.observed reversedReady slots xi (Valid _) ∧
    observed alternate_ok.admitted slots xi (Valid _) ≠
      observed reversedReady slots xi (Valid _) := by
  refine ⟨TestContractPreservation.Order.identical slots xi,?_⟩
  rw [exact_history _ _ _ _ (fun _ h => h),exact_history _ _ _ _ (fun _ h => h)]
  intro same
  let s := element _root_.Examples.CopyIndex.lit.source
  have first : runs alternate (Valid _)
      ⟨(),s,(alternate.run s).2,(alternate.run s).1,[middle,dst]⟩ :=
    ⟨s,initial_valid _,rfl⟩
  rw [same] at first
  obtain ⟨_,_,eq⟩ := first
  exact (by decide : [dst,middle] ≠ [middle,dst]) (congrArg Run.history eq)

end Examples
end TestWriteHistory
