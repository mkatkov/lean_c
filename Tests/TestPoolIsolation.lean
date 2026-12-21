import LeanC.Native.LibraryTables
import Tests.TestMutableLibrary

/-! Initialize two copies of the same writable table. Invoke the first
writer in the shared data environment and inspect both blocks. -/
namespace TestPoolIsolation
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open TestMutableLibrary Examples.CopyIndex
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Memory CompCert4Lean.Common.Globalenvs
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

/-- The first writer changes [2,0,1] to [2,2,2]. The other table still
contains [2,0,1] and can be used by the second writer in the same memory. -/
theorem isolated (n : Nat) (xi : ExternalCalls) :
    let prog := poolProgram n [lit,lit]
    let ge := globalenv prog
    let left := poolBlock (lits := [lit,lit]) (pos := 0) (lit := lit) n rfl
    let right := poolBlock (lits := [lit,lit]) (pos := 1) (lit := lit) n rfl
    left ≠ right ∧ ∃ m, Genv.init_mem (image prog) = some m ∧
      Total xi ge (.Callstate (.Internal (Copy.fn twice_ready.admitted (poolId n 0))) [] .Kstop m)
        fun xs last =>
          last = .Returnstate (intValue .s32 2) .Kstop (memoryOf last) ∧ events xs = E0 ∧
          Initialized ge (poolId n 0) lit.source (memoryOf last) left (fun _ => 2) ∧
          Initialized ge (poolId n 1) lit.source (memoryOf last) right := by
  obtain ⟨m,start,live⟩ := joined.initializedPool n
  have first := live (slot := 0) (body := twice) (ready := twice_ready.admitted) rfl
  have second := live (slot := 1) (body := twice) (ready := twice_ready.admitted) rfl
  have diff := Nat.ne_of_lt disjoint.2.2.1
  refine ⟨differentBlocks diff first second,m,start,?_⟩
  apply Total.weaken (joined.runWriter (slot := 0) (body := twice) (ready := twice_ready.admitted)
    rfl n first xi .Kstop rfl)
  rintro xs last ⟨done,quiet,_,written,frame,_⟩
  have copied : (twice.run (element lit.source)).1 = (fun _ => 2) := by
    funext i
    exact (by decide +kernel : ∀ j, (twice.run (element lit.source)).1 j = 2) i
  rw [copied] at written
  exact ⟨done,quiet,written,frame (Ne.symm diff) second⟩

end TestPoolIsolation
