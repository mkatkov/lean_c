import Tests.TestStatefulBinding
import LeanC.Native.Contract.TableRead

/-! Delivery uses the existing single-writer image. No linking or
initialization of a larger registry's literal pool is assumed. -/
namespace TestStatefulBinding
open LeanC LeanC.Clight LeanC.Native LeanC.Native.Static LeanC.Native.Resource
open LeanC.Contracts.TableRead
open LeanC.CFunc.VerifiedSteps (Published)
open Examples.CopyIndex TestRegisteredContract.Trial
open CompCert4Lean.Cfrontend.Clight
open CompCert4Lean.Common.Events (E0)
open CompCert4Lean.Common.ExternalCalls (ExternalCalls)
open CompCert4Lean.Lib.Maps CompCert4Lean.Flocq.IEEE754.Binary
attribute [local instance] binary64_normalize_certificate_proof binary32_normalize_certificate_proof

variable {p : CProgram.{0}} {slot : Nat} (h : Published p slot limits contract)

def statementOf := ((checked h).prepared.covered (fun _ => 0) .nil).deliver.val

/-- The selected provider determines both the actual result and the
write history of this invocation, even when another writer has the
same caller statement. -/
theorem delivery (i : Input) (xi : ExternalCalls) :
    let count := (scopeOf p).length
    let ge := globalenv (Copy.linked count h.verified.admitted)
    let init := fun m => Initialized ge (poolId count 0) lit.source m (tempId 0) i.state
    (∃ m, init m) ∧ ∀ m, init m → ∀ fn k le,
      let start := state.State fn (statementOf h) k empty_env le m
      Total xi ge start fun xs last =>
        (∃ after out, last = .State fn .Sskip k empty_env out after ∧
          HoldsInt out (tempId count) .u16 (i.state src)) ∧
        (∀ js, WriteHistory.Nested xi ge lit (tempId 0) xs last js ↔ js = [middle,dst]) ∧
        events xs = E0 ∧ Budget start xs last 13 0 0 := by
  intro count ge init
  obtain ⟨existsMem,run⟩ := (checked h).implements (fun _ => 0) .nil standard_tick i xi
  have maxWrites := ((h.read_iff allowed select 17 3).mp (checked h)).1
  refine ⟨existsMem,fun m live fn k le => ?_⟩
  apply Total.weaken (run _ live fn k le)
  rintro xs last ⟨_,⟨_,after,out,⟨j,rfl⟩,same,done,result,_,log⟩,quiet,budget,_⟩
  have value := (observed h j).1.trans (congrFun (show j.state = i.state from same) src)
  rw [value] at result
  rw [← (observed h i).2]
  exact ⟨⟨_,_,done,result⟩,log,quiet,budget.relax (by omega) (Nat.le_refl _) (Nat.le_refl _)⟩

theorem same_statement : statementOf first = statementOf second := rfl

end TestStatefulBinding
